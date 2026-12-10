;;; azdo-core.el --- Talk to the Azure DevOps REST API -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Victor Lattaro Volpini
;;
;; Author: Victor Lattaro Volpini
;; URL: https://github.com/lattarov/azdo-core
;; Version: 0.2
;; Package-Requires: ((emacs "28.1") (plz "0.9"))
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; The layer shared by Emacs packages that talk to Azure DevOps
;; (dev.azure.com): authentication, HTTP requests, paging, parsing
;; of Azure DevOps URLs, and running the Azure CLI for its JSON output.
;;
;; Authentication uses a Microsoft Entra token obtained from the Azure
;; CLI (`az account get-access-token'), which is what Microsoft
;; recommends for ad-hoc REST calls now that global PATs are retired.
;; An organization-scoped PAT stored in `auth-source' can be used as a
;; fallback on machines without `az'.  See `azdo-core-auth-method'.
;;
;; This package has no relation to Microsoft, Azure or any associated
;; brand, and is not affiliated with, sponsored by or endorsed by
;; Microsoft.  Microsoft, Azure and Microsoft Entra are trademarks of
;; the Microsoft group of companies.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url-util)
(require 'auth-source)
(require 'plz)

;;; Customization

(defgroup azdo-core nil
  "Talk to the Azure DevOps REST API."
  :group 'comm
  :prefix "azdo-core-")

(defcustom azdo-core-host "dev.azure.com"
  "Host of Azure DevOps Services."
  :type 'string)

(defcustom azdo-core-api-version "7.1"
  "Default Azure DevOps REST `api-version'.
Preview endpoints override it per request."
  :type 'string)

(defcustom azdo-core-auth-method 'az
  "How to authenticate against Azure DevOps.
`az' fetches a Microsoft Entra token with the Azure CLI (recommended).
`auth-source-pat' reads an organization-scoped personal access token
from `auth-source', with host `azdo-core-host' and the
organization name as user."
  :type '(choice (const :tag "Azure CLI (Entra token)" az)
                 (const :tag "PAT from auth-source" auth-source-pat)))

(defcustom azdo-core-az-program "az"
  "Azure CLI executable."
  :type 'string)

(defcustom azdo-core-tenant nil
  "Optional Entra tenant passed to `az account get-access-token'."
  :type '(choice (const :tag "Default tenant" nil) string))

(defconst azdo-core--resource "499b84ac-1321-427f-aa17-267ca6975798"
  "Entra application id of Azure DevOps.")

(define-error 'azdo-core-error "Azure DevOps error")
(define-error 'azdo-core-auth-error "Azure DevOps authentication failed"
              'azdo-core-error)

;;; Small helpers

(defun azdo-core-get (alist &rest keys)
  "Follow KEYS (symbols) down nested ALIST."
  (let ((v alist))
    (dolist (k keys v)
      (setq v (alist-get k v)))))

(defun azdo-core-strip-ref (ref)
  "Remove refs/heads/ from REF."
  (and ref (string-remove-prefix "refs/heads/" ref)))

(defun azdo-core-hex (s)
  "URL-encode path component S."
  (url-hexify-string s))

(defun azdo-core-unhex (s)
  "Decode URL path component S."
  (decode-coding-string (url-unhex-string s) 'utf-8))

;;; URL parsing

(defconst azdo-core--url-regexps
  (list
   (rx bos "https://" (opt (+ (not (any "@/"))) "@") "dev.azure.com/"
       (group-n 1 (+ (not "/"))) "/" (group-n 2 (+ (not "/")))
       "/_git/" (group-n 3 (+ (not (any "/?#"))))
       (opt "/pullrequest/" (group-n 4 (+ digit))))
   (rx bos "https://" (opt (+ (not (any "@/"))) "@")
       (group-n 1 (+ (not (any "./")))) ".visualstudio.com/"
       (opt "DefaultCollection/")
       (group-n 2 (+ (not "/")))
       "/_git/" (group-n 3 (+ (not (any "/?#"))))
       (opt "/pullrequest/" (group-n 4 (+ digit))))
   (rx bos (opt "ssh://") (+ (not (any "@/"))) "@"
       (or "ssh.dev.azure.com" "vs-ssh.visualstudio.com") (any ":/")
       (opt (+ digit) "/") "v3/"
       (group-n 1 (+ (not "/"))) "/" (group-n 2 (+ (not "/"))) "/"
       (group-n 3 (+ (not (any "/?#"))))))
  "Regexps matching Azure DevOps PR and remote URLs.")

(defun azdo-core-parse-url (url)
  "Parse an Azure DevOps PR or git remote URL.
Return a plist (:org :project :repo :id) or nil.  :id is nil for
remote URLs."
  (when (stringp url)
    (let ((url (string-trim url)))
      (cl-loop for re in azdo-core--url-regexps
               when (string-match re url)
               return
               ;; capture first: unhexing clobbers the match data
               (pcase-let ((`(,org ,project ,repo ,id)
                            (mapcar (lambda (i) (match-string i url)) '(1 2 3 4))))
                 (list :org (azdo-core-unhex org)
                       :project (azdo-core-unhex project)
                       :repo (azdo-core-unhex (string-remove-suffix ".git" repo))
                       :id (and id (string-to-number id))))))))

(defun azdo-core-pr-url (org project repo id)
  "Web URL of PR ID in ORG/PROJECT/REPO."
  (format "https://%s/%s/%s/_git/%s/pullrequest/%s"
          azdo-core-host (azdo-core-hex org)
          (azdo-core-hex project) (azdo-core-hex repo) id))

(defun azdo-core-web-url (org project kind id)
  "Web URL of the KIND object ID in ORG/PROJECT.
KIND is `work-item', `build' (a pipeline run) or `pipeline' (a
pipeline definition)."
  (let ((base (format "https://%s/%s/%s" azdo-core-host
                      (azdo-core-hex org) (azdo-core-hex project))))
    (pcase kind
      ('work-item (format "%s/_workitems/edit/%s" base id))
      ('build (format "%s/_build/results?buildId=%s" base id))
      ('pipeline (format "%s/_build?definitionId=%s" base id))
      (_ (signal 'azdo-core-error
                 (list (format "No web URL for kind %S" kind)))))))

(defun azdo-core-file-url (org project repo path &optional line branch)
  "Web URL of PATH in ORG/PROJECT/REPO, optionally at LINE on BRANCH."
  (concat (format "https://%s/%s/%s/_git/%s?path=%s"
                  azdo-core-host (azdo-core-hex org)
                  (azdo-core-hex project) (azdo-core-hex repo)
                  (url-hexify-string (concat "/" (string-remove-prefix "/" path))))
          (if branch (format "&version=GB%s" (url-hexify-string branch)) "")
          (if line
              (format "&line=%d&lineEnd=%d&lineStartColumn=1&lineEndColumn=1000&lineStyle=plain&_a=contents"
                      line line)
            "")))

;;; Async processes

(defun azdo-core--run (program args then else &optional directory)
  "Run PROGRAM with ARGS asynchronously in DIRECTORY; return the process.
Call THEN with stdout and stderr when it exits with code 0, else ELSE
with the exit code, stdout and stderr.  When PROGRAM cannot start, call
ELSE with code nil and the error message as stderr, and return nil."
  (let* ((default-directory (or directory default-directory))
         (out (generate-new-buffer " *azdo-core-out*" t))
         (err (generate-new-buffer " *azdo-core-err*" t)))
    (condition-case e
        (make-process
         :name "azdo-core"
         :command (cons program args)
         :buffer out
         :stderr err
         :noquery t
         :connection-type 'pipe
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (let ((code (process-exit-status proc))
                   (stdout (with-current-buffer out (buffer-string)))
                   (stderr (with-current-buffer err (buffer-string))))
               (kill-buffer out)
               (kill-buffer err)
               (if (and (eq (process-status proc) 'exit) (zerop code))
                   (funcall then stdout stderr)
                 (funcall else code stdout stderr))))))
      (error
       (kill-buffer out)
       (kill-buffer err)
       (funcall else nil "" (error-message-string e))
       nil))))

(defun azdo-core-process (program args callback errback &optional directory)
  "Run PROGRAM with ARGS asynchronously in DIRECTORY.
Call CALLBACK with stdout on success, ERRBACK with an error message."
  (azdo-core--run program args
                  (lambda (stdout _stderr) (funcall callback stdout))
                  (lambda (code _stdout stderr)
                    (funcall errback
                             (if code
                                 (format "%s exited with %s: %s"
                                         program code (string-trim stderr))
                               stderr)))
                  directory))

;;; Authentication

(defcustom azdo-core-sync-timeout 60
  "Seconds to wait for `az' or for a synchronous request before giving up."
  :type 'number)

(defvar azdo-core--token nil
  "Cached Entra token as (TOKEN . EXPIRY-FLOAT-TIME).")

(defvar azdo-core--token-waiters nil
  "Callbacks waiting for an in-flight `az' token request.")

(defun azdo-core--parse-az-token (json)
  "Return (TOKEN . EXPIRY) from `az account get-access-token' JSON output."
  (let* ((data (json-parse-string (string-trim (string-replace "\r" "" json))
                                  :object-type 'alist :null-object nil))
         (token (alist-get 'accessToken data))
         (epoch (alist-get 'expires_on data))
         (expiry (cond ((numberp epoch) epoch)
                       ((stringp epoch) (string-to-number epoch))
                       ((alist-get 'expiresOn data)
                        (float-time (encode-time
                                     (parse-time-string (alist-get 'expiresOn data)))))
                       ;; unknown format: be conservative
                       (t (+ (float-time) 600)))))
    (unless (and (stringp token) (not (string-empty-p token)))
      (signal 'azdo-core-auth-error '("az returned no accessToken")))
    (cons token (float expiry))))

(defun azdo-core--token-valid-p ()
  "Non-nil when the cached token is valid for 5 more minutes."
  (and azdo-core--token
       (> (cdr azdo-core--token) (+ (float-time) 300))))

(defun azdo-core-clear-token ()
  "Forget the cached Azure DevOps token."
  (interactive)
  (setq azdo-core--token nil))

(defun azdo-core--az-token (callback errback)
  "Call CALLBACK with a valid Entra token, ERRBACK with a message on failure."
  (if (azdo-core--token-valid-p)
      (funcall callback (car azdo-core--token))
    (push (cons callback errback) azdo-core--token-waiters)
    (when (= 1 (length azdo-core--token-waiters))
      (let* ((answered nil)
             (finish
              (lambda (ok value)
                ;; once per round: a late az answer after the timeout must
                ;; not take the waiters of a newer round
                (unless answered
                  (setq answered t)
                  (let ((waiters (reverse azdo-core--token-waiters)))
                    (setq azdo-core--token-waiters nil)
                    ;; one failing waiter must not strand the others
                    (dolist (w waiters)
                      (condition-case err
                          (funcall (if ok (car w) (cdr w)) value)
                        (error (message "Azure DevOps: token callback failed: %s"
                                        (error-message-string err))))))))))
        ;; an az that never exits must not queue every later request
        (run-at-time azdo-core-sync-timeout nil
                     (lambda ()
                       (funcall finish nil (format "`az' gave no token after %ss"
                                                   azdo-core-sync-timeout))))
        (azdo-core-process
         azdo-core-az-program
         (append (list "account" "get-access-token"
                       "--resource" azdo-core--resource
                       "--output" "json")
                 (when azdo-core-tenant
                   (list "--tenant" azdo-core-tenant)))
         (lambda (out)
           (condition-case e
               (progn
                 (setq azdo-core--token (azdo-core--parse-az-token out))
                 (funcall finish t (car azdo-core--token)))
             (error (funcall finish nil (error-message-string e)))))
         (lambda (msg)
           (funcall finish nil
                    (format "Could not get an Azure DevOps token (run `az login'): %s"
                            msg))))))))

(defun azdo-core--pat (org)
  "Return the PAT for ORG from `auth-source', or nil."
  (when-let* ((found (car (auth-source-search :host azdo-core-host
                                              :user org :max 1)))
              (secret (plist-get found :secret)))
    (if (functionp secret) (funcall secret) secret)))

(defun azdo-core--auth-header (org callback errback)
  "Call CALLBACK with the Authorization header value for ORG.
Call ERRBACK with a message on failure."
  (pcase azdo-core-auth-method
    ('auth-source-pat
     (if-let* ((pat (azdo-core--pat org)))
         (funcall callback (concat "Basic " (base64-encode-string (concat ":" pat) t)))
       (funcall errback (format "No PAT for user %s on %s in auth-source"
                                org azdo-core-host))))
    (_
     (azdo-core--az-token
      (lambda (token) (funcall callback (concat "Bearer " token)))
      errback))))

(defvar azdo-core-auth-function #'azdo-core--auth-header
  "Function supplying the Authorization header of a request.
Called with ORG, CALLBACK and ERRBACK.  It calls CALLBACK with the
header value, such as \"Bearer TOKEN\", or ERRBACK with a message.
The default follows `azdo-core-auth-method'.  After an HTTP 203 or 401
answer the request is retried once, which calls it again.  Replace it
to authenticate some other way, or in tests.")

;;; HTTP

(defvar azdo-core-log-function nil
  "Function called with ORIGIN and MESSAGE to log a failed request, or nil.
MESSAGE has its credentials removed.  Packages built on `azdo-core'
set it to their own logger.")

(defvar azdo-core-request-function #'azdo-core--plz-request
  "Function performing HTTP requests; replaced in tests.
Called with METHOD URL HEADERS BODY THEN ELSE.  THEN receives
\(STATUS . BODY-STRING), ELSE receives (STATUS . MESSAGE).")

(defun azdo-core--plz-request (method url headers body then else)
  "Perform METHOD on URL with HEADERS and BODY via `plz'.
THEN and ELSE are as in `azdo-core-request-function'."
  (plz (intern (downcase method)) url
    :headers headers
    :body body
    :as 'response
    :then (lambda (resp)
            (funcall then (cons (plz-response-status resp)
                                (plz-response-body resp))))
    :else (lambda (err)
            (let ((resp (plz-error-response err)))
              (funcall else
                       (cons (and resp (plz-response-status resp))
                             (or (and resp (plz-response-body resp))
                                 (plz-error-message err)
                                 (format "%S" (plz-error-curl-error err)))))))))

(defun azdo-core-scrub (s)
  "Remove credentials from string S."
  (if (stringp s)
      (replace-regexp-in-string
       (rx (group (or "Bearer" "Basic") " ") (+ (not (any space "\"" "'"))))
       "\\1<redacted>" s t)
    s))

(defun azdo-core--url (org path query api-version)
  "Build an API URL for ORG, PATH and QUERY alist with API-VERSION."
  (let ((params (append query
                        (when api-version `(("api-version" . ,api-version))))))
    (concat (format "https://%s/%s/%s" azdo-core-host
                    (azdo-core-hex org) (string-remove-prefix "/" path))
            (when params
              (concat (if (string-search "?" path) "&" "?")
                      (mapconcat (lambda (p)
                                   (concat (url-hexify-string (car p)) "="
                                           (url-hexify-string (format "%s" (cdr p)))))
                                 params "&"))))))

(defun azdo-core-parse-json (s)
  "Parse JSON string S into alists and lists."
  (if (or (null s) (string-empty-p (string-trim s)))
      nil
    (json-parse-string s :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun azdo-core--guard (method path else fn)
  "Wrap the response callback FN of METHOD on PATH so its errors are reported.
Callbacks run from a process sentinel, where an error would vanish and
leave whoever waits on the request waiting.  An error goes to ELSE as a
message, or is only shown when ELSE is nil or fails itself."
  (lambda (resp)
    (condition-case e
        (funcall fn resp)
      (error
       (let ((msg (azdo-core-scrub
                   (format "%s %s failed: %s" method path (error-message-string e)))))
         (condition-case e2
             (if else (funcall else msg) (message "Azure DevOps: %s" msg))
           (error (message "Azure DevOps: %s (and reporting it failed: %s)"
                           msg (error-message-string e2)))))))))

(cl-defun azdo-core-request (method org path &key query body
                                            (api-version azdo-core-api-version)
                                            then else (retry t) log
                                            (content-type "application/json"))
  "Send METHOD request to PATH (relative to ORG) with QUERY and BODY.
BODY is a Lisp value serialized with `json-serialize' and sent as
CONTENT-TYPE.  THEN is called with the parsed JSON response, ELSE with
an error message.  An auth failure (HTTP 203 sign-in page or 401)
refreshes the token and retries once when RETRY is non-nil.  LOG, a
function of ORIGIN and MESSAGE, logs a failure in place of
`azdo-core-log-function'."
  (let ((url (azdo-core--url org path query api-version))
        (log (or log azdo-core-log-function))
        (else (or else (lambda (msg) (message "Azure DevOps: %s" msg))))
        (then (or then #'ignore)))
    (funcall
     azdo-core-auth-function
     org
     (lambda (auth)
       ;; This only catches errors while issuing the request; the
       ;; callbacks below run later, from a process sentinel, and guard
       ;; themselves.
       (condition-case e
           (funcall
            azdo-core-request-function
            method url
            `(("Authorization" . ,auth)
              ("Accept" . "application/json")
              ,@(when body (list (cons "Content-Type" content-type))))
            (when body (json-serialize body))
            (azdo-core--guard
             method path else
             (lambda (resp)
               (pcase-let ((`(,status . ,text) resp))
                 (if (eql status 203)
                     (azdo-core--auth-failed method org path query body
                                                    api-version then else retry log
                                                    content-type)
                   (funcall then
                            (condition-case e
                                (azdo-core-parse-json text)
                              (json-error
                               (error "Invalid JSON from %s: %s"
                                      url (error-message-string e)))))))))
            (azdo-core--guard
             method path nil
             (lambda (resp)
               (pcase-let ((`(,status . ,text) resp))
                 (if (eql status 401)
                     (azdo-core--auth-failed method org path query body
                                                    api-version then else retry log
                                                    content-type)
                   (let ((msg (or (ignore-errors
                                    (alist-get 'message (azdo-core-parse-json text)))
                                  text)))
                     (when log
                       (funcall log
                                "azdo-core-request"
                                (azdo-core-scrub (format "%s %s -> %s: %s" method url status msg))))
                     (funcall else (azdo-core-scrub
                                    (format "HTTP %s on %s: %s" status path msg)))))))))
         (error (funcall else (azdo-core-scrub
                               (format "%s %s failed: %s" method path
                                       (error-message-string e)))))))
     else)))

(defun azdo-core--auth-failed (method org path query body api-version then else retry
                                      &optional log content-type)
  "Handle an authentication failure for a request.
METHOD ORG PATH QUERY BODY API-VERSION THEN ELSE RETRY LOG
CONTENT-TYPE are the original request arguments."
  (azdo-core-clear-token)
  (if retry
      (azdo-core-request method org path :query query :body body
                                 :api-version api-version
                                 :then then :else else :retry nil :log log
                                 :content-type (or content-type "application/json"))
    (funcall else "Authentication failed (HTTP 203/401).  Run `az login' or check your PAT.")))

(defun azdo-core-wait (done-p what)
  "Process input until DONE-P returns non-nil.
Signal `azdo-core-error' naming WHAT after
`azdo-core-sync-timeout' seconds."
  (let ((deadline (+ (float-time) azdo-core-sync-timeout)))
    (while (not (funcall done-p))
      (when (> (float-time) deadline)
        (signal 'azdo-core-error
                (list (format "%s timed out after %ss" what azdo-core-sync-timeout))))
      (accept-process-output nil 0.05))))

(defun azdo-core-sync (method org path &rest args)
  "Synchronous variant of `azdo-core-request' for METHOD ORG PATH ARGS."
  (let (done result error)
    (apply #'azdo-core-request method org path
           :then (lambda (v) (setq result v done t))
           :else (lambda (msg) (setq error msg done t))
           args)
    (azdo-core-wait (lambda () done) (format "%s %s" method path))
    (if error
        (signal 'azdo-core-error (list error))
      result)))

(defcustom azdo-core-max-pages 10
  "Most pages fetched by one paged list request.
With the usual page sizes (100 PRs, 500 teams, 1000 members) this
bounds a runaway listing."
  :type 'integer)

(cl-defun azdo-core-request-paged (org path &key query page-size then else
                                               (api-version azdo-core-api-version)
                                               log max-pages)
  "GET the list at PATH of ORG page by page with `$top' and `$skip'.
QUERY is the extra query.  Pages of PAGE-SIZE items are asked for until
one comes back short or MAX-PAGES, by default `azdo-core-max-pages',
is reached.  THEN is called with an alist `((value . ALL-ITEMS))', ELSE
with the message of the first failure.  LOG is as in
`azdo-core-request'."
  (let ((acc nil) (page 0)
        (max-pages (or max-pages azdo-core-max-pages)))
    (cl-labels
        ((next ()
           (azdo-core-request
            "GET" org path
            :query (append query `(("$top" . ,page-size)
                                   ("$skip" . ,(* page page-size))))
            :api-version api-version
            :log log
            :then (lambda (data)
                    (let ((items (alist-get 'value data)))
                      (setq acc (append acc items))
                      (cl-incf page)
                      (cond ((< (length items) page-size)
                             (funcall then `((value . ,acc))))
                            ((>= page max-pages)
                             (message "Azure DevOps: %s stops at %d pages of %d"
                                      path page page-size)
                             (funcall then `((value . ,acc))))
                            (t (next)))))
            :else else)))
      (next))))

(defun azdo-core-sync-paged (org path &rest args)
  "Synchronous `azdo-core-request-paged' for ORG PATH and ARGS."
  (let (done result error)
    (apply #'azdo-core-request-paged org path
           :then (lambda (v) (setq result v done t))
           :else (lambda (msg) (setq error msg done t))
           args)
    (azdo-core-wait (lambda () done) (format "GET %s" path))
    (if error
        (signal 'azdo-core-error (list error))
      result)))

;;; Azure CLI

(defvar azdo-core-az-function #'azdo-core--az-process
  "Function running the Azure CLI; replaced in tests.
Called with ARGS, THEN and ELSE.  ARGS is the whole argument list after
`azdo-core-az-program'.  THEN receives (STDOUT . STDERR) when az exits
with code 0, ELSE receives (EXIT-CODE . STDERR) otherwise, with
EXIT-CODE nil when az could not start.  It returns the process, or nil.")

(defun azdo-core--az-process (args then else)
  "Run `azdo-core-az-program' with ARGS for `azdo-core-az'.
THEN and ELSE are as in `azdo-core-az-function'.  Colors and dynamic
extension installs are turned off for that process only, so a missing
extension fails at once instead of prompting on a pipe."
  (let ((process-environment
         (append '("AZURE_CORE_NO_COLOR=true"
                   "AZURE_EXTENSION_USE_DYNAMIC_INSTALL=no")
                 process-environment)))
    (azdo-core--run azdo-core-az-program args
                    (lambda (stdout stderr) (funcall then (cons stdout stderr)))
                    (lambda (code _stdout stderr) (funcall else (cons code stderr))))))

(defun azdo-core--az-name (args)
  "Short name of the az command in ARGS, such as \"az boards query\"."
  (string-join (cons "az" (seq-take (seq-take-while
                                     (lambda (a) (not (string-prefix-p "-" a)))
                                     args)
                                    4))
               " "))

(defun azdo-core--az-message (code stderr)
  "Turn az's exit CODE and STDERR into a message with a hint."
  (let ((msg (string-trim (or stderr ""))))
    (cond
     ((null code)
      (format "could not run `%s' (%s); install the Azure CLI or set `azdo-core-az-program'"
              azdo-core-az-program msg))
     ((string-match-p
       (rx (or "extension azure-devops" "azure-devops extension"
               (seq "'" (or "devops" "boards" "repos" "pipelines" "artifacts") "' "
                    (or "is misspelled" "is not in the"))))
       msg)
      (format "the azure-devops extension is missing; run `az extension add --name azure-devops' (%s)"
              msg))
     ((string-match-p (rx (or "az login" "az devops login" "AADSTS")) msg)
      (format "not signed in; run `az login' (%s)" msg))
     ((eql code 2)
      (format "az rejected these arguments: %s" msg))
     ((string-empty-p msg) (format "az exited with %s" code))
     (t msg))))

(cl-defun azdo-core-az (args &key org project then else log timeout)
  "Run az with ARGS asynchronously and parse its JSON output.
ARGS is a list of strings, such as (\"pipelines\" \"list\").  It gets
`--output json --only-show-errors' appended.  With ORG it also gets
`--org' and `--detect false', so az never guesses the organization from
the current git checkout; PROJECT adds `--project'.

THEN is called with the parsed JSON, ELSE with an error message that
carries a hint for the usual failures and has its credentials removed.
LOG, a function of ORIGIN and MESSAGE, logs a failure in place of
`azdo-core-log-function'.  az is stopped after TIMEOUT seconds, by
default `azdo-core-sync-timeout'.

Return the az process, or nil, so the caller can stop it."
  (let* ((what (azdo-core--az-name args))
         (then (or then #'ignore))
         (else (or else (lambda (msg) (message "Azure DevOps: %s" msg))))
         (log (or log azdo-core-log-function))
         (timeout (or timeout azdo-core-sync-timeout))
         (full (append args
                       (when org
                         (list "--org" (format "https://%s/%s" azdo-core-host
                                               (azdo-core-hex org))
                               "--detect" "false"))
                       (when project (list "--project" project))
                       '("--output" "json" "--only-show-errors")))
         (done nil) proc timer)
    (cl-flet ((fail (msg)
                (let ((msg (azdo-core-scrub (format "%s failed: %s" what msg))))
                  (when log (funcall log "azdo-core-az" msg))
                  (funcall else msg)))
              (claim ()
                ;; az answers once: a late exit after the timeout, or the
                ;; sentinel of a process the timeout killed, is dropped
                (prog1 (not done)
                  (setq done t)
                  (when timer (cancel-timer timer)))))
      (setq timer
            (run-at-time timeout nil
                         (lambda ()
                           (when (claim)
                             (when (process-live-p proc) (delete-process proc))
                             (fail (format "timed out after %ss" timeout))))))
      (condition-case e
          (setq proc
                (funcall
                 azdo-core-az-function full
                 (azdo-core--guard
                  "az" (string-remove-prefix "az " what) else
                  (lambda (resp)
                    (when (claim)
                      (funcall then
                               (condition-case e
                                   (azdo-core-parse-json (car resp))
                                 (json-error
                                  (error "Invalid JSON from az: %s"
                                         (error-message-string e))))))))
                 (azdo-core--guard
                  "az" (string-remove-prefix "az " what) nil
                  (lambda (resp)
                    (when (claim)
                      (fail (azdo-core--az-message (car resp) (cdr resp))))))))
        (error (when (claim) (fail (error-message-string e)))))
      proc)))

(defun azdo-core-az-sync (args &rest keys)
  "Synchronous `azdo-core-az': return the parsed JSON of az ARGS.
KEYS are the keywords of `azdo-core-az' other than :then and :else.
Signal `azdo-core-error' on failure."
  (let ((timeout (or (plist-get keys :timeout) azdo-core-sync-timeout))
        done result error)
    (apply #'azdo-core-az args
           :then (lambda (v) (setq result v done t))
           :else (lambda (msg) (setq error msg done t))
           keys)
    ;; az's own timeout fires first and reports which command it was
    (let ((azdo-core-sync-timeout (+ timeout 1)))
      (azdo-core-wait (lambda () done) (azdo-core--az-name args)))
    (if error
        (signal 'azdo-core-error (list error))
      result)))

(provide 'azdo-core)
;;; azdo-core.el ends here
