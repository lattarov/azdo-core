;;; azdo-core-test.el --- Tests for azdo-core -*- lexical-binding: t; -*-
;;; Commentary:
;; HTTP is mocked at the `azdo-core-request-function' boundary, the az
;; token request at `azdo-core-process' and other az commands at
;; `azdo-core-az-function'.
;;; Code:

(require 'buttercup)
(require 'azdo-core)

(defun azdo-core-test--wait (pred &optional timeout)
  "Spin the event loop until PRED is non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 5))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (funcall pred)))

(defvar azdo-core-test--requests nil
  "Requests captured by the fake HTTP layer, newest first.")

(defun azdo-core-test--fake-http (responder)
  "Return a request function answering with RESPONDER.
RESPONDER gets (METHOD URL BODY) and returns (STATUS . TEXT)."
  (lambda (method url headers body then else)
    (push (list :method method :url url :headers headers
                :body (and body (json-parse-string body :object-type 'alist
                                                   :array-type 'list)))
          azdo-core-test--requests)
    (let ((resp (funcall responder method url body)))
      (if (and (>= (car resp) 200) (< (car resp) 300))
          (funcall then resp)
        (funcall else resp)))))

(defun azdo-core-test--valid-token ()
  "Pretend a fresh token is cached."
  (setq azdo-core--token (cons "SECRET-TOKEN" (+ (float-time) 3600))
        azdo-core-auth-method 'az))

(defun azdo-core-test--urls ()
  "URLs requested so far, oldest first."
  (mapcar (lambda (r) (plist-get r :url)) (reverse azdo-core-test--requests)))

(describe "URL parsing"
  (it "parses dev.azure.com PR URLs, with and without user"
    (expect (azdo-core-parse-url
             "https://dev.azure.com/myorg/My%20Project/_git/my%20repo/pullrequest/42")
            :to-equal '(:org "myorg" :project "My Project" :repo "my repo" :id 42))
    (expect (azdo-core-parse-url
             "https://myorg@dev.azure.com/myorg/proj/_git/repo/pullrequest/7?_a=files")
            :to-equal '(:org "myorg" :project "proj" :repo "repo" :id 7)))
  (it "parses visualstudio.com PR URLs"
    (expect (azdo-core-parse-url
             "https://myorg.visualstudio.com/proj/_git/repo/pullrequest/9")
            :to-equal '(:org "myorg" :project "proj" :repo "repo" :id 9))
    (expect (azdo-core-parse-url
             "https://myorg.visualstudio.com/DefaultCollection/proj/_git/repo")
            :to-equal '(:org "myorg" :project "proj" :repo "repo" :id nil)))
  (it "parses git remotes"
    (expect (azdo-core-parse-url "https://myorg@dev.azure.com/myorg/proj/_git/repo")
            :to-equal '(:org "myorg" :project "proj" :repo "repo" :id nil))
    (expect (azdo-core-parse-url "git@ssh.dev.azure.com:v3/myorg/proj/repo")
            :to-equal '(:org "myorg" :project "proj" :repo "repo" :id nil))
    (expect (azdo-core-parse-url "myorg@vs-ssh.visualstudio.com:v3/myorg/proj/repo")
            :to-equal '(:org "myorg" :project "proj" :repo "repo" :id nil))
    (expect (azdo-core-parse-url "ssh://git@ssh.dev.azure.com/v3/myorg/proj/repo.git")
            :to-equal '(:org "myorg" :project "proj" :repo "repo" :id nil)))
  (it "rejects other forges"
    (expect (azdo-core-parse-url "https://github.com/a/b/pull/1") :to-be nil)
    (expect (azdo-core-parse-url nil) :to-be nil))
  (it "builds browse URLs"
    (expect (azdo-core-pr-url "o" "My Project" "r" 3)
            :to-equal "https://dev.azure.com/o/My%20Project/_git/r/pullrequest/3")
    (expect (azdo-core-file-url "o" "p" "r" "src/a.c" 12 "main")
            :to-equal "https://dev.azure.com/o/p/_git/r?path=%2Fsrc%2Fa.c&version=GBmain&line=12&lineEnd=12&lineStartColumn=1&lineEndColumn=1000&lineStyle=plain&_a=contents"))
  (it "builds web URLs of work items, builds and pipelines"
    (expect (azdo-core-web-url "o" "My Project" 'work-item 12)
            :to-equal "https://dev.azure.com/o/My%20Project/_workitems/edit/12")
    (expect (azdo-core-web-url "o" "p" 'build 34)
            :to-equal "https://dev.azure.com/o/p/_build/results?buildId=34")
    (expect (azdo-core-web-url "o" "p" 'pipeline 5)
            :to-equal "https://dev.azure.com/o/p/_build?definitionId=5")
    (expect (azdo-core-web-url "o" "p" 'repo 1) :to-throw 'azdo-core-error)))

(describe "Authentication"
  :var (calls)
  (before-each
    (setq azdo-core--token nil
          azdo-core--token-waiters nil
          azdo-core-auth-method 'az
          calls 0))
  (it "parses az output with CRLF and expires_on"
    (let ((tok (azdo-core--parse-az-token
                "{\"accessToken\": \"abc\",\r\n \"expires_on\": 1796664079}\r\n")))
      (expect tok :to-equal '("abc" . 1796664079.0))))
  (it "falls back to expiresOn"
    (let ((tok (azdo-core--parse-az-token
                "{\"accessToken\": \"abc\", \"expiresOn\": \"2030-01-02 03:04:05.000000\"}")))
      (expect (car tok) :to-equal "abc")
      (expect (> (cdr tok) (float-time)) :to-be t)))
  (it "runs az once for concurrent callers and caches the token"
    (let (results)
      (cl-letf (((symbol-function 'azdo-core-process)
                 (lambda (program args callback _errback &optional _dir)
                   (cl-incf calls)
                   (expect program :to-equal azdo-core-az-program)
                   (expect (member "499b84ac-1321-427f-aa17-267ca6975798" args) :to-be-truthy)
                   (run-at-time 0 nil callback
                                (format "{\"accessToken\":\"T\",\"expires_on\":%d}"
                                        (+ 3600 (truncate (float-time))))))))
        (azdo-core--az-token (lambda (tk) (push tk results)) #'ignore)
        (azdo-core--az-token (lambda (tk) (push tk results)) #'ignore)
        (azdo-core-test--wait (lambda () (= 2 (length results))))
        (azdo-core--az-token (lambda (tk) (push tk results)) #'ignore)
        (expect results :to-equal '("T" "T" "T"))
        (expect calls :to-be 1))))
  (it "still answers the other waiters when one callback fails"
    (let (results)
      (spy-on 'message)
      (cl-letf (((symbol-function 'azdo-core-process)
                 (lambda (_program _args callback _errback &optional _dir)
                   (run-at-time 0 nil callback
                                (format "{\"accessToken\":\"T\",\"expires_on\":%d}"
                                        (+ 3600 (truncate (float-time))))))))
        (azdo-core--az-token (lambda (_) (error "Boom")) #'ignore)
        (azdo-core--az-token (lambda (tk) (push tk results)) #'ignore)
        (azdo-core-test--wait (lambda () results))
        (expect results :to-equal '("T"))
        (expect azdo-core--token-waiters :to-be nil))))
  (it "gives up waiting synchronously after the timeout"
    (let ((azdo-core-sync-timeout 0.2))
      (cl-letf (((symbol-function 'azdo-core-process)
                 (lambda (&rest _) nil)))  ; az never answers
        (expect (azdo-core-sync "GET" "org" "_apis/x")
                :to-throw 'azdo-core-error)
        ;; the stuck az round ends too, so later requests start a new one
        (azdo-core-test--wait (lambda () (null azdo-core--token-waiters)))
        (expect azdo-core--token-waiters :to-be nil))))
  (it "refreshes a token about to expire"
    (setq azdo-core--token (cons "OLD" (+ (float-time) 60)))
    (expect (azdo-core--token-valid-p) :to-be nil))
  (it "reports az failures with a hint"
    (let (err)
      (cl-letf (((symbol-function 'azdo-core-process)
                 (lambda (_p _a _cb errback &optional _d) (funcall errback "not logged in"))))
        (azdo-core--az-token #'ignore (lambda (m) (setq err m)))
        (expect err :to-match "az login"))))
  (it "uses an org-scoped PAT from auth-source as Basic auth"
    (let ((azdo-core-auth-method 'auth-source-pat) header)
      (cl-letf (((symbol-function 'auth-source-search)
                 (lambda (&rest spec)
                   (expect (plist-get spec :user) :to-equal "myorg")
                   (list (list :secret (lambda () "PAT"))))))
        (azdo-core--auth-header "myorg" (lambda (h) (setq header h)) #'ignore)
        (expect header :to-equal (concat "Basic " (base64-encode-string ":PAT" t)))))))

(describe "Requests"
  (before-each
    (azdo-core-test--valid-token)
    (setq azdo-core-test--requests nil))
  (it "hands an error raised in a later callback to the error handler"
    (let ((azdo-core-request-function
           ;; answers later, from a timer, as plz does from a sentinel
           (lambda (_m _u _h _b then _else)
             (run-at-time 0 nil then '(200 . "{\"ok\":true}"))))
          err)
      (azdo-core-request "GET" "org" "_apis/x"
                                 :then (lambda (_) (error "Boom"))
                                 :else (lambda (m) (setq err m)))
      (azdo-core-test--wait (lambda () err))
      (expect err :to-match "GET _apis/x failed: Boom")))
  (it "sends bearer auth, JSON and the api-version"
    (let ((azdo-core-request-function
           (azdo-core-test--fake-http (lambda (&rest _) '(200 . "{\"ok\":true}"))))
          result)
      (azdo-core-request "PATCH" "my org" "p/_apis/x" :body '((title . "T"))
                                 :then (lambda (v) (setq result v)))
      (let ((req (car azdo-core-test--requests)))
        (expect (plist-get req :url)
                :to-equal "https://dev.azure.com/my%20org/p/_apis/x?api-version=7.1")
        (expect (alist-get "Authorization" (plist-get req :headers) nil nil #'equal)
                :to-equal "Bearer SECRET-TOKEN")
        (expect (plist-get req :body) :to-equal '((title . "T"))))
      (expect result :to-equal '((ok . t)))))
  (it "sends a per-call content type, also when it retries"
    (let* ((n 0)
           (azdo-core-auth-function (lambda (_org cb _eb) (funcall cb "Bearer T")))
           (azdo-core-request-function
            (azdo-core-test--fake-http
             (lambda (&rest _) (if (= (cl-incf n) 1) '(401 . "") '(200 . "{}")))))
           (type (lambda (r) (alist-get "Content-Type" (plist-get r :headers) nil nil #'equal))))
      (azdo-core-request "PATCH" "o" "x" :body [((op . "test"))]
                         :content-type "application/json-patch+json")
      (expect (mapcar type azdo-core-test--requests)
              :to-equal '("application/json-patch+json" "application/json-patch+json"))
      (azdo-core-request "POST" "o" "x" :body '((a . 1)))
      (expect (funcall type (car azdo-core-test--requests)) :to-equal "application/json")))
  (it "supports per-request preview api-versions and query parameters"
    (expect (azdo-core--url "o" "p/_apis/policy/evaluations"
                                   '(("artifactId" . "vstfs:///CodeReview/CodeReviewId/g/1"))
                                   "7.1-preview.1")
            :to-equal "https://dev.azure.com/o/p/_apis/policy/evaluations?artifactId=vstfs%3A%2F%2F%2FCodeReview%2FCodeReviewId%2Fg%2F1&api-version=7.1-preview.1"))
  (it "retries once with a fresh token after a 203 sign-in page"
    (let* ((n 0) result az-calls
           (azdo-core-request-function
            (azdo-core-test--fake-http
             (lambda (&rest _)
               (cl-incf n)
               (if (= n 1) '(203 . "<html>Sign in</html>") '(200 . "{\"v\":1}"))))))
      (cl-letf (((symbol-function 'azdo-core-process)
                 (lambda (_p _a callback _e &optional _d)
                   (setq az-calls t)
                   (funcall callback (format "{\"accessToken\":\"NEW\",\"expires_on\":%d}"
                                             (+ 3600 (truncate (float-time))))))))
        (azdo-core-request "GET" "o" "x" :then (lambda (v) (setq result v)))
        (expect n :to-be 2)
        (expect az-calls :to-be t)
        (expect (alist-get "Authorization" (plist-get (car azdo-core-test--requests) :headers)
                           nil nil #'equal)
                :to-equal "Bearer NEW")
        (expect result :to-equal '((v . 1))))))
  (it "gives up after a second 401"
    (let ((azdo-core-request-function
           (azdo-core-test--fake-http (lambda (&rest _) '(401 . ""))))
          err)
      (cl-letf (((symbol-function 'azdo-core-process)
                 (lambda (_p _a callback _e &optional _d)
                   (funcall callback (format "{\"accessToken\":\"NEW\",\"expires_on\":%d}"
                                             (+ 3600 (truncate (float-time))))))))
        (azdo-core-request "GET" "o" "x" :else (lambda (m) (setq err m)))
        (expect (length azdo-core-test--requests) :to-be 2)
        (expect err :to-match "Authentication failed"))))
  (it "calls plz with a symbol method and maps its response"
    (let (seen result)
      (cl-letf (((symbol-function 'plz)
                 (lambda (method url &rest args)
                   (setq seen (list method url (plist-get args :as)))
                   (funcall (plist-get args :then)
                            (make-plz-response :status 200 :body "{\"a\":1}")))))
        (azdo-core--plz-request "PATCH" "https://x" nil "{}"
                                       (lambda (r) (setq result r)) #'ignore))
      (expect seen :to-equal '(patch "https://x" response))
      (expect result :to-equal '(200 . "{\"a\":1}"))))
  (it "reports errors raised while sending instead of losing them"
    (let ((azdo-core-request-function
           (lambda (&rest _) (error "Transport exploded")))
          err)
      (azdo-core-request "GET" "o" "x" :else (lambda (m) (setq err m)))
      (expect err :to-match "Transport exploded"))))

(describe "A replaced azdo-core-auth-function"
  (before-each (setq azdo-core-test--requests nil))
  (it "supplies the Authorization header, for the request's organization"
    (let* (orgs
           (azdo-core-auth-function
            (lambda (org callback _errback)
              (push org orgs)
              (funcall callback "Basic CUSTOM")))
           (azdo-core-request-function
            (azdo-core-test--fake-http (lambda (&rest _) '(200 . "{}")))))
      (azdo-core-sync "GET" "my org" "_apis/x")
      (expect orgs :to-equal '("my org"))
      (expect (alist-get "Authorization" (plist-get (car azdo-core-test--requests) :headers)
                         nil nil #'equal)
              :to-equal "Basic CUSTOM")))
  (it "fails the request without sending it"
    (let ((azdo-core-auth-function
           (lambda (_org _callback errback) (funcall errback "No credentials")))
          (azdo-core-request-function
           (azdo-core-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          err)
      (azdo-core-request "GET" "o" "x" :else (lambda (m) (setq err m)))
      (expect err :to-equal "No credentials")
      (expect azdo-core-test--requests :to-be nil)))
  (it "is asked again when a 401 makes the request retry"
    (let* ((asked 0) result
           (azdo-core-auth-function
            (lambda (_org callback _errback)
              (funcall callback (format "Bearer T%d" (cl-incf asked)))))
           (azdo-core-request-function
            (azdo-core-test--fake-http
             (lambda (&rest _)
               (if (= asked 1) '(401 . "") '(200 . "{\"v\":1}"))))))
      (azdo-core-request "GET" "o" "x" :then (lambda (v) (setq result v)))
      (expect asked :to-be 2)
      (expect (alist-get "Authorization" (plist-get (car azdo-core-test--requests) :headers)
                         nil nil #'equal)
              :to-equal "Bearer T2")
      (expect result :to-equal '((v . 1))))))

(describe "Paging"
  (before-each
    (azdo-core-test--valid-token)
    (setq azdo-core-test--requests nil))
  (defun azdo-core-test--pager (total)
    "Responder serving TOTAL items by $top and $skip."
    (lambda (_m url _b)
      (let ((top (and (string-match "%24top=\\([0-9]+\\)" url) (string-to-number (match-string 1 url))))
            (skip (and (string-match "%24skip=\\([0-9]+\\)" url) (string-to-number (match-string 1 url)))))
        (cons 200 (json-serialize
                   `((value . ,(vconcat (number-sequence (min skip total) (1- (min total (+ skip top))))))))))))
  (it "collects every page until a short one"
    (let ((azdo-core-request-function
           (azdo-core-test--fake-http (azdo-core-test--pager 250)))
          result)
      (azdo-core-request-paged "o" "x" :page-size 100
                                       :then (lambda (v) (setq result v)))
      (expect (length (alist-get 'value result)) :to-be 250)
      (expect (length azdo-core-test--requests) :to-be 3)
      (expect (car (azdo-core-test--urls)) :to-match "%24skip=0")
      (expect (nth 2 (azdo-core-test--urls)) :to-match "%24skip=200")))
  (it "asks once more when the last page is exactly full"
    (let ((azdo-core-request-function
           (azdo-core-test--fake-http (azdo-core-test--pager 200)))
          result)
      (azdo-core-request-paged "o" "x" :page-size 100
                                       :then (lambda (v) (setq result v)))
      (expect (length (alist-get 'value result)) :to-be 200)
      (expect (length azdo-core-test--requests) :to-be 3)))
  (it "stops at the page cap"
    (let ((azdo-core-request-function
           (azdo-core-test--fake-http (azdo-core-test--pager 10000)))
          (azdo-core-max-pages 3)
          result)
      (cl-letf (((symbol-function 'message) #'ignore))
        (azdo-core-request-paged "o" "x" :page-size 10
                                         :then (lambda (v) (setq result v))))
      (expect (length (alist-get 'value result)) :to-be 30)
      (expect (length azdo-core-test--requests) :to-be 3)))
  (it "takes a per-call page cap"
    (let ((azdo-core-request-function
           (azdo-core-test--fake-http (azdo-core-test--pager 10000)))
          (azdo-core-max-pages 3)
          result)
      (cl-letf (((symbol-function 'message) #'ignore))
        (azdo-core-request-paged "o" "x" :page-size 10 :max-pages 5
                                         :then (lambda (v) (setq result v))))
      (expect (length (alist-get 'value result)) :to-be 50)
      (expect azdo-core-max-pages :to-be 3)))
  (it "reports a failing page"
    (let ((azdo-core-request-function
           (azdo-core-test--fake-http
            (lambda (_m url _b)
              (if (string-match-p "skip=10" url) '(500 . "{\"message\":\"boom\"}")
                (cons 200 (json-serialize `((value . ,(vconcat (number-sequence 1 10))))))))))
          err)
      (azdo-core-request-paged "o" "x" :page-size 10 :else (lambda (m) (setq err m)))
      (expect err :to-match "boom"))))

(describe "Request logging"
  (before-each
    (azdo-core-test--valid-token)
    (setq azdo-core-test--requests nil))
  (it "never leaks credentials into errors or the log function"
    (let* (logged
           (azdo-core-log-function (lambda (origin msg) (push (cons origin msg) logged)))
           (azdo-core-request-function
            (azdo-core-test--fake-http
             (lambda (&rest _)
               '(500 . "{\"message\":\"boom, got Bearer SECRET-TOKEN\"}"))))
           err)
      (azdo-core-request "GET" "o" "x" :else (lambda (m) (setq err m)))
      (expect err :to-match "boom")
      (expect err :not :to-match "SECRET-TOKEN")
      (expect (length logged) :to-be 1)
      (expect (cdar logged) :to-match "boom")
      (expect (cdar logged) :not :to-match "SECRET-TOKEN")))
  (it "logs nothing without a log function"
    (let ((azdo-core-log-function nil)
          (azdo-core-request-function
           (azdo-core-test--fake-http (lambda (&rest _) '(500 . "{}"))))
          err)
      (azdo-core-request "GET" "o" "x" :else (lambda (m) (setq err m)))
      (expect err :to-match "HTTP 500")))
  (it "logs to a per-call :log instead of the global function"
    (let* (global mine
           (azdo-core-log-function (lambda (_o m) (push m global)))
           (azdo-core-request-function
            (azdo-core-test--fake-http (lambda (&rest _) '(500 . "{\"message\":\"boom\"}"))))
           err)
      (azdo-core-request "GET" "o" "x" :log (lambda (_o m) (push m mine))
                         :else (lambda (m) (setq err m)))
      (expect err :to-match "boom")
      (expect (length mine) :to-be 1)
      (expect global :to-be nil)))
  (it "keeps the per-call :log across a retry and through paging"
    (let* (mine
           (azdo-core-log-function nil)
           (azdo-core-auth-function (lambda (_org cb _eb) (funcall cb "Bearer T")))
           (n 0)
           (azdo-core-request-function
            (azdo-core-test--fake-http
             (lambda (&rest _)
               (if (= (cl-incf n) 1) '(401 . "") '(500 . "{\"message\":\"boom\"}"))))))
      (azdo-core-request-paged "o" "x" :page-size 10 :log (lambda (_o m) (push m mine))
                               :else #'ignore)
      (expect n :to-be 2)
      (expect (length mine) :to-be 1))))

(describe "Processes"
  (it "reports the exit code and stderr of a failing program"
    (let (err)
      (azdo-core-process "sh" '("-c" "echo oops >&2; exit 3") #'ignore
                         (lambda (m) (setq err m)))
      (azdo-core-test--wait (lambda () err))
      (expect err :to-equal "sh exited with 3: oops")))
  (it "hands stdout to the callback"
    (let (out)
      (azdo-core-process "sh" '("-c" "echo hi") (lambda (o) (setq out o)) #'ignore)
      (azdo-core-test--wait (lambda () out))
      (expect out :to-equal "hi\n"))))

(defvar azdo-core-test--az-calls nil
  "Argument lists given to the fake az, newest first.")

(defun azdo-core-test--fake-az (responder)
  "Return an `azdo-core-az-function' answering with RESPONDER.
RESPONDER gets ARGS and returns (EXIT-CODE STDOUT STDERR)."
  (lambda (args then else)
    (push args azdo-core-test--az-calls)
    (pcase-let ((`(,code ,stdout ,stderr) (funcall responder args)))
      (if (eql code 0)
          (funcall then (cons stdout stderr))
        (funcall else (cons code stderr))))
    nil))

(describe "Azure CLI"
  (before-each (setq azdo-core-test--az-calls nil))
  (it "asks for JSON, pins the organization and parses the output"
    (let ((azdo-core-az-function
           (azdo-core-test--fake-az (lambda (_) '(0 "[{\"id\": 1, \"ok\": false}]" ""))))
          result)
      (azdo-core-az '("pipelines" "list") :org "my org" :project "P"
                    :then (lambda (v) (setq result v)))
      (expect result :to-equal '(((id . 1) (ok))))
      (expect (car azdo-core-test--az-calls)
              :to-equal '("pipelines" "list"
                          "--org" "https://dev.azure.com/my%20org" "--detect" "false"
                          "--project" "P"
                          "--output" "json" "--only-show-errors"))))
  (it "leaves the organization out when none is given"
    (let ((azdo-core-az-function (azdo-core-test--fake-az (lambda (_) '(0 "{}" "")))))
      (azdo-core-az-sync '("group" "list"))
      (expect (car azdo-core-test--az-calls)
              :to-equal '("group" "list" "--output" "json" "--only-show-errors"))))
  (it "returns parsed output synchronously, and nil for empty output"
    (let ((azdo-core-az-function (azdo-core-test--fake-az (lambda (_) '(0 "" "")))))
      (expect (azdo-core-az-sync '("x")) :to-be nil)))
  (it "turns known failures into hints"
    (dolist (case '((1 "ERROR: Please run 'az login' to setup account." "run `az login'")
                    (2 "ERROR: 'boards' is misspelled or not recognized by the system."
                       "az extension add --name azure-devops")
                    (2 "unrecognized arguments: --bogus" "az rejected these arguments")
                    (nil "Searching for program: No such file" "install the Azure CLI")
                    (1 "something else broke" "something else broke")))
      (let ((azdo-core-az-function
             (azdo-core-test--fake-az (lambda (_) (list (nth 0 case) "" (nth 1 case)))))
            err)
        (azdo-core-az '("boards" "query") :else (lambda (m) (setq err m)))
        (expect err :to-match (regexp-quote "az boards query failed: "))
        (expect err :to-match (regexp-quote (nth 2 case))))))
  (it "signals from the synchronous call and scrubs credentials"
    (let ((azdo-core-az-function
           (azdo-core-test--fake-az (lambda (_) '(1 "" "bad Bearer SECRET")))))
      (expect (azdo-core-az-sync '("x")) :to-throw 'azdo-core-error)
      (condition-case e (azdo-core-az-sync '("x"))
        (azdo-core-error (expect (cadr e) :not :to-match "SECRET")))))
  (it "logs failures to :log, else to the global function"
    (let* (global mine
           (azdo-core-log-function (lambda (o m) (push (cons o m) global)))
           (azdo-core-az-function (azdo-core-test--fake-az (lambda (_) '(1 "" "boom")))))
      (azdo-core-az '("x") :else #'ignore :log (lambda (_o m) (push m mine)))
      (expect (length mine) :to-be 1)
      (expect global :to-be nil)
      (azdo-core-az '("x") :else #'ignore)
      (expect (caar global) :to-equal "azdo-core-az")))
  (it "reports invalid JSON and errors raised by THEN"
    (let ((azdo-core-az-function (azdo-core-test--fake-az (lambda (_) '(0 "not json" ""))))
          err)
      (azdo-core-az '("x") :then #'ignore :else (lambda (m) (setq err m)))
      (expect err :to-match "Invalid JSON"))
    (let ((azdo-core-az-function (azdo-core-test--fake-az (lambda (_) '(0 "{}" ""))))
          err)
      (azdo-core-az '("x") :then (lambda (_) (error "Boom")) :else (lambda (m) (setq err m)))
      (expect err :to-equal "az x failed: Boom")))
  (it "stops az after the timeout and answers only once"
    (let* (proc errs
           (azdo-core-az-function
            (lambda (_args _then else)
              (setq proc (make-process :name "azdo-core-test-sleep"
                                       :command '("sleep" "10") :noquery t
                                       :sentinel (lambda (_p _e) (funcall else '(143 . "killed")))))
              proc)))
      (expect (azdo-core-az '("x") :timeout 0.1 :else (lambda (m) (push m errs)))
              :to-be proc)
      (azdo-core-test--wait (lambda () (and errs (not (process-live-p proc)))))
      (accept-process-output nil 0.1)
      (expect (process-live-p proc) :to-be nil)
      (expect errs :to-equal '("az x failed: timed out after 0.1s"))))
  (it "runs the real program with colors and extension installs off"
    (let* ((dir (make-temp-file "azdo-core-az" t))
           (fake (expand-file-name "az" dir))
           (azdo-core-az-program fake)
           result)
      (unwind-protect
          (progn
            (with-temp-file fake
              (insert "#!/bin/sh\n"
                      "echo deprecated >&2\n"
                      "printf '{\"args\":\"%s\",\"color\":\"%s\",\"dyn\":\"%s\"}' "
                      "\"$*\" \"$AZURE_CORE_NO_COLOR\" \"$AZURE_EXTENSION_USE_DYNAMIC_INSTALL\"\n"))
            (set-file-modes fake #o755)
            (setq result (azdo-core-az-sync '("devops" "project" "list") :org "o")))
        (delete-directory dir t))
      (expect result
              :to-equal '((args . "devops project list --org https://dev.azure.com/o --detect false --output json --only-show-errors")
                          (color . "true") (dyn . "no"))))))

;;; azdo-core-test.el ends here
