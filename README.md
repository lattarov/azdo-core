# azdo-core

Handles Azure DevOps authentication, REST requests, paging, URLs, and
runs the Azure CLI for its JSON output.


## Requirements 
- [plz](https://github.com/alphapapa/plz.el)
- Emacs 28.1+

## API

| Function                                                                                      | Purpose                                                                                                                                                                                                                                                                                                                           |
|-----------------------------------------------------------------------------------------------|-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `azdo-core-request` METHOD ORG PATH `&key` query body content-type api-version then else log  | Asynchronous request. THEN gets the parsed JSON (alists and lists; `null`/`false` → nil), ELSE an error message with credentials removed. LOG replaces `azdo-core-log-function` for this call. BODY is sent as CONTENT-TYPE (default `application/json`).                                                                         |
| `azdo-core-sync` METHOD ORG PATH `&rest` ARGS                                                 | The same request, but synchronous. Signals `azdo-core-error`.                                                                                                                                                                                                                                                                     |
| `azdo-core-request-paged` ORG PATH `&key` query page-size then else api-version log max-pages | GETs every page of a `$top`/`$skip` listing, up to MAX-PAGES (default `azdo-core-max-pages`) pages.                                                                                                                                                                                                                               |
| `azdo-core-sync-paged` ORG PATH `&rest` ARGS                                                  | Synchronous paged listing.                                                                                                                                                                                                                                                                                                        |
| `azdo-core-az` ARGS `&key` org project then else log timeout                                  | Runs `az ARGS --output json --only-show-errors` and hands THEN the parsed JSON. ORG adds `--org` and `--detect false`, PROJECT adds `--project`. ELSE gets a message with a hint (`az login`, the azure-devops extension, rejected arguments). Stops az after TIMEOUT (default `azdo-core-sync-timeout`) and returns the process. |
| `azdo-core-az-sync` ARGS `&rest` KEYS                                                         | The same, synchronous. Signals `azdo-core-error`.                                                                                                                                                                                                                                                                                 |
| `azdo-core-parse-url` URL                                                                     | Turns a PR or git remote URL into `(:org :project :repo :id)`.                                                                                                                                                                                                                                                                    |
| `azdo-core-pr-url`, `azdo-core-file-url`                                                      | Web URLs of a PR, or of a file at a line.                                                                                                                                                                                                                                                                                         |
| `azdo-core-web-url` ORG PROJECT KIND ID                                                       | Web URL of a `work-item`, `build` (run) or `pipeline`.                                                                                                                                                                                                                                                                            |
| `azdo-core-process` PROGRAM ARGS CALLBACK ERRBACK `&optional` DIR                             | Runs a program asynchronously and hands its stdout to CALLBACK.                                                                                                                                                                                                                                                                   |
| `azdo-core-wait` DONE-P WHAT                                                                  | Processes input until DONE-P is true, or `azdo-core-sync-timeout` passes.                                                                                                                                                                                                                                                         |
| `azdo-core-clear-token`                                                                       | Command: forgets the cached token.                                                                                                                                                                                                                                                                                                |
| `azdo-core-get`, `-hex`, `-unhex`, `-strip-ref`, `-parse-json`, `-scrub`                      | Small helpers.                                                                                                                                                                                                                                                                                                                    |

## Development

```sh
make test      # buttercup specs, in emacs -Q
make compile   # byte-compile, warnings are errors
make checkdoc  # fails on any checkdoc diagnostic
```
## Trademarks

azdo-core is an independent project. It has no relation to Microsoft,
Azure or any associated brand, and is not affiliated with, sponsored by
or endorsed by Microsoft.

Microsoft, Azure and Microsoft Entra are trademarks of the Microsoft
group of companies. They are used here only to name the services
azdo-core works with.
