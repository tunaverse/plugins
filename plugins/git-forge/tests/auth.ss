#!tuna
(import (tuna) (test) (test-runner) (git) (git-status) (options) (tables) (forges)
        (git-status-test) (git-forge) (git-forge model) (git-forge failure) (git-forge auth)
        (git-forge-test github) (git-forge-test repositories))

(define (path name) (string-append (getenv "HOME") "/" name))

(define git git-forge-test/repositories:run!)

(git-forge-test/github:install-gh!)
(git-forge-test/github:start!)

(git-forge-test/repositories:forge! "octo/widget" "forker/widget")

(define folder (git-forge-test/repositories:clone! "octo/widget" (path "clone")))

;; What gh then answers any host it is asked about with.
(putenv "GH_ENTERPRISE_TOKEN" "enterprise-token")

;; Every host's API is the test GitHub, so a request for any of them is seen.
(define (serve! hosts)
  (options:set! git-forge:api-addresses
    (map (lambda (host) (cons host (git-forge-test/github:address))) hosts)))

(define (pulls-of host)
  (git-forge:pulls (git-forge/model:make-repository (git-forge/model:make-host 'github host) "octo" "widget")))

(define (kind-of request)
  (guard (c [(git-forge/failure:failure? c) (git-forge/failure:failure-kind c)])
    (git-forge:refresh request)
    'answered))

(define strangers '("github.com.evil.example" "notgithub.example" "github.com." "x.github.com" "github.ghe.com.evil.example"))

(define (reset! hosts)
  (git-forge-test/github:reset!)
  (git-forge-test/github:answer! '("pullRequests(states: OPEN") "pulls")
  (git-forge-test/github:answer! '("issues(states: OPEN") "issues")
  (serve! hosts))

(define (status-of address)
  (git folder "remote" "set-url" "origin" address)
  (git-status:show (git:find-repository folder))
  (git-status-test:settle!)
  (git-status-test:status))

(define (forge-shown? lines)
  (exists (lambda (l) (or (git-status-test:contains? l "gh ") (git-status-test:contains? l "Pull")
                          (git-status-test:contains? l "Issues")))
    lines))

(test "a host that only looks like GitHub's shows nothing in a status buffer, and no token is asked for it or sent to it"
  (reset! strangers)
  (for-each (lambda (host)
              (check (not (forge-shown? (status-of (string-append "git@" host ":octo/widget.git"))))))
    strangers)
  (check (not (forge-shown? (status-of "https://evil.example?x.github.com/octo/widget"))))
  (check (not (forge-shown? (status-of "https://g\x456;thub.com/octo/widget"))))
  (check-equal? (map (lambda (host) 'unsupported) strangers) (map (lambda (host) (kind-of (pulls-of host))) strangers))
  (check-equal? '() (git-forge-test/github:requests)))

(test "a host gh is signed in to needs no setup, nor does github.com, a ghe.com tenant, a host of forges:forges or GH_HOST"
  (define hosts '("github.corp.example" "github.com" "tenant.ghe.com" "code.corp.example" "github.env.example"))
  (reset! hosts)
  (git-forge-test/github:trust! '("github.corp.example"))
  (tables:set! forges:forges 'corp (forges:forge (forges:kind github) '("code.corp.example") #f))
  (putenv "GH_HOST" "github.env.example")
  (check-equal? '(answered answered answered answered answered) (map (lambda (host) (kind-of (pulls-of host))) hosts))
  (check (forge-shown? (status-of "git@github.corp.example:octo/widget.git")))
  (putenv "GH_HOST" "")
  (tables:remove! forges:forges 'corp))

(test "the token goes only to an address that has the host it is for"
  (define crafted "evil.example?x.github.com")
  (reset! '())
  (tables:set! forges:forges 'crafted (forges:forge (forges:kind github) (list crafted) #f))
  (let ([calls (git-forge-test/github:gh-calls)])
    (check-equal? 'insecure (kind-of (pulls-of crafted)))
    (check-equal? calls (git-forge-test/github:gh-calls)))
  (tables:remove! forges:forges 'crafted))
