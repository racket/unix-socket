#lang racket/base

(require racket/file
         racket/os
         rackunit)

(provide
 call-in-custodian
 make-temp-file-name
 test-case*)

(define (call-in-custodian proc)
  (parameterize ((current-subprocess-custodian-mode 'kill))
    (parameterize ((current-custodian (make-custodian)))
      (call-with-continuation-barrier
       (lambda ()
         (dynamic-wind void
                       proc
                       (lambda ()
                         (custodian-shutdown-all (current-custodian)))))))))

;; The name is free again once the file is deleted, so include the
;; process ID to keep another test run from picking the same one
(define (make-temp-file-name)
  (define tmp (make-temporary-file (format "rkttmp-~a-~~a" (getpid))))
  (delete-file tmp)
  tmp)

(define-syntax-rule (test-case* name . body)
  (let ([name-var name])
    (printf "testing: ~a\n" name-var)
    (test-case name-var . body)))
