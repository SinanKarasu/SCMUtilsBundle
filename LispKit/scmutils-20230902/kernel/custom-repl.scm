;; [scmutils-lispkit] LispPad/LispKit owns the host REPL integration.
;; Preserve the public names SCMUtils expects without trying to patch LispKit's
;; evaluator or transcript plumbing.

(define (scmutils/repl-eval s-expression environment repl)
  (error "SCMUtils custom REPL hook is unavailable in LispPadDev"
         s-expression
         environment
         repl))

(define (scmutils/repl-write objects s-expression repl)
  (for-each (lambda (object)
              (write object)
              (newline))
            objects))

(define (start-scmutils-print)
  'unsupported-in-lisppaddev)

(define (stop-scmutils-print)
  'unsupported-in-lisppaddev)

(define (edwin-port? port)
  #f)

(define (edwin/transcript-write . args)
  #f)

(define (display-expression)
  (*last-expression-printed*))

(define de display-expression)
