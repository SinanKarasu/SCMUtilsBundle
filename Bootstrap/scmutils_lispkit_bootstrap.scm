;; LispKit-oriented SCMUtils source bootstrap.
;;
;; This bypasses MIT Scheme's top-level loader/environment wrappers and loads
;; the LispKit-facing working copy from SCMUtilsBundle/LispKit directly.

(import (srfi 219) ; MIT-style nested define shorthand
        (srfi 227)
        (srfi 229)
        (lispkit box)
        (lispkit math util)
        (lispkit system)
        (scheme bitwise)
        (scheme hash-table)
        (scheme repl)
        (scheme stream))

(define core-load load)
(define *scmutils-root*
  (file-path "../LispKit/scmutils-20230902" (source-directory) #t))
(define *scmutils-current-dir* *scmutils-root*)
(define *scmutils-current-file* #f)

(define scmutils:default-object (list 'scmutils:default-object))
(define *scmutils-mutation-warnings* 0)

(define true #t)
(define false #f)

;; LispPadCore's prelude imports `(lispkit base)`, whose `sort` expects the
;; comparator first. SCMUtils and MIT Scheme use `(sort sequence less? [key])`.
(define native-sort sort)
(define (sort seq less? . opt-key)
  (let ((comparator (if (null? opt-key)
                        less?
                        (let ((key (car opt-key)))
                          (lambda (left right)
                            (less? (key left) (key right)))))))
    (native-sort comparator seq)))

(define the-empty-stream stream-null)
(define empty-stream? stream-null?)
(define head stream-car)
(define tail stream-cdr)
(define (stream-head stream count)
  (stream->list count stream))
(define stream-accumulate stream-scan)

(define-syntax cons-stream
  (syntax-rules ()
    ((_ a b)
     (stream-cons a b))))

(define prime-numbers-stream
  (letrec ((next-primes
            (lambda (n)
              (if (prime? n)
                  (cons-stream n (next-primes (+ n 1)))
                  (next-primes (+ n 1))))))
    (next-primes 2)))

(define (default-object? x)
  (eq? x scmutils:default-object))

(define (make-rational n d)
  (/ n d))

(define (exact-rational? x)
  (and (rational? x) (exact? x)))

(define (ratnum? x)
  (and (exact-rational? x) (not (integer? x))))

(define (for-all? xs pred)
  (let loop ((xs xs))
    (or (null? xs)
        (and (pred (car xs))
             (loop (cdr xs))))))

(define (there-exists? xs pred)
  (let loop ((xs xs))
    (and (pair? xs)
         (or (pred (car xs))
             (loop (cdr xs))))))

;; MIT Scheme provides these through its list runtime; SCMUtils assumes they
;; are present long before it loads SRFI-style helpers explicitly.
(define (any pred lis1 . lists)
  (if (null? lists)
      (let loop ((lis lis1))
        (and (pair? lis)
             (let ((value (pred (car lis))))
               (if value
                   value
                   (loop (cdr lis))))))
      (let loop ((lists (cons lis1 lists)))
        (if (there-exists? lists null?)
            #f
            (let ((value (apply pred (map car lists))))
              (if value
                  value
                  (loop (map cdr lists))))))))

(define (every pred lis1 . lists)
  (if (null? lists)
      (let loop ((lis lis1))
        (if (pair? lis)
            (let ((value (pred (car lis))))
              (if (null? (cdr lis))
                  value
                  (and value
                       (loop (cdr lis)))))
            #t))
      (let loop ((lists (cons lis1 lists)))
        (if (there-exists? lists null?)
            #t
            (let ((value (apply pred (map car lists))))
              (let ((tails (map cdr lists)))
                (if (there-exists? tails null?)
                    value
                    (and value
                         (loop tails)))))))))

(define (last-pair xs)
  (if (null? xs)
      (error "last-pair requires a non-empty list")
      (let loop ((xs xs))
        (if (pair? (cdr xs))
            (loop (cdr xs))
            xs))))

(define (except-last-pair xs)
  (cond ((null? xs) '())
        ((null? (cdr xs)) '())
        (else
         (let loop ((xs xs))
           (if (null? (cdr xs))
               '()
               (cons (car xs) (loop (cdr xs))))))))

(define butlast except-last-pair)

(define (equal-hash-mod obj modulus)
  (modulo (equal-hash obj) modulus))

(define (eqv-hash-mod obj modulus)
  (modulo (eqv-hash obj) modulus))

(define fix:+ +)
(define fix:- -)
(define fix:* *)
(define fix:< <)
(define fix:<= <=)
(define fix:= =)
(define fix:> >)
(define fix:>= >=)
(define fix:min min)
(define fix:quotient quotient)
(define fix:remainder remainder)
(define fix:zero? zero?)
(define fix:negative? negative?)
(define fix:fixnum? integer?)
(define fix:and bitwise-and)
(define fix:or bitwise-ior)
(define fix:xor bitwise-xor)
(define fix:lsh arithmetic-shift)

;; MIT Scheme also exposes a parallel exact-integer arithmetic family under
;; `int:`. SCMUtils uses these directly in simplifiers, memoizers, and stream
;; utilities; on LispKit they can map to the ordinary exact integer operators.
(define int:+ +)
(define int:- -)
(define int:* *)
(define int:/ quotient)
(define int:< <)
(define int:<= <=)
(define int:= =)
(define int:> >)
(define int:>= >=)
(define int:quotient quotient)
(define int:remainder remainder)
(define int:modulo modulo)
(define int:zero? zero?)
(define int:negative? negative?)
(define int:positive? positive?)
(define (int:1+ n)
  (+ n 1))
(define (int:-1+ n)
  (- n 1))
(define (int:negate n)
  (- n))
(define (int:abs n)
  (abs n))
(define (int:->flonum n)
  (exact->inexact n))

(define (fix:1+ n)
  (+ n 1))

(define (fix:-1+ n)
  (- n 1))

(define (fix:negate n)
  (- n))

(define (fix:ceiling-lg n)
  (let loop ((k 0) (power 1))
    (if (>= power n)
        k
        (loop (+ k 1) (arithmetic-shift power 1)))))

(define (trace-both procedure)
  procedure)

(define trace trace-both)

(define (make-apply-hook procedure extra)
  (let ((tag (vector procedure extra)))
    (lambda/tag tag args
      (apply (vector-ref tag 0) args))))

(define (apply-hook? hook)
  (and (procedure/tag? hook)
       (vector? (procedure-tag hook))
       (= (vector-length (procedure-tag hook)) 2)))

(define (apply-hook-procedure hook)
  (vector-ref (procedure-tag hook) 0))

(define (apply-hook-extra hook)
  (vector-ref (procedure-tag hook) 1))

(define (set-apply-hook-procedure! hook procedure)
  (vector-set! (procedure-tag hook) 0 procedure))

(define (set-apply-hook-extra! hook extra)
  (vector-set! (procedure-tag hook) 1 extra))

(define (make-initialized-list k init-proc)
  (let loop ((i (- k 1)) (acc '()))
    (if (< i 0)
        acc
        (loop (- i 1) (cons (init-proc i) acc)))))

(define (make-initialized-vector k initialization)
  (let ((v (make-vector k)))
    (let loop ((i 0))
      (if (< i k)
          (begin
            (vector-set! v i (initialization i))
            (loop (+ i 1)))
          v))))

(define (write-line object . rest)
  (let ((port (if (pair? rest) (car rest) (current-output-port))))
    (write object port)
    (newline port)))

(define (environment-initialized? environment symbol)
  (guard (ex (else #f))
    ;; `environment-lookup` can return placeholder cells like `#<? name>`
    ;; for unresolved top-level bindings; `eval` only succeeds once the
    ;; binding is actually usable in the target environment.
    (eval symbol environment)
    #t))

(define (arity-range-of arity)
  (cond ((integer? arity)
         (if (< arity 0)
             (cons 0 #f)
             (cons arity arity)))
        ((pair? arity) arity)
        (else (procedure-arity-range arity))))

(define (procedure-arity-min arity)
  (car (arity-range-of arity)))

(define (procedure-arity-max arity)
  (cdr (arity-range-of arity)))

(define (close-syntax x env) x)
(define (scmutils-macro-rename sym) sym)
(define (scmutils-macro-compare a b) (eq? a b))
(define (sc-macro-transformer proc)
  (lambda (args)
    (proc (cons 'scmutils-macro args) '())))
(define (rsc-macro-transformer proc)
  (lambda (args)
    (proc (cons 'scmutils-macro args) '())))
(define (er-macro-transformer proc)
  (lambda (args)
    (proc (cons 'scmutils-macro args)
          scmutils-macro-rename
          scmutils-macro-compare)))

(define (scmutils-mutation-warning who pair value)
  (if (< *scmutils-mutation-warnings* 8)
      (begin
        (set! *scmutils-mutation-warnings* (+ *scmutils-mutation-warnings* 1))
        (display ";; scmutils compatibility ignored ")
        (write who)
        (display " on immutable pair: ")
        (write pair)
        (display " <- ")
        (write value)
        (newline))))

(define (substring? needle haystack)
  (let ((n (string-length needle))
        (m (string-length haystack)))
    (let loop ((i 0))
      (cond ((> (+ i n) m) #f)
            ((string=? needle (substring haystack i (+ i n))) #t)
            (else (loop (+ i 1)))))))

(define (string-search-forward needle haystack)
  (let ((n (string-length needle))
        (m (string-length haystack)))
    (let loop ((i 0))
      (cond ((> (+ i n) m) #f)
            ((string=? needle (substring haystack i (+ i n))) i)
            (else (loop (+ i 1)))))))

(define (string-head s n)
  (substring s 0 n))

(define (string-tail s n)
  (substring s n (string-length s)))

;; Minimal MIT-style char-set/string search helpers used by SCMUtils'
;; expression display layer.
(define (char-set . chars)
  chars)

(define (char-in-set? ch chars)
  (if (procedure? chars)
      (chars ch)
      (there-exists? chars
                     (lambda (candidate)
                       (char=? ch candidate)))))

(define (char-set-predicate chars)
  (lambda (ch)
    (char-in-set? ch chars)))

(define (string-find-next-char-in-set string chars . rest)
  (let ((start (if (pair? rest) (car rest) 0))
        (end (if (and (pair? rest) (pair? (cdr rest)))
                 (cadr rest)
                 (string-length string))))
    (let loop ((i start))
      (cond ((>= i end) #f)
            ((char-in-set? (string-ref string i) chars) i)
            (else (loop (+ i 1)))))))

(define (substring-find-next-char-in-set string start end chars)
  (string-find-next-char-in-set string chars start end))

(define (string-suffix? suffix s)
  (let ((n (string-length suffix))
        (m (string-length s)))
    (and (<= n m)
         (string=? suffix (substring s (- m n) m)))))

(define (string-last-index s ch)
  (let loop ((i (- (string-length s) 1)))
    (cond ((< i 0) #f)
          ((char=? (string-ref s i) ch) i)
          (else (loop (- i 1))))))

(define (path-directory path)
  (let ((i (string-last-index path #\/)))
    (if i (substring path 0 i) *scmutils-root*)))

(define (path-has-extension? path)
  (let ((dot (string-last-index path #\.))
        (slash (string-last-index path #\/)))
    (and dot (or (not slash) (> dot slash)))))

(define (ensure-scm-extension path)
  (if (path-has-extension? path)
      path
      (string-append path ".scm")))

(define (absolute-path? path)
  (and (> (string-length path) 0)
       (char=? (string-ref path 0) #\/)))

(define (resolve-scmutils-path file)
  (let* ((base (if (absolute-path? file)
		   file
		   (string-append *scmutils-current-dir* "/" file)))
         (candidate (ensure-scm-extension base)))
    candidate))

(define (with-scmutils-dir dir thunk)
  (let ((previous *scmutils-current-dir*))
    (dynamic-wind
      (lambda () (set! *scmutils-current-dir* dir))
      thunk
      (lambda () (set! *scmutils-current-dir* previous)))))

(define (synchronize-environment! target-environment source-environment)
  (for-each
   (lambda (entry)
     (let ((name (car entry)))
       (let ((value (environment-lookup source-environment name)))
         (if (environment-bound? target-environment name)
             (if (and (not (environment-initialized? target-environment name))
                      (environment-assignable? target-environment name))
                 (environment-assign! target-environment name value))
             (environment-define target-environment name value)))))
   (environment-bindings source-environment)))

(define *derived-environment-parents* '())

(define (register-derived-environment! derived-environment parent-environment)
  (set! *derived-environment-parents*
        (cons (cons derived-environment parent-environment)
              *derived-environment-parents*))
  derived-environment)

(define (derived-environment-parent environment)
  (let ((entry (assq environment *derived-environment-parents*)))
    (and entry (cdr entry))))

(define (seed-environment! target-environment source-environment)
  (for-each
   (lambda (entry)
     (let ((name (car entry))
           (value (environment-lookup source-environment (car entry))))
       (if (environment-bound? target-environment name)
           (if (environment-assignable? target-environment name)
               (environment-assign! target-environment name value))
           (environment-define target-environment name value))))
   (environment-bindings source-environment)))

(define (synchronize-environment-chain! environment)
  (let ((parent (derived-environment-parent environment)))
    (if parent
        (begin
          (synchronize-environment-chain! parent)
          (synchronize-environment! environment parent))
        (if (not (eq? environment scmutils-base-environment))
            (synchronize-environment! environment scmutils-base-environment)))))

(define (load file . env)
  (let* ((target (resolve-scmutils-path file))
         (previous-dir *scmutils-current-dir*)
         (previous-file *scmutils-current-file*))
    (display ";; load ")
    (display target)
    (newline)
    (if (string-suffix? "/general/line-prefix.scm" target)
        (begin
          (display ";; skipped MIT custom port layer in line-prefix.scm")
          (newline))
        (dynamic-wind
          (lambda ()
            (set! *scmutils-current-dir* (path-directory target))
            (set! *scmutils-current-file* target)
            (if (and (pair? env)
                     (environment? (car env)))
                (synchronize-environment-chain! (car env))))
          (lambda ()
            (if (pair? env)
                (core-load target (car env))
                (core-load target)))
          (lambda ()
            (set! *scmutils-current-dir* previous-dir)
            (set! *scmutils-current-file* previous-file))))))

(define (load-option . args) #t)
(define (ge . args)
  (if (and (pair? args) (environment? (car args)))
      (let ((target-environment (car args)))
        (synchronize-environment-chain! target-environment)
        (synchronize-environment! scmutils-base-environment target-environment)
        (if (environment-bound? target-environment '*environment*)
            (publish-binding! scmutils-base-environment
                              '*environment*
                              (environment-lookup target-environment '*environment*)))
        target-environment)
      scmutils-base-environment))
(define (add-subsystem-identification! . args) #t)
(define (start-canonicalizing-symbols! . args) #t)
(define (start-preserving-case! . args) #t)
(define (start-scmutils-print . args) #t)
(define (init-amb . args) #t)
(define (get-subsystem-identification-string . args) "LispKit 0.0")
(define current-load-pathname (lambda () *scmutils-current-file*))
(define (pathname? x) (string? x))
(define (directory-pathname path) (path-directory path))
(define (directory-namestring path) (path-directory path))
(define (with-working-directory-pathname path thunk)
  (let ((dir (if (absolute-path? path) path (string-append *scmutils-current-dir* "/" path))))
    (with-scmutils-dir dir thunk)))
(define user-initial-environment (interaction-environment))
(define system-global-environment user-initial-environment)
(define scmutils-base-environment user-initial-environment)
(define (publish-binding! environment name value)
  (if (environment-bound? environment name)
      (if (environment-assignable? environment name)
          (environment-assign! environment name value))
      (environment-define environment name value)))
(publish-binding! scmutils-base-environment 'the-empty-stream the-empty-stream)
(publish-binding! scmutils-base-environment 'empty-stream? empty-stream?)
(publish-binding! scmutils-base-environment 'head head)
(publish-binding! scmutils-base-environment 'tail tail)
(publish-binding! scmutils-base-environment 'stream-head stream-head)
(publish-binding! scmutils-base-environment 'stream-accumulate stream-accumulate)
(define (extend-top-level-environment parent-environment)
  (let ((derived-environment (environment)))
    (seed-environment! derived-environment parent-environment)
    (register-derived-environment! derived-environment parent-environment)))
(define generic-environment (extend-top-level-environment scmutils-base-environment))
(define user-generic-environment (extend-top-level-environment generic-environment))
(define symbolic-environment (extend-top-level-environment scmutils-base-environment))
(define rule-environment symbolic-environment)
(define unspecific (void))
(define (undefined-value? x) (void? x))
(define microcode-id/operating-system 'unix)
(define microcode-id/operating-system-variant "LispKit")
(define exact->inexact inexact)
(define inexact->exact exact)
(define flo:+ +)
(define flo:- -)
(define flo:* *)
(define flo:/ /)
(define flo:= =)
(define flo:< <)
(define flo:<= <=)
(define flo:> >)
(define flo:>= >=)
(define flo:abs abs)
(define flo:sqrt sqrt)
(define flo:exp exp)
(define flo:log log)
(define flo:sin sin)
(define flo:cos cos)
(define flo:tan tan)
(define flo:asin asin)
(define flo:acos acos)
(define flo:atan atan)
(define flo:atan2 atan)
(define (flo:zero? x) (= x 0.0))
(define (flo:flonum? x) (and (real? x) (inexact? x)))
(define load-debugging-info-on-demand? #f)
(define derivative-symbol 'D)
(define *parser-canonicalize-symbols?* #t)
(define (hash-table/key-list table)
  (hash-table-keys table))
(define (ignore-errors thunk) #f)
(define (add-gc-daemon! . args) #t)
(define (gc-reclaimed-object? . args) #f)
(define (set-car! pair value)
  (cond ((mpair? pair) (set-mcar! pair value))
        ((pair? pair) (scmutils-mutation-warning 'set-car! pair value))
        (else (error "set-car!: expected pair" pair))))
(define (set-cdr! pair value)
  (cond ((mpair? pair) (set-mcdr! pair value))
        ((pair? pair) (scmutils-mutation-warning 'set-cdr! pair value))
        (else (error "set-cdr!: expected pair" pair))))
(define (weak-cons a d) (mcons a d))
(define (weak-car pair) (if (mpair? pair) (mcar pair) (car pair)))
(define (weak-cdr pair) (if (mpair? pair) (mcdr pair) (cdr pair)))
(define (weak-pair? pair) (or (mpair? pair) (pair? pair)))
(define (weak-set-car! pair value)
  (if (mpair? pair)
      (set-mcar! pair value)
      (set-car! pair value)))
(define (weak-set-cdr! pair value)
  (if (mpair? pair)
      (set-mcdr! pair value)
      (set-cdr! pair value)))
(define (weak-pair/car? x)
  (and (weak-pair? x) (not (gc-reclaimed-object? (weak-car x)))))
(define (make-eq-hash-table)
  (make-hash-table eq? hash-by-identity))
(define (make-key-weak-eq-hash-table)
  (make-hash-table eq? hash-by-identity))
(define (make-key-ephemeral-eq-hash-table)
  (make-hash-table eq? hash-by-identity))
;; SCMUtils still expects MIT Scheme's 1d-table API in a few places.
;; Preserve eq?-key semantics so memoizers and property tables behave
;; like the original runtime.
(define (make-1d-table)
  (make-key-weak-eq-hash-table))
(define (|1d-table?| table)
  (hash-table? table))
(define (|1d-table/get| table key default)
  (hash-table-ref/default table key default))
(define (|1d-table/put!| table key value)
  (hash-table-set! table key value)
  value)
(define hash-table-entry-type:key-ephemeral 'hash-table-entry-type:key-ephemeral)
(define hash-table-entry-type:key&datum-weak 'hash-table-entry-type:key&datum-weak)
(define (make-hash-table-type hash eql . args)
  (list hash eql))
(define *scmutils-hash-modulus* 536870911)
(define (normalize-hash-function hash)
  (if (procedure? hash)
      (let ((min-arity (procedure-arity-min hash))
            (max-arity (procedure-arity-max hash)))
        (if (and (<= min-arity 1)
                 (or (not max-arity) (>= max-arity 1)))
            hash
            (lambda (key)
              (hash key *scmutils-hash-modulus*))))
      equal-hash))
(define (hash-table-constructor type-or-hash . rest)
  (let ((hash (if (pair? type-or-hash) (car type-or-hash) type-or-hash))
        (eql (if (pair? type-or-hash)
                 (cadr type-or-hash)
                 (if (pair? rest) (car rest) equal?))))
    (lambda () (make-hash-table eql (normalize-hash-function hash)))))
(define (weak-hash-table/constructor hash eql . args)
  (hash-table-constructor hash eql))
(define (strong-hash-table/constructor hash eql . args)
  (hash-table-constructor hash eql))
(define (hash-table/get table key default)
  (hash-table-ref/default table key default))
(define (hash-table/put! table key value)
  (hash-table-set! table key value))
(define (hash-table/remove! table key)
  (hash-table-delete! table key))
(define (hash-table/intern! table key generator)
  (hash-table-intern! table key generator))
(define (hash-table/for-each table proc)
  (hash-table-for-each proc table))
;; SCMUtils relies on SRFI-1 style reducers in several kernel/calculus
;; paths, but the minimal LispKit bootstrap environment does not publish
;; them.
(define (reduce f identity items)
  (if (null? items)
      identity
      (let loop ((accumulator (car items))
                 (rest (cdr items)))
        (if (null? rest)
            accumulator
            (loop (f accumulator (car rest))
                  (cdr rest))))))
(define (reduce-right f identity items)
  (if (null? items)
      identity
      (let loop ((rest items))
        (if (null? (cdr rest))
            (car rest)
            (f (car rest) (loop (cdr rest)))))))
(define (make-line-prefix-port port prefix) port)
(define (pp object . rest)
  (let ((port (if (pair? rest) (car rest) (current-output-port))))
    (write object port)
    (newline port)))
(define pp-line-prefix
  (lambda (prefix)
    (opt*-lambda (object (port scmutils:default-object) . rest)
      (apply pp
             object
             (if (default-object? port)
                 (current-output-port)
                 port)
             rest))))
(define pp-comment (pp-line-prefix ";"))
(define repl:write-result-hash-numbers? #f)
(define-syntax declare (syntax-rules () ((_ . rest) (begin))))
(define-syntax named-lambda
  (syntax-rules ()
    ((_ (name . formals) body ...)
     (letrec ((name (lambda formals body ...)))
       name))
    ((_ name formals body ...)
     (letrec ((name (lambda formals body ...)))
       name))))
(define-syntax define-integrable
  (syntax-rules ()
    ((_ (name . formals) body1 ... body2)
     (define (name . formals) body1 ... body2))
    ((_ name value)
     (define name value))
    ((_ name)
     (define name #f))))
(define-syntax fluid-let
  (syntax-rules ()
    ((_ () body ...)
     (begin body ...))
    ((_ ((name value)) body ...)
     ((lambda (saved)
        (dynamic-wind
          (lambda ()
            (let ((tmp name))
              (set! name saved)
              (set! saved tmp)))
          (lambda () body ...)
          (lambda ()
            (let ((tmp name))
              (set! name saved)
              (set! saved tmp)))))
      value))
    ((_ ((name value) more ...) body ...)
     (fluid-let ((name value))
       (fluid-let (more ...) body ...)))))
(define-syntax access
  (syntax-rules ()
    ((_ name env)
     (environment-lookup env 'name))))

(load "general/comutils")
(load "general/load")
(load "kernel/load")
(set! user-generic-environment (extend-top-level-environment generic-environment))
(environment-define user-generic-environment
                    '*environment*
                    'user-generic-environment)
(load "simplify/load")
(load "display/load")
;; [scmutils-lispkit] defer MIT compiler/enclose subsystem for now
;; (load "enclose/load")
(load "numerics/load")
(load "numerics/statistics/cluster")
(load "poly/load")
(load "kernel/litfun")
(load "solve/load")
(load "units/load")
(load "mechanics/load")
(load "calculus/load")
(ge user-generic-environment)

(display ";; scmutils bootstrap completed")
(newline)
