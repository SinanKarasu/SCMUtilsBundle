                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;                  UTILS.SCM
;;; A few utilities
;;; 5/9/03 (gjs) -- redistributed most list, sets, and table procedures to GENERAL/.
;;; 9/15/89 (gjs) -- added FORALL, EXISTS; moved ACCUMULATION, INVERSE-ACCUMULATION here.
;;; 7/16/89 (mh) correcting bug in DEFAULT-LOOKUP
;;; 9/22/89 (gjs) reduce->a-reduce

;; [scmutils-lispkit] stripped MIT declare form

(define (do-up low hi proc)
  ;; execute PROC for values beginning at LOW up to HI (exclusive)
  (if (fix:< low hi)
      (begin (proc low)
	     (do-up (fix:+ low 1) hi proc))))

(define (do-down hi low proc)
  ;; execute PROC for values beginning at HI down to LOW (exclusive)
  (if (fix:< low hi)
      (begin (proc hi)
	     (do-down (fix:- hi 1) low proc))))

(define (sign x)
   (cond ((> x 0) 1)
	((< x 0) -1)
	(else 0)))


(define (defer-application f)
  (lambda (x)
    (if (procedure? x)
	(defer-application (compose f x))
	(f x))))
  
                                                                                          
          
  

(define make-pairwise-test
  (lambda (pred)
    (lambda args
      (define (loop x y rem)
	(and (pred x y)
	     (or (null? rem)
		 (loop y (car rem) (cdr rem)))))
      (if (or (null? args) (null? (cdr args)))
	  (error "Pred needs 2 args" pred args)
	  (loop (car args) (cadr args) (cddr args))))))

(define (all-equal? lst)
  (define (lp lst)
    (if (null? (cdr lst))
	#t
	(and (equal? (car lst) (cadr lst))
	     (lp (cdr lst)))))
  (if (null? lst)
      #t
      (lp lst)))


  
                    
                              
                
                              
                
          
                                                   
                                   
                                    
                                                                     
  

(define accumulation
  (lambda (operation identity)
    (lambda rest
      (define (loop accum rem)
	(if (null? rem)
	    accum
	    (loop (operation accum (car rem)) (cdr rem))))
      (cond ((null? rest) identity)
	    ((null? (cdr rest)) (car rest))
	    (else (loop (car rest) (cdr rest)))))))

(define inverse-accumulation
  (lambda (operation1 operation2 invop identity)
    (lambda rest
      (define (loop accum rem)
	(if (null? rem)
	    accum
	    (loop (operation2 accum (car rem)) (cdr rem))))
      (cond ((null? rest) identity)
	    ((null? (cdr rest)) (invop (car rest)))
	    ((null? (cddr rest)) (operation1 (car rest) (cadr rest)))
	    (else (operation1 (car rest) (loop (cadr rest) (cddr rest))))))))


(define (left-circular-shift l)
  (if (or (null? l) (null? (cdr l)))
      l
      (append (cdr l) (list (car l)))))

(define (right-circular-shift l)
  (if (or (null? l) (null? (cdr l)))
      l
      (let ((r (reverse l)))
        (cons (car r) (reverse! (cdr r))))))

;;; Functional operators

;;; Arity is important to special case.

(define *at-least-zero* '(0 . #f))
(define *exactly-zero* '(0 . 0))
(define *at-least-one* '(1 . #f))
(define *exactly-one* '(1 . 1))
(define *at-least-two* '(2 . #f))
(define *exactly-two* '(2 . 2))
(define *at-least-three* '(3 . #f))
(define *exactly-three* '(3 . 3))
(define *one-or-two*    '(1 . 2))

(define (normalize-arity arity)
  (cond ((not arity) #f)
	((and (pair? arity)
	      (or (number? (cdr arity))
		  (eq? (cdr arity) #f)))
	 arity)
	((number? arity)
	 (if (fix:< arity 0)
	     (cons (- (- arity) 1) #f)
	     (cons arity arity)))
	((pair? arity)
	 (let loop ((rest arity) (amin #f) (amax #f) (open? #f))
	   (if (null? rest)
	       (if amin
		   (cons amin (if open? #f amax))
		   #f)
	       (let ((value (car rest)))
		 (cond ((number? value)
			(if (fix:< value 0)
			    (let ((min-value (- (- value) 1)))
			      (loop (cdr rest)
				    (if amin (min amin min-value) min-value)
				    amax
				    #t))
			    (loop (cdr rest)
				  (if amin (min amin value) value)
				  (if open?
				      amax
				      (if amax (max amax value) value))
				  open?)))
		       (else
			(error "Unsupported arity representation" arity value)))))))
	(else
	 (error "Unsupported arity representation" arity))))

(define (exactly-n? arity)
  (let ((arity (normalize-arity arity)))
    (and arity
	 (number? (cdr arity))
	 (fix:= (car arity) (cdr arity)))))

(define (any-number? arity)
  (pair:eq? (normalize-arity arity) *at-least-zero*))

(define (compose . fs)
  (compose-n fs))

(define (compose-n fs)
  (define (lp fs)
    (cond ((null? (cdr fs)) (car fs))
	  (else (compose-2 (car fs) (lp (cdr fs))))))
  (cond ((null? fs) identity)
	((null? (cdr fs)) (car fs))
	(else				;compose-bin preserves arity
	 (compose-bin (lp (butlast fs))
		      (car (last-pair fs))))))

(define (identity x) x)

(define (compose-2 f g)
  (cond ((pair? g)
	 (lambda x
	   (apply f
		  (map (lambda (gi)
			 (apply gi x))
		       g))))
	(else
	 (lambda x
	   (f (apply g x))))))

(define (compose-bin f g)
  (cond ((pair? g)
	 (let ((a
		(a-reduce joint-arity
			  (map procedure-arity-range g))))
	   (cond ((pair:eq? a *at-least-zero*)
		  (lambda x
		    (apply f
			   (map
			    (lambda (gi)
			      (apply gi x))
			    g))))
		 ((pair:eq? a *exactly-zero*)
		  (lambda ()
		    (apply f
			   (map (lambda (gi)
				  (gi))
				g))))
		 ((pair:eq? a *at-least-one*)
		  (lambda (x . y)
		    (apply f
			   (map (lambda (gi)
				  (apply gi x y))
				g))))
		 ((pair:eq? a *exactly-one*)
		  (lambda (x)
		    (apply f
			   (map (lambda (gi)
				  (gi x))
				g))))

		 ((pair:eq? a *at-least-two*)
		  (lambda (x y . z)
		    (apply f
			   (map (lambda (gi)
				  (apply gi x y z))
				g))))
		 ((pair:eq? a *exactly-two*)
		  (lambda (x y)
		    (apply f
			   (map (lambda (gi)
				  (gi x y))
				g))))

		 ((pair:eq? a *at-least-three*)
		  (lambda (u x y . z)
		    (apply f
			   (map (lambda (gi)
				  (apply gi u x y z))
				g))))
		 ((pair:eq? a *exactly-three*)
		  (lambda (x y z)
		    (apply f
			   (map (lambda (gi)
				  (gi x y z))
				g))))
		 ((pair:eq? a *one-or-two*)
		  (opt*-lambda (x (y scmutils:default-object))
		    (if (default-object? y)
			(apply f
			       (map (lambda (gi)
				      (gi x))
				    g))
			(apply f
			       (map (lambda (gi)
				      (gi x y))
				    g)))))
		 (else
		  (lambda x
		    (apply f
			   (map
			    (lambda (gi)
			      (apply gi x))
			    g)))))))
	(else
	 (let ((a (procedure-arity-range g)))
	   (cond ((pair:eq? a *at-least-zero*)
		  (lambda x
		    (f (apply g x))))
		 ((pair:eq? a *exactly-zero*)
		  (lambda ()
		    (f (g))))
		 ((pair:eq? a *at-least-one*)
		  (lambda (x . y)
		    (f (apply g x y))))
		 ((pair:eq? a *exactly-one*)
		  (lambda (x)
		    (f (g x))))
		 ((pair:eq? a *at-least-two*)
		  (lambda (x y . z)
		    (f (apply g x y z))))
		 ((pair:eq? a *exactly-two*)
		  (lambda (x y)
		    (f (g x y))))
		 ((pair:eq? a *at-least-three*)
		  (lambda (u x y . z)
		    (f (apply g u x y z))))
		 ((pair:eq? a *exactly-three*)
		  (lambda (x y z)
		    (f (g x y z))))
		 ((pair:eq? a *one-or-two*)
		  (opt*-lambda (x (y scmutils:default-object))
		    (if (default-object? y)
			(f (g x))
			(f (g x y)))))
		 (else
		  (lambda x
		    (f (apply g x)))))))))

(define (any? . args) #t)
(define (none? . args) #f)

(define constant (lambda (x) (lambda (. y) x)))

(define (joint-arity a1 a2)
  (let ((a1 (normalize-arity a1))
	(a2 (normalize-arity a2)))
    (if (and a1 a2)
	(let ((amin (max (car a1) (car a2)))
	      (amax
	       (let ((a1max (cdr a1)) (a2max (cdr a2)))
		 (if a1max
		     (if a2max
			 (min a1max a2max)
			 a1max)
		     a2max))))
	  (if (and amax (fix:< amax amin))
	      #f
	      (cons amin amax)))
	#f)))

(define (a-reduce f l)
  (define (loop l)
     (if (null? (cdr l))
         (car l)
         (loop (cons (f (car l) (cadr l)) (cddr l)))))
  (if (null? l)
      (error "Reduce no elements")
      (loop l)))

(define (filter pred l)
  (let lp ((l l))
    (cond ((null? l) '())
          ((pred (car l)) (cons (car l) (lp (cdr l))))
          (else (lp (cdr l))))))

(define (make-map f)		; very neat, e.g. ((make-map -) '(3 2) '(1 1)) = '(2 1)
  (lambda x (apply map (cons f x))))

(define bracket (lambda (. fl) (lambda (. x)
  (map (lambda (f) (apply f x))
       fl))))

(define apply-to-all (lambda (f) (lambda (x)
  (map f x))))

(define nary-combine (lambda (fnary) (lambda (. fs) (lambda (. xs)
  (apply fnary
	 (map (lambda (f) (apply f xs))
	      fs))))))

(define binary-combine (lambda (fbin) (lambda (f1 f2) (lambda (. xs)
  (fbin (apply f1 xs) (apply f2 xs))))))

(define unary-combine (lambda (funary) (lambda (f) (lambda (. xs)
  (funary (apply f xs))))))

(define-optionals* (iterated f n (id scmutils:default-object))
  (if (fix:< n 0)
      (error "I don't know how to invert -- ITERATED" f n)
      (let ((ident (if (default-object? id) identity id)))
	(if (fix:= n 0)
	    ident
	    (let lp ((n n))
	      (if (fix:= n 1)
		  f
		  (compose-2 f (lp (fix:- n 1)))))))))


;;; Generalization of fixed point stuff

(define (iterate-until-stable f done? x0)
  (let lp ((x x0))
    (let ((nx (f x)))
      (if (done? nx x)
	  nx
	  (lp nx)))))


;;; given a function f of a variable number of arguments, return a new 
;;; function that accepts a single vector argument and calls f with the 
;;; vector elements as arguments

(define (make-function-of-vector f)
  (lambda (v)
    (apply f (vector->list v))))

;;; given a function of a single vector argument, return a new function 
;;; that takes multiple arguments, being the vector elements

(define (make-function-of-arguments f)
  (lambda args
    (f (list->vector args))))


  
                                                          
                  
         
                              
                                                      
                              
                                                              

                                  
                                               
  

(define (alphaless? x y)
  (cond ((symbol? x)
	 (cond ((symbol? y) (symbol<? x y))
	       ((string? y) (string<? (symbol->string x) y))
	       (else
		(error "ALPHALESS?: Wrong type argument" y))))
	((string? x)
	 (cond ((string? y) (string<? x y))
	       ((symbol? y) (string<? x (symbol->string y)))
	       (else
		(error "ALPHALESS?: Wrong type argument" y))))
	(else
	 (error "ALPHALESS?: Wrong type argument" x))))

(define (concatenate-names-maker concat-string)
  (define (cn strings)
    (cond ((null? strings) "")
	  ((null? (cdr strings)) (car strings))
	  (else
	   (a-reduce (lambda (n1 n2)
		       (string-append n1 concat-string n2))
		     strings))))
  (define (concatenate-names . names)
    (cond ((null? names) the-null-symbol)
	  ((null? (cdr names)) (car names))
	  (else
	   (string->symbol
	    (cn (map symbol->string
		     (filter (lambda (x)
			       (not (eq? x the-null-symbol)))
			     names)))))))
  concatenate-names)


(define the-null-symbol (string->symbol ""))

(define concatenate-names (concatenate-names-maker "."))
;; [scmutils-lispkit] MIT Scheme provides `symbol` as a symbol-composition
;; helper that concatenates mixed name parts without separators.
(define (symbol-part->string part)
  (cond ((eq? part the-null-symbol) "")
	((symbol? part) (symbol->string part))
	((string? part) part)
	((char? part) (string part))
	((number? part) (number->string part))
	(else
	 (call-with-output-string
	  (lambda (port)
	    (display part port))))))

(define (symbol . parts)
  (cond ((null? parts) the-null-symbol)
	((null? (cdr parts))
	 (let ((part (car parts)))
	   (if (symbol? part)
	       part
	       (string->symbol (symbol-part->string part)))))
	(else
	 (string->symbol
	  (apply string-append
		 (map symbol-part->string
		      (filter (lambda (x)
				(not (eq? x the-null-symbol)))
			      parts)))))))

;;; Special property of MIT/GNU Scheme

(define *birkholz* 
  (environment-bound? system-global-environment 'set-fluid!))

(define-optionals* (print-depth (newval scmutils:default-object))
  (if (default-object? newval) (set! newval #f))
  (if (or (not newval)
	  (and (integer? newval)
	       (positive? newval)))
      (if *birkholz*
	  (set-fluid! *unparser-list-depth-limit* newval)
	  (set! *unparser-list-depth-limit* newval))
      (error "PRINT-DEPTH: Wrong type argument" newval)))

(define-optionals* (print-breadth (newval scmutils:default-object))
  (if (default-object? newval) (set! newval #f))
  (if (or (not newval)
	  (and (integer? newval)
	       (positive? newval)))
      (if *birkholz*
	  (set-fluid! *unparser-list-breadth-limit* newval)
	  (set! *unparser-list-breadth-limit* newval))
      (error "PRINT-BREADTH: Wrong type argument" newval)))


;;;for printing things out

(define (wallp-pp p? . objs)
  (if p? (for-each pp objs)))

(define (pp-it x)
  (pp x)
  x)

(define (watch-it wallp message)
  (lambda (e)
    (if wallp
	(begin (newline)
	       (display message)
	       (pp e)))
    e))

(define-optionals* (cpp x (port scmutils:default-object))
  (let ((port
	 (if (default-object? port)
	     (current-output-port)
	     port)))
    (display "#|\n" port)
    (pp x port true)			; as code 
    (display "|#\n" port)))

;;; Programs may leave notes here

(define *taking-notes* #t)
(define *showing-notes* #f)

(define *notes* '())

(define (note-that! note)
  (and note                             ;fail if note is #f
       (begin
         (if *showing-notes*
             (display-note note))
         (if *taking-notes*
             (begin 
               (set! *notes* (lset-adjoin equal? *notes* note))
               'noted)
             'ignored))))

(define (clear-notes!)
  (set! *last-notes* *notes*)
  (set! *notes* '()))

(define (display-note note)
  (display "#| ")
  (newline)
  (pp note)
  (display "|#")
  (newline))

(define *last-notes* #f)
(define *last-notes-shown* #f)

(define (show-notes)
  (set! *last-notes-shown* *last-notes*)
  (newline)
  (display "#| ")
  (for-each (lambda (note)
              (newline)
              (pp note)
              (let ((sig (eq-get note 'rules)))
                (if sig (pp sig))))
            *last-notes*)
  (display "|#"))
