                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Scheme algebraic expression compiler to C syntax--Wisdom 2016

;;; all lets are interpreted incorrectly as let*
;;; c does not support parallel assignment.

(define (let? sexp)
  (and (pair? sexp)			;Possible worry! let*\=let
       (or (eq? (car sexp) 'let)
	   (eq? (car sexp) 'let*))))

(define (let-bindings sexp)
  (cadr sexp))

(define (let-body sexp)
  (caddr sexp))

(define (expt? sexp)
  (and (pair? sexp)
       (eq? (car sexp) 'expt)))

(define (expt-base sexp)
  (cadr sexp))

(define (expt-power sexp)
  (caddr sexp))

(define (struct-expr? sexp)
  (and (pair? sexp)
       (or (eq? (car sexp) 'up)
	   (eq? (car sexp) 'down))))

;;; To walk a structure returning an alist of index and terminal element

(define (walk-struct struct-expr)
  (let ((ans '()) (count 0))
    (define (walk struct-expr)
      (if (not (struct-expr? struct-expr))
	  (begin (set! ans (cons (cons count struct-expr) ans))
		 (set! count (+ count 1)))
	  (for-each (lambda (rand)
		      (walk rand))
		    (operands struct-expr))))
    (walk struct-expr)
    (reverse ans)))

(define-optionals* (prefix->infix sexp vars language (target scmutils:default-object))
  (if (default-object? target) (set! target 'target))
  (let lp ((sexp (cify-scheme-identifiers sexp)))
    (cond ((number? sexp)
	   (number->string (exact->inexact sexp)))
	  ((symbol? sexp)
	   (symbol->string sexp))
	  ((let? sexp)
	   (apply string-append
		  (list "{"
			(apply string-append
			       (append (map (lambda (bind)
					      (string-append "{"
							     (if (eq? language 'js) "var " "")
							     (symbol->string (car bind))
							     "="
							     (lp (cadr bind))
							     ";}\n "))
					    (let-bindings sexp))
				       (list (lp (let-body sexp)))))
			"}\n")))
	  ((sum? sexp)
	   (let ((ops (map lp (operands sexp))))
	     (string-append "("
			    (interpolate "+" ops)
			    ")")))
	  ((product? sexp)
	   (let ((ops (map lp (operands sexp))))
	     (string-append "("
			    (interpolate "*" ops)
			    ")")))
	  ;; fix for multiarry and unary operators.
	  ((quotient? sexp)
	   (let ((ops (map lp (operands sexp))))
	     (if (not (= (length ops) 2)) (error "quotient: wrong number of arguments"))
	     (string-append "("
			    (interpolate "/" ops)
			    ")")))
	  ((difference? sexp)
	   (let ((ops (map lp (operands sexp))))
	     (if (not (= (length ops) 2)) (error "difference: wrong number of arguments"))
	     (string-append "("
			    (interpolate "-" ops)
			    ")")))
	  ((expt? sexp)
	   (string-append "(pow(" 
			  (lp (expt-base sexp))
			  ","
			  (lp (expt-power sexp))
			  "))"))
	  ((square? sexp)
	   (string-append "(square(" 
			  (lp (cadr sexp))
			  "))"))
	  ((sqrt? sexp)
	   (string-append "(sqrt(" 
			  (lp (cadr sexp))
			  "))"))
	  ((struct-expr? sexp)
	   (string-append "{"
			  (apply string-append
				 (map (lambda (ass)
					(cond ((eq? language 'c)
					       (string-append (symbol->string target)
							      "[" (number->string (car ass)) "]"
							      "=" (lp (cdr ass)) ";\n"))
					      ((eq? language 'js)
					       (string-append "{var "
							      (symbol->string target)
							      "."
							      (symbol->string
							       (ref vars (car ass)))
							      "="  (lp (cdr ass)) ";}\n"))
					      (else (error "language?" language))))
				      (walk-struct sexp)))
			  "}"))
	  ((and (pair? sexp) (symbol? (car sexp))) ;(f . args)=> f(args)
	   (string-append "("
			  (symbol->string (car sexp))
			  "("
			  (interpolate ", " (map lp (operands sexp)))
			  "))"))
	  (else (error "unknown operation"))
	  )))

(define (cify-scheme-identifiers expr)
  (if (pair? expr)
      (cons (cify-scheme-identifiers (car expr))
	    (cify-scheme-identifiers (cdr expr)))
      (cify-atomic expr)))

(define (cify-atomic atom)
  (if (symbol? atom)
      (let ((name (symbol->string atom)))
	(if (fix:= (string-length name) 1)
	    atom
	    (begin 
	      (for-each (lambda (replacement)
			  (string-replace! name (car replacement) (cdr replacement)))
			scheme-c-replacements)
	      (string->symbol name))))
      atom))

;;; This is a bad idea.  Conflates variables.
(define scheme-c-replacements
  '( (#\- . #\_) (#\+ . #\_) (#\* . #\_) (#\/ . #\_) (#\: . #\_) ))

(define (prefix->variables sexp)
  (cond ((let? sexp)
	 (apply string-append
		(map (lambda (bind)
		       (string-append (symbol->string (car bind))
				      ","
				      ))
		     (let-bindings sexp))))
	(else sexp)))


(define (interpolate thing strings)
  (cond ((null? strings)
         '())
        ((null? (cdr strings))
         (car strings))
        (else
         (string-append (car strings)
                        thing
                        (interpolate thing (cdr strings))))))

  
                                          
                      
              
             
        
               
               
       
  

  
                                          
                      
               
             
        
               
               
                   
                     
  

  
                                          
                      
               
             
       
           
           
              
                
  

(define (jsify-system-derivative params dynamic-vars expression)
  (string-append "function eom(state){\n"
		 (apply string-append
			(map (lambda (var)
			       (string-append
				"{var "
				(symbol->string var)
				" = state."
				(symbol->string var)
				";}\n"))				
			     dynamic-vars))
		 (prefix->infix expression dynamic-vars 'js)
		 "var stated = {"
		 (interpolate ", "
			      (map (lambda (var)
				     (string-append (symbol->string var)
						    ":"
						    "target."
						    (symbol->string var)))
				   dynamic-vars))
		 "};\n"
		 "return(stated);}"))

  
                                     
                
                        
                  
                    
                    
                  
                  
                  
                  
               
               
                   
                     
                                                              
                


                              

                                        
            
                        
                  
                    
                    
                  
                  
               
               
                   
                     
                                      
                
  
