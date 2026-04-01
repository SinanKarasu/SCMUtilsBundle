                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Opaque functions are needed in some algebraic computations.
;;;  They are algebraically atomic, even though we may have some nice way
;;;  of computing their values

;; [scmutils-lispkit] stripped MIT declare form

(define (make-opaque-definition name definition)
  (compile-and-run-numerical
   (definify name (flonumize definition))
   numerical-environment)
  (compile-and-run-sexp
   (definify (string->symbol (string-append "s:" (symbol->string name)))
     definition)
   generic-environment
   '())					;no usual integrations
  (compile-and-run-sexp
   (definify name
     `(let ((f (access ,name numerical-environment)))
	(lambda args
	  (if (and (for-all? args number?)
		   (there-exists? args inexact?))
	      (apply f args)	      
	      (cons ',name args)))))
   generic-environment)
  'installed)


(define (make-derivative-sequence name definitions)  
  (let lp ((n name) (defs definitions))
    (if (null? defs)
	name
	(let ((dname (string->symbol (string-append "d." (symbol->string n)))))
	  (make-opaque-definition n (car defs))
	  (augment-derivative-table! n (list dname))
	  (lp dname (cdr defs))))))

(define (make-symbolic-derivatives n name definition)
  (make-opaque-definition name definition)
  (if (= n 0)
      name
      (let lp ((index (length (cadr definition))) ;lambda list
	       (dlist '()))
	(if (positive? index)
	    (let ((dname (string->symbol
			  (string-append "d"
					 (number->string index)
					 "."
					 (symbol->string name))))
		  (ddef (s-p->l-a (length (cadr definition))
				  ((partial-derivative index)
				   (lambda->symbolic-procedure definition)))))
	      (make-symbolic-derivatives (- n 1) dname ddef)
	      (lp (- index 1) (cons dname dlist)))
	    (begin (augment-derivative-table! name dlist)
		   name)))))


(define (augment-derivative-table! name dlist)
  (let ((entry (assq name *derivative-table*)))
    (if entry
	(set-cdr! entry dlist)
	(set! *derivative-table*
	      (cons (cons name dlist)
		    *derivative-table*)))))
