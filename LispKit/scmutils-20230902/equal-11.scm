                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; From MIT/GNU Scheme 11.2

;; [scmutils-lispkit] stripped MIT declare form

(define (equal? x y)
  (or (eq? x y)
      (cond ((pair? x)
	     (and (pair? y)
		  (equal? (car x) (car y))
		  (equal? (cdr x) (cdr y))))
	    ((vector? x)
	     (and (vector? y)
		  (let ((size (vector-length x)))
		    (and (fix:= size (vector-length y))
			 (let loop ((index 0))
			   (or (fix:= index size)
			       (and (equal? (vector-ref x index)
					    (vector-ref y index))
				    (loop (fix:+ index 1)))))))))
	    ((number? x)
	     (and (number? y)
		  (eqv? x y)))
	    ((bytevector? x)
	     (and (bytevector? y)
		  (bytevector=? x y)))
	    ((string? x)
	     (and (string? y)
		  (string=? x y)))
	    ((weak-pair? x)
	     (and (weak-pair? y)
		  (equal? (weak-car x) (weak-car y))
		  (equal? (weak-cdr x) (weak-cdr y))))
	    ((cell? x)
	     (and (cell? y)
		  (equal? (cell-contents x)
			  (cell-contents y))))
	    ((bit-string? x)
	     (and (bit-string? y)
		  (bit-string=? x y)))
	    ((pathname? x)
	     (and (pathname? y)
		  (pathname=? x y)))
	    ((char-set? x)
	     (and (char-set? y)
		  (char-set= x y)))
	    (else #f))))
