                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

(define (simple:equal? x y)
  (or (eq? x y)
      (cond ((pair? x)
             (and (pair? y)
                  (simple:equal? (car x) (car y))
                  (simple:equal? (cdr x) (cdr y))))
            ((vector? x)
             (and (vector? y)
                  (vector:equal? x y)))
            ((number? x)
             (and (number? y)
                  (eqv? x y)))
            ((string? x)
             (and (string? y)
                  (string=? x y)))
            (else #f))))

(define (vector:equal? x y)
  (let ((size (vector-length x)))
    (and (fix:= size (vector-length y))
	 (let loop ((index 0))
	   (or (fix:= index size)
	       (and (simple:equal? (vector-ref x index)
				   (vector-ref y index))
		    (loop (fix:+ index 1))))))))

(define (pair:eq? x y)
  (and (pair? x)
       (pair? y)
       (simple:equal? (car x) (car y))
       (simple:equal? (cdr x) (cdr y))))
  

;;; Problem in simplify/simplify.scm there is a hash
;;; table that I don't know how to handle.
