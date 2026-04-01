                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Yun's algorithm for square-free decomposition 
;;;   of univariate polynomials

(define (square-free-factors pexp)
  (pcf:expression-> pexp
    (lambda (f vars)
      (assert (= (length vars) 1)
	      "SQUARE-FREE-FACTORS only for univariate polys"
	      pexp)
      (map (lambda (factor)
	     (pcf:->expression factor vars))
	   (pcf:square-free-factors f)))))

(define (pcf:square-free-factors f)
  (let ((fp (poly:derivative f)))

    (let ((a0 (poly:gcd f fp)))
      (let ((b1 (poly:quotient f a0))
	    (c1 (poly:quotient fp a0)))
	(let ((d1 (poly:- c1 (poly:derivative b1))))

	  (let lp ((a a0) (b b1) (c c1) (d d1) (as '()))
	    (if (poly:one? b)
		as
		(let ((a (poly:gcd b d)))
		  (let ((b (poly:quotient b a)))
		    (let ((c (poly:quotient d a))
			  (d (poly:- c (poly:derivative b))))

		      (lp a b c d
			  (if (poly:one? a)
			      as
			      (cons a as)))))))))))))
		      


  
                    
                  
                             
                                
    
  
                   
                 
         
  

  