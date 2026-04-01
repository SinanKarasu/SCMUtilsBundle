                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; f(W1, ..., Wn) = 0
;;; W1, ..., Wn are symbolic quantities with-units

(define (->dimensionless . Ws)
  (assert (> (length Ws) 1))
  (assert (for-all? Ws with-units?))
  (let* ((a (unit-exponents (u:units (car Ws))))
	 (m (vector-length a))		; fundamental dimensions
	 (n (length Ws))		; input quantities
	 (b (map (lambda (W)
		   (let ((uw (u:units W)))
		     (if (eq? uw &unitless)
			 (make-vector m 0)
			 (unit-exponents uw))))
		 Ws))
	 (xs	     ; exponents of Ws to make dimensionless quantities
	  (map (lambda (i) (symbol 'x i))
	       (iota n)))
	 (homogeneous-equations
          (flush-tautologies
           (map (lambda (j)            ;for each fundamental dimension
		  (make-equation
		   (symb:add:n
		    (map (lambda (x w)
			   (symb:mul x (ref w j)))
			 xs
			 b))
		   (list j)))
	        (iota m))))
	 (homogeneous-solutions
	  (solve-incremental homogeneous-equations (reverse xs)))
	 (k (length (residual-variables homogeneous-solutions))) ;n-rank(B)
	 (xvals
	  (let ((s (substitutions homogeneous-solutions)))
	    (map (lambda (x)
		   (or (find (lambda (substitution)
			       (eq? x (substitution-variable substitution)))
			     s)
		       x))
		 xs))))
    (display "\#|\n")
    (pp homogeneous-solutions)
    (pp `(There are ,k PIs))
    (display "|\#\n")

    (lambda assign
      (assert (= (length assign) k))
      (let* ((dict (pair-up (list-head xvals k) assign '()))
	     (exponents
	      (map (lambda (xval)
		     (let* ((expr
			     (if (symbol? xval)
				 xval
				 (substitution-expression xval)))
			    (e
			     (simplify
			      (substitute-multiple expr dict))))
		       (assert (number? e))
		       e))
		   xvals)))
	(apply g:* (map g:expt Ws exponents))))))

  
                     
                                                                            
  
                                                              
                 
  
                   


                 
  
             
  
  

  
                        
                                  
                      
                   
                                          
  
        
                               
                              
                    
       
                 
  
                      

                    
  
                      
  
  

  
                                                           

                 
                                
                   
                                           
                                           
  
   
     
                            
                           
                             
    
                 
  
               

              
  
                                                             
  
  

  
                                                              
                                                    

                  
                                
                  
                   
                                           
                                           
  
   
        
                                          
                                            
                                               
    
                 
  
                

                
  
                                                                    
  

                
  
                                                   
  

                                       

                 
  
                                         
  
  

  
                    
                                                       
                                                            
                                                               
                                          
                   
                  
                     
  
   
           
                                          
                                               
                        
                                       
    
                 
  
                  

                    
  
                                       
  

                    
  
                                 
  

                    
  
                     
  

                     
  
                                
  

                    
  
                                       
  
                                                
  

  
           
                                
                              
                                         
                                                           
                                              
                   
                                      
       
  
   
           
                                                 
                                 
                                  
    
                 
  
         

           
  
       
  

           
  
                          
  

           
  
                                          
  
  
