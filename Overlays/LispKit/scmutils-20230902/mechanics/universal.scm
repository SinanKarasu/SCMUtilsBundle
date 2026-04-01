                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define D     derivative)

(define I     g:identity)


(define D-as-matrix (lambda (F) (lambda (s)
  (s->m (compatible-shape (F s))
	((D F) s)
	s))))
  
                                                    
                                     
  
               
                                                       
                                                         
                                                         
                                                         
                                                           
  
  

;;; This does not produce a function.  It is a 
;;; symbolic manipulation.

  
                      

                                        
                                                
                                 
             
                   
                            
               
                           


                                

                                        
                                   
                         
              
               
                     
                   
                                   
                           
                             
                       
                  
            
             
                                           
                              
               
                                
          
                                       
         
                 
                           
  

;;; With many structured arguments

(define (Taylor-series-coefficients f . args)
  (assert (not (null? args)))
  (letrec ((output
	    (lambda (result x dummy)
	      ((series:elementwise 
		(compose
		 simplify
		 (lambda (term)
		   (let ((ans term))
		     (let walk ((x x) (dummy dummy))
		       (cond ((structure? x)
			      (let ((n (s:length x)))
				(let lp ((i 0))
				  (if (fix:= i n)
				      'done
				      (begin
					(walk (s:ref x i) (s:ref dummy i))
					(lp (fix:+ i 1)))))))
			     ((pair? x)
			      (for-each walk x dummy))		    
			     (else
			      (set! ans (subst x dummy ans)))))
		     ans))
		 simplify))
	       result))))
    (if (null? (cdr args))
	(let* ((x (car args))
	       (dummy (typical-object x)))
	  (output (((exp D) f) dummy) x dummy))
	(let* ((x args)
	       (dummies (map typical-object x)))
	  (output (apply ((exp D) f) dummies) x dummies)))))





  
            


                                          
       

                                          
       

                                          
         

                                          
         



             
                          
                            


                                                 
  
                               
  

                                                 
  
                                                                           
  

                                                 
  
                                                                                    
                                                                                   
  


    
                                                                           
                   
   
  
            
  

    
                                                                           
                   
   
  
                                                            
  

    
                                                                           
                   
   
  
     
                                                       
                                                        
                                                       
                                                         
  




    
                                                                          
              
   
  
       
  

    
                                                                          
              
   
  
     
      
                                                                 
                                                                  
                                                                 
                                                                   
      
                                                                 
                                                                  
                                                                 
                                                                    
  
  

;;;; Bug!
;;; This does not produce a function.  It is a 
;;; symbolic manipulation.

  
                                        
                                                
                                 
             
                   
                            
               
                           


                
                                                                   
    
                

                                 

                                        
                                                
                                       
                             
                           
                                

                
                                                                   
    
                
  
