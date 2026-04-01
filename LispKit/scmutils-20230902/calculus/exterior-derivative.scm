                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Exterior derivative

  
                                                                    
                                                                      
                                                                  
              

                                                                             

                           
                                    
                                           
                                             
                                                               
                                                           


                                        

              
                                           
                                                 

                                                                     
                      

                                                                 
                                                          
                                                                    
                                              
                                           
  

;;; This definition is a generalization to k-forms, by recursion on
;;; the vector argument list.

;;; The test for k<n is best if the n is the dimension of the manifold
;;; under study.  However, if the manifold is embedded in a higher
;;; dimensional manifold n will be the dimension of the bigger
;;; manifold, making this test less effective (cutting off fewer
;;; branches). 

;;; Formula is from Spivak Vol. 1 p289.

(define (exterior-derivative-procedure kform)
  (let ((k (get-rank kform)))
    (if (fix:= k 0)
	(differential-of-function kform)
	(let ((the-k+1form
	       (lambda vectors	
		 (assert (fix:= (length vectors) (fix:+ k 1)))
		 (lambda (point)
		   (let ((n ((point->manifold point) 'dimension)))
		     ;;(s:dimension (manifold-point-representation point))
		     (if (fix:< k n)
			 (sigma
			  (lambda (i)
			    (let ((rest (delete-nth i vectors)))
			      (+ (* (if (even? i) +1 -1)
				    (((ref vectors i) (apply kform rest))
				     point))
				 (sigma
				  (lambda (j)
				    (* (if (even? (fix:+ i j)) +1 -1)
				       ((apply kform
					       (cons
						(commutator (ref vectors i)
							    (ref vectors j))
						;; j-1 because already deleted i.
						(delete-nth (fix:- j 1)
							    rest)))
					point)))
				  (fix:+ i 1) k))))
			  0 k)
			 0))))))
	  (procedure->nform-field the-k+1form
				  (fix:+ (get-rank kform) 1)
				  `(d ,(diffop-name kform)))))))

(define exterior-derivative
  (make-operator exterior-derivative-procedure
		 'd
		 'exterior-derivative))

(define d exterior-derivative)

;;; This is an excessively complicated program.  Another, more
;;; elementary program would, for a k-form, extract the cofficient
;;; functions relative to a literal basis, by applying it to the basis
;;; vectors, do the derivatives of the coefficients, to make one
;;; forms, and form the sum of the weges of the new 1-forms with the
;;; wedges of the corresponding dual basis elements.

  
                                           

                                                            

                                                 

                                                                 


                                           
                                           
                                           

                                            
                                            
                                            
                                            


                                               
                     
          
                                                          
                                                          
                                                           
  

                                                          
                    
          
 
  

                                    

                 
                                          

                                
                                       
          
                                
                                
                                   
                                   
                                   
                                
                                
                                   
                                   
                                
                                   
                                 
  

             
                                               
               
                                               
               
                                               
                 

                                      
                                       
          
                                        
                                        
                                        
                                           
                                           
                                           
                                           
                                           
                                           
                                        
                                        
                                        
                                        
                                        
                                        
                                           
                                           
                                            
  

                                             
          
 
  
  

  
                                                                      
                                                                    
                          

                                                                      
                                         
                                                           
                                              
                                           
                          
                                           


                                                                   
                             
                                                 
                                                   
                                                           
                        
                                         
                 
                                   
                      
                                           
              
                               
                            
          
                      
                                             
            
                               
        
                   
                    
                                     
                    
                 
  
