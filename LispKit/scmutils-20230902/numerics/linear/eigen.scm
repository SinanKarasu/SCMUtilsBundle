                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Simple code to find eigenvalues and eigenvectors of small systems.


(define-optionals* (matrix->eigenvalues matrix (expand-multiplicities? scmutils:default-object))
  (if (default-object? expand-multiplicities?)
      (set! expand-multiplicities? #t))
  (let ((x (generate-uninterned-symbol 'x)))
    (let ((poly
	   (m:determinant
	    (g:- matrix (g:* x (m:make-identity (m:dimension matrix)))))))
      (pcf:expression-> (expression poly)
			(lambda (pcf syms)
			  (poly->roots pcf expand-multiplicities?))))))


(define-optionals* (real-matrix->eigenvalues-eigenvectors matrix (cutoff scmutils:default-object))
  (if (default-object? cutoff)
      (set! cutoff (* 1000 *machine-epsilon*)))
  (let ((eigenvalues (matrix->eigenvalues matrix #f)))
    (map (lambda (root)
	   (let ((m (car root))		; multiplicity
		 (x (cdr root)))
	     (svd (g:- matrix (g:* x (m:make-identity (m:dimension matrix))))
		  (lambda (U SIGMA V W)
		    (let ((n (vector-length W))
			  (minw
			   (* cutoff (apply max (map abs (vector->list W))))))
		      (cons x
			    (let lp ((i 0))
			      (cond ((fix:= i n) '())
				    ((< (abs (vector-ref W i)) cutoff)
				     (cons (m:nth-col V i)
					   (lp (fix:+ i 1))))
				    (else
				     (lp (fix:+ i 1)))))))))))
	 eigenvalues)))

(define (matrix->eigenvalues-eigenvectors matrix)
  (let ((eigenvalues (matrix->eigenvalues matrix #f)))
    (map (lambda (root)
	   (let ((m (car root))		; multiplicity
		 (x (cdr root)))
	     (cons x
		   (lu-null-space
		    (g:- matrix
			 (g:* x (m:make-identity (m:dimension matrix))))))))
	 eigenvalues)))

  
                                                           
                               

                                     
                              
                 
                   
                                                                            
                                                
                                                                               


                                                                  
                           

                                     
                             
               
                  
                                      

                                                           

                                     
                
                  
                
                          
                    
                                  
                        
               
                                                            
                                                             


                

                                     
                           
                
             

                                     
                               
                  
                    
                                               
                                               
                    
                                                              

                                     
                             
               
                  

    
                                                            
                     
                                                              
                    
                                                            


                                     
                               
                 
                 
                    
                                                   


                                     
                               
                 
                 
                    
                                    

  

  
        

         
                                 
                                 
                                      

                                         
                                                               

  
                                                             

                              
                                       
                                        
  


              
       
                                                 
                                                    

              
       
                                                                  
          


                                         
                                                                       

                                                                        
                                                                  
                                                                                    
                                                                                


           
                                                        
                                                                   


                

                                              

                                         
                    
                                                             
                                                                
                   
                                                              


                                                          


                                                     
                                                                      

               
                                                                          
   
         

               
                                                                          
                    
                               

        

                                      
                      
                                                                          
                   
        
                                

                       
                              
  