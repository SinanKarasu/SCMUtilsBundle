                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (symplectic-two-form zeta1 zeta2)
  (- (* (momenta zeta2) (coordinates zeta1))
     (* (momenta zeta1) (coordinates zeta2))))


;;; Without matrices

(define canonical-transform? (lambda (C) (lambda (s)
  (let ((J ((D J-func) (compatible-shape s)))
        (DCs ((D C) s)))
    (let ((DCsT (transpose DCs s)))
      (- J (* DCs J DCsT)))))))

  
                 
                                     
        
                  
                           
                              
                                                              
                                                                 


                 
                                                 
                 
                                     


                              

                                          
                         
                                   
                       
                               
                           
                     

                 
                                                  
                     
                                                         
  

  
                      
                          
                         
                        
         
                             
                              

               
                                      

                 
                                       
                              
                                                              
                                                                 


                       
                          
                         
                        
         
                     
                            

                 
                              
           
                              
                                                              
                                                                 
  

  
                         
                              
                      
                        
                 
                 
                  
                      
                                            
                 
                  
                            
                    

               
        
                        
                  
                                
                            

                 
                                              
   
                                                           
    
                                                                
                                                                 
                                                                
                                                                  
      
                                                                  
                                                                   
                                                                  
                                                                     
  

(define (J-matrix n)                    ;degrees of freedom
  (let ((|2n+1| (fix:+ (fix:* 2 n) 1)))
    (m:generate |2n+1| |2n+1|
       (lambda (a b) 
	 (cond ((fix:= a 0) 0)
               ((fix:= b 0) 0)
               ((fix:= (fix:+ a n) b) 1)
	       ((fix:= (fix:+ b n) a) -1)
	       (else 0))))))


;;; Symplectic test in terms of matrices

(define symplectic? (lambda (C) (lambda (s)
  (let ((J (J-matrix (degrees-of-freedom s)))
        (DC ((D-as-matrix C) s)))
    (- J (* DC J (transpose DC)))))))

  
                 
                            
        
                  
                           
                                
                                
                                
                                
                                 


                              

                                          
                         
                                   
                       
                               
                           
                     

                 
                                         
                     
                            
                           
                      

                 
                                        
                 
                            
              
               

                      
                          
                         
                        
         
                             
                                

               
                                      

                                               
                                
                                
                                
                                
                                 
  

  
                       
                          
                         
                        
         
                     
                            

                 
                              
           
                                
                                
                                
                                
                                 


                         
                              
                      
                        
                 
                 
                  
                      
                                            
                 
                  
                            
                    

               
        
                        
                  
                                
                            

                 
                                              
                                        
                                        
                                        
                                        
                                        
                                        
                                        
                                        
                                         
  

;;; qp version below.

(define symplectic-transform? (lambda (C) (lambda (s)
  (symplectic-matrix? (qp-submatrix ((D-as-matrix C) s))))))

(define (qp-submatrix m)
  (m:submatrix m 1 (m:num-rows m) 1 (m:num-cols m)))


(define (symplectic-matrix? M)
  (let ((|2n| (m:dimension M)))
    (if (not (even? |2n|))
	(error "Wrong type -- SYMPLECTIC-MATRIX?" M))
    (let ((J (symplectic-unit (quotient |2n| 2))))
      (- J (* M J (transpose M))))))

(define (symplectic-unit n)
  (let ((|2n| (fix:* 2 n)))
    (m:generate |2n| |2n|
       (lambda (a b) 
	 (cond ((fix:= (fix:+ a n) b) 1)
	       ((fix:= (fix:+ b n) a) -1)
	       (else 0))))))

  
                                               

                 
                                      
        
                    
                             
                              
                
                
                 
  

  
                 
                                                   
                     
                                                          
  

  
                                                       
                                                       
                 

                                        
                         
                                   
                              
                                                      
                                              
                     

                                           
                    
                   
                  
                                       
                          
      
                                                       
                                 
                   



   
                                           
                             
                 
          

  

  
                            

                 
                                                  
                 
                                      
  
