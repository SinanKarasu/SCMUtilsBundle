                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (Lagrangian-action L q t1 t2)
  (definite-integral (compose L (Gamma q))
                     t1 t2))

  
                                      
                             
                             

                     
                                 
                   
                     

                                                      
            

                                  
                                 

                                                            
                                       
                                             
                                     
                         
                            

                                            
                                                               
                                       
       
                          

         
                                            
                                                                
                                       
          
                                                     
  

;;; Equal-spaced times.

(define (make-path t0 q0 t1 q1 qs)
  (let ((n (length qs)))
    (let ((ts (linear-interpolants t0 t1 n)))
      (Lagrange-interpolation-function
       (append (list q0) qs (list q1))
       (append (list t0) ts (list t1))))))

(define parametric-path-action (lambda (Lagrangian t0 q0 t1 q1) (lambda (qs)
  (let ((path (make-path t0 q0 t1 q1 qs)))
    (Lagrangian-action Lagrangian path t0 t1)))))

(define (find-path Lagrangian t0 q0 t1 q1 n)
  (let ((initial-qs (linear-interpolants q0 q1 n)))
    (let ((minimizing-qs
	   (multidimensional-minimize
	    (parametric-path-action Lagrangian t0 q0 t1 q1)
	    initial-qs)))
      (make-path t0 q0 t1 q1 minimizing-qs))))

(define (linear-interpolants x0 x1 n)
  (let ((dx (- x1 x0)) (n+1 (fix:+ n 1)))
    (let lp ((i 1) (xs '()))
      (if (fix:> i n)
	  (reverse xs)
	  (lp (fix:+ i 1)
	      (cons (+ x0 (/ (* i dx) n+1)) xs))))))

  
                                                      
                                     

                                
                               
                             
                           
                              

         
                                                   


                                      

                 
            
                     
    
     
     

                  
                  

                                      

                                      

          
            
             
                                                        
                                                                      
                                                                     


                                      

                 
            
                      
    
     
     

                  
                  

                                      
  

  
                                    

                                                         
                         
                                                         
                     
                           
                                                       
                       
                                                 

                                                         
                         
                                                         
                     
                            
                                                       
                       
                                                 

                                              

                     
                     
  

  
                                     
                              
                                
                       
                         
                             
                                
                 
                           
                                      
                           


                                         

                                                         
                         
                                                         
                     
                           
                                
                  
                             
                              
                              
                              
                                 
          
          
                          
                       
                                                 

                     

                                               

                                         

         
                                                                
  