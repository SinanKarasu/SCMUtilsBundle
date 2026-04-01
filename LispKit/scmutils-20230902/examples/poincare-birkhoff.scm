                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Poincare-Birkhoff construction of fixed points

;;; use driven pendulum as system

(define (explore-dp-aa win ml^2 mlg mlAw^2 omega Imax)
  (plot-line win -pi/2 (pendulum-separatrix-action ml^2 mlg) -pi/2 Imax)
  (plot-line win pi/2 (pendulum-separatrix-action ml^2 mlg)  pi/2 Imax)
  (explore-map win
	       (dp-aa-map ml^2 mlg mlAw^2 omega)
	       100))

  
               
                                    
                    
                    
                          
                        
               
                         
                 
                         
                                 
                                 
                        
                     
                                  
         

                                               
                                  
                    
                    
                          
                        
               
                         
                 
                         
                                 
                                 
                        
                                                   

                                               
                                  
                    
                    
                          
                        
              
                         
                 
                         
                                 
                                 
                        
                                                   

                
                                  
                    
                    
                          
                        
               
                         
                 
                         
                                 
                                 
                        
                                                   
  

;;;----------------------------------------------------------------
;;; define the six-fold iterated map
  
                                                   
                                                            
                               
                    
               
         
                     
                                 
                                                    
  

  
                  

                      
               
                  
                
                      
               
                                       
                       
                                           
        

                                                               
                        
                 
                             
                                                  
  

;;;----------------------------------------------------------------

(define (radially-mapping-points map pv Jmin Jmax phi eps)
  (bisect (lambda (J)
	    (pv
	     (- phi
		(map phi J (lambda (phip Jp) phip) list))))
	  Jmin Jmax eps))

  
                         
                                                   
                     
                
                        

                                    
                     
                     
                        

           
                          
                        
               
                         
                 
                         
                                 
                                 
                                                                   
                     
            
                    
                                     
         
                          
                        
                                                    
                              
           
                     

                                  
                    
                    
                          
                        
               
                         
                 
                         
                                 
                                 
                                                          

                                                               
                   
        
                                     
                
                      
               
                  
               
                                                               
                   
        
                                       
                
                      
               
                    
               


                                                               
                 
        
                
                                        
      
                        
                     
                                                       
                          
       
                   

                                                               
                 
        
                
                                        
      
                        
                    
                                                       
                          
       
                   

  


  
                     

                              
                                    
                    
                    
                        
              
      
         
                           
         
                          
                  
                                  
                       
                                    
            

                                   
              
      
         
                           
        
            
          
                          
                  
                                  
                                               
                              
                                   
        
                        
                              
                                                                                
                                      
           
                           
                                 
                                                     
                                            
                              
                                                                            

                           
                                    
                    
                    
                     
                       
                

                                         
                                 
                      
                 
                     
                     

                             
                                                          
                                           
                                    
                  
                 

            
           
              
                                
              
                        
                
                                
                     
                                  
       

  

  
                                                                   
                                           

                  
                                
                      
                                       
                                 

                  
              
                                    
 
         

                  
       
                                    
                       
         

                                  
                    
                                         

                                   
               
            
          
                               
                            
                                 
      
                      
                           
                                                                                   
                                    
         
                         
                               
                                                   
                                          
                            
                                                                          


                                                                      
 
 
   
   
   
   
    
     
     
     
           

                                        
                    
                   
                   
                     

                      
  
;;; a curious idea: for each theta find the radially mapping point 
;;; for T^q where q is the denominator of the continued fraction convergent
;;; doesn't this have to approach the invariant curve? 
;;; the assumption is that the image of the radial point is closer and closer.
;;; this can be verified.

;;; assume golden winding for now
(define radial-mapping-sequence (lambda (K Jmin Jmax) (lambda (theta)
  (let loop ((fib1 2) (fib2 3) (Jmin Jmin) (Jmax Jmax))
    (let ((q1 (+ fib1 fib2)))
      (let ((J1 (find-it K theta Jmin Jmax q1 1.e-14)))
	(write-line (list q1 J1))
	(let ((q2 (+ fib2 q1)))
	  (let ((J2 (find-it K theta J1 Jmax q2 1.e-14)))
	    (write-line (list q2 J2))
	    (loop q1 q2 J1 J2)))))))))

  
                                        

                      
                      
                       
                       
                      
                      
                      
                        
                        
                        
                        
  

(define (find-it K phi Jmin Jmax q eps)
  (let ((pmap (iterated-map (standard-map K) q)))
    (find-a-root
     (lambda (J)
       ((principal-value pi)
	(- phi (pmap phi J (lambda (phip Jp) phip) list))))
     Jmin 
     Jmax
     .01
     eps
     (lambda (x) x)
     'fail)))
  
                              
                               
                             
                              
                               
                              
                                
                               
                                
                              
                                
                          
                                
                          
                                
                          
                                  
                          
                                   
                          
  

;;; assume golden winding for now
(define radial-mapping-sequence (lambda (K Jmin Jmax) (lambda (theta)
  (let loop ((fib1 2) (fib2 3) (Jmin Jmin) (Jmax Jmax))
    (let ((q1 (+ fib1 fib2)))
      (let ((J1 (find-it K theta Jmin Jmax q1 1.e-10)))
	(write-line (list q1 J1))
	(let ((q2 (+ fib2 q1)))
	  (let ((J2 (find-it K theta J1 Jmax q2 1.e-10)))
	    (write-line (list q2 J2))
	    (loop q1 q2 J1 J2)))))))))

  
                                          
  