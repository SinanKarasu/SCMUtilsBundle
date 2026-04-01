                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;           Discrete Linear Kalman Filter
;;;   by Thanos Siapas, edited by Gerald Jay Sussman


;;; Load this into scmutils-base-environment.

  
                                                           
                            
                                   
                                         
  

;;; KALMAN-FILTER makes a Kalman filter for a dynamical system
;;;  characterized by the following functions of the state.

;;; (df x)    : transition matrix 
;;; (f x)     : evolution function (transition + forcing)
;;; (M x)     : measurement matrix
;;; (Q x)     : system noise covariance matrix


;;; The resulting Kalman filter takes an initial estimate ellipsoid and 
;;;  a data stream consisting of ellipsoids for the measurement data

;;; data      : measurement data stream
;;; estimates : estimates stream

;;; Currently parameterized at time i.  FIX

(define (kalman-filter f df M Q)
  (define (next-estimate estimate-ellipsoid data)
    (cons-stream estimate-ellipsoid
		 (next-estimate
		  (let ((measurement-ellipsoid (head data)))
		    (let ((x (ellipsoid:center-point estimate-ellipsoid))
			  (Px (ellipsoid:covariance-matrix estimate-ellipsoid))
			  (y (ellipsoid:center-point measurement-ellipsoid))
			  (Py (ellipsoid:covariance-matrix measurement-ellipsoid)))
		      (kalman-filter-iteration x
					       Px 
					       (f x)
					       (df x)
					       (M x)
					       (Q x)
					       y
					       Py)))
		  (tail data))))
  next-estimate)
  
;;;
;;; Discrete Linear Kalman Filter Iteration
;;;

;;; Inputs:

;;; xk      : state estimate at time t_k, given y_1,..., y_k
;;; Pk      : covariance matrix for the error in x_k
;;; Phi     : system transition matrix from time t_k to time t_(k+1)
;;; xk+1-   : state estimate at time t(k+1) given y_1,...,y_k
;;; M       : measurement matrix at time t_k
;;; Qk      : system noise covariance matrix at time t_k
;;; yk+1    : measurement at time t_(k+1)
;;; Rk+1    : measurement noise covariance matrix at time t_(k+1)


;;; Intermediate quantities:

;;; Pk+1-   : covariance matrix of error in xk+1-
;;; r       : predicted residual at time t_(k+1)
;;; Y       : predicted residual covariance matrix at time t_(k+1)
;;; K       : Kalman gain

;;; Outputs:

;;; xk+1    : state estimate at time t_(k+1) given y_1,....,y_(k+1)
;;; Pk+1    : covariance matrix for the error in x_(k+1)
	      
(define (kalman-filter-iteration xk Pk xk+1- Phi M Qk yk+1 Rk+1)
  (let* ((Pk+1-
          (matrix+matrix (matrix*matrix Phi
                                        (matrix*matrix Pk
                                                       (m:transpose Phi)))
                         Qk))
         (e (vector-vector yk+1 (matrix*vector M xk+1-))) ;measured-predicted
         (B (matrix*matrix Pk+1- (m:transpose M)))
         (Y (matrix+matrix (matrix*matrix M B) Rk+1))
         (K (matrix*matrix B (m:invert Y)))
         (xk+1 (vector+vector xk+1- (matrix*vector K e)))
         (A (matrix-matrix (m:make-identity (v:dimension xk))
                           (matrix*matrix K M)))
         (Pk+1 (matrix+matrix (matrix*matrix A
					     (matrix*matrix Pk+1-
							    (m:transpose A)))
                              (matrix*matrix K
					     (matrix*matrix Rk+1
							    (m:transpose K))))))
    (make-ellipsoid xk+1 Pk+1)))

  
                

                                                              
                        

                                      

                                        

            

             
                             
                         
                           
                               
        


                                                     

              
                             
                         
                  
                               
                                   


                                                        

             
                             
                         
                                       

                                                  
                                  

             
                             
                         
                  
                         
                             

                        
                                       
                  
                                               
                                                   

                  
                            
                                                  
                    
                                             

                  
                            
                                                   
                    
                                             


                            
                                      
                                           
                                        
                                     
                                 

                   
                            
                    
                       
       
                                                     
                        
                                              
                                         
                                               
                                         
                                                             
                                        
                                                                           
                                       
                                                                            
                                                             
                                         
                                                                             
                                        
                                                                            
                                        
                                                                           
                                         
                                                                          
           
  

  
                

                                                                   
                        

                                         

                                        

             
                             
                        
                      
                           
                               
         


                                                     

              
                             
                        
                      
                  
                                     
                                     
                                         


                                                              

             
                             
                        
                      
                  
                           
                               

                                                  
                                  

             
                             
                        
                      
                  
                           
                           
                               

                                                       
                                   
  

  
                        
                                         
                  
                                         
                                         
                                             

          
                              
                  
                                       
                                           

          
                               
                                
                                       
                                           


                    
                                 
                                      
                                   
                                
                             

                   
                                                           
      

                                                            
                                                               
                                                                  
                                                                   
                                                                  
                                                                 
                                                                  
                                                                   
                                                                  
                                                                  
                                                                   
                                                                    
                                                                   
                                                                  
                                                                   
                                                                    
                                                                   
                                                                   
                                                                     
                                                                      
           
  

                                

                        
                                         
                  
                                                 
                                                 
                                                         

                  
                            
                                                    
                    
                                          
                                                

                  
                            
                                                     
                    
                                          
                                                


                            
                                      
                                           
                                        
                                     
                                 

                   
                            
                    
                       
       
          
                                                              
                                         
                                                                
                                                          
                                                                                             
                                                          
                  
                                 
                                 
                                     
                                                                 
                                                         
                  
                                 
                                 
                                    
                                                          
                  
                                 
                                 
                                    
                                                           
                                                
                                 
                                     
           
  
