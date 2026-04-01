                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;  review aspects of SO3

;;; Euler-angles coordinate system is also defined in manifold.scm
(define Euler-angles
  (coordinate-system-at 'Euler 'Euler-patch SO3))
(define Euler-angles-chi (Euler-angles '->coords))
(define Euler-angles-chi-inverse (Euler-angles '->point))
(define-coordinates (up theta phi psi) Euler-angles)
(define Euler-angles-basis (coordinate-system->basis Euler-angles))

;;; for the moment define
;;; alternate-angles coordinate system is also defined in manifold.scm
(define alternate-angles
  (coordinate-system-at 'alternate 'alternate-patch SO3))
(define alternate-angles-chi (alternate-angles '->coords))
(define alternate-angles-chi-inverse (alternate-angles '->point))
(define-coordinates (up vartheta varphi varpsi) alternate-angles)
(define alternate-angles-basis (coordinate-system->basis alternate-angles))

(define time-line the-real-line)
(define time-chi (time-line '->coords))
(define time-chi-inverse (time-line '->point))
(define-coordinates t time-line)


  
                                                                   
                                                                 
                                         

                     
                         
                                  
                    
                
                
                  

                     
                         
                                  
                    
                 
                
                 

                     
                         
                                  
                    
                
                 
                 
  

;;; tuple multipliers for rotation are obtained with the procedures
;;; rotate-x-tuple, rotate-y-tuple, rotate-z-tuple

  
                                                            
                                               

                        
                         
                
                
              
              
               
                     
                                           
                                      
                                     
                             
                      
                        
                          
         
               

                         
                         
                
                
              
              
               
                     
                                           
                                      
                                    
                          
                            
                           
                             
         

                                                      
     
      
                            
                                                        
                                      
      
                                                        
                                                       
                                                            
        

                       

                                                

             
        
              
                  
                   
                                                            
             

                       
                                                
             
                              

                    
             

           
                                                            
                           
                                           

                                                      


                                                                   
                         

                         
                         
                
                
              
              
               
                     
                                           
                                      
                                    
                          
                            
                           
                             
         

                                                      
     
      
                               
                                                        
                                        
      
                                                     
                                                       
                                                          
        

             
        
              
                  
                   
                                                            
             

                       
          

  

                   

                                                                   

                         
                         
                
                
              
              
               
                     
                                           
                                      
                                    
                          
                            
                           
                             
         

                                                      
     
      
                            
                                                          
                                      
      
                                                     
                                                          
                                                          
        

             
        
              
                  
                   
                                                            
             

                       
                                             
             
                                     

           
                                                         
                           
                                                  

                                                   

           
  

(define e_x
  (+ (* (/ (* -1 (sin phi) (cos theta)) (sin theta)) d/dphi)
     (* (cos phi) d/dtheta)
     (* (/ (sin phi) (sin theta)) d/dpsi)))
(define e_y
  (+ (* (/ (* (cos phi) (cos theta)) (sin theta)) d/dphi)
     (* (sin phi) d/dtheta)
     (* (/ (* -1 (cos phi)) (sin theta)) d/dpsi)))
(define e_z d/dphi)

  

                                                                   

                         

                                  
                                                  
                                                       
 

                         

                                  
                                                  
                                                       
 

                                  
                                                  
                                                       
 

  

(define so3-vector-basis
  (down e_x e_y e_z))

(define so3-dual-basis
  (vector-basis->dual so3-vector-basis Euler-angles))

(define so3-basis
  (make-basis so3-vector-basis so3-dual-basis))

  

                                      
                                                       
                                           

                           
          
                  
             
              
         
                 
                                 
                                                         
                      
                   
                     
                                                  
                                                  
                                                   

  

(define so3-structure-constants
  (up (down (down 0 0 0) (down 0 0 -1) (down 0 1 0))
      (down (down 0 0 1) (down 0 0 0) (down -1 0 0))
      (down (down 0 -1 0) (down 1 0 0) (down 0 0 0))))

;;;----------------------------------------------------------------
;;; Euler velocities as components of differential...

;;; differential of d/dt takes derivatives of functions on rotations
;;; along paths in rotations
  
   
                       
                          
                                 
                               
                                
             
                                
                                                 
                            

                   
                                                             
                     
                                                             
                   
                                                              


                                                             
                          
                             
                                    
                                  
                                   
               
                           
                                                      
                           
                                                  
                                                         
                            
                               
                                                
  

  

                                                   

   
                       
                          
                                 
                               
                                
            
                                                           
                                                    
                                                       
                     
                                     
                             
                 
   
                                                       
                                        
                                                          
                                        
                                                       

                                      

                                                  
                                  
                                    
         
               
      
                                                        
                                          
      
                                                           
                                          
                                                              

          

  

  

                                                                
                                          

                                   
                             
                                         

                                                                   

                                                         
                                  
                                                   

                                                              
                          

              

                            
                                 
                           
     
                                                                       
                                                                    
                               
                                                                          
                                                                       
                               
                                                                         

                            
                         
                              
                                
     
                                              
                                           
                               
                               
                                  
                                              
                                           
                                  
                                  
                                  
                                 
                                    
                         

            
           
                                                    
                                          
                              
                              
                                 
                                                    
                                          
                                 
                                 
                                 
                                       
                                   
                         
                              
                              
                                   

          
           
                                                    
                                          
                              
                              
                                 
                                                    
                                          
                                 
                                 
                                 
                                       
                                   
                         
                              
                              
                                                            

          
           
                                                    
                                          
                              
                              
                                 
                                                    
                                          
                                 
                                 
                                 
                                       
                                   
                         
                              
                              
                                                  
                                                  
        

     
                        
                        
          
                                      
                               
        
                                                         
                                                  
        

           
  
  

(define ep_x
  (+ (* (cos psi) d/dtheta)
     (* (/ (sin psi) (sin theta)) d/dphi)
     (* (/ (* -1 (sin psi) (cos theta)) (sin theta)) d/dpsi)))
(define ep_y
  (+ (* (* -1 (sin psi)) d/dtheta)
     (* (/ (cos psi) (sin theta)) d/dphi)
     (* (/ (* -1 (cos psi) (cos theta)) (sin theta)) d/dpsi)))
(define ep_z d/dpsi)

  

                         

                            

                                     
                                                  
                              
                              
 

                            

                                     
                                                  
                              
                              
 

                            

                                     
                                                  
                              
                              
 

                                                 
                

  

(define so3p-vector-basis
  (down ep_x ep_y ep_z))

(define so3p-dual-basis
  (vector-basis->dual so3p-vector-basis Euler-angles))

(define so3p-basis
  (make-basis so3p-vector-basis so3p-dual-basis))

  

                           
          
                  
             
              
         
                 
                                 
                                
                                
                       
                    
                      

                                                  
                                                  
                                                   

  

(define so3p-structure-constants
  (up (down (down 0 0 0) (down 0 0 1) (down 0 -1 0))
      (down (down 0 0 -1) (down 0 0 0) (down 1 0 0))
      (down (down 0 1 0) (down -1 0 0) (down 0 0 0))))

  

                                   

   
                       
                          
                                 
                               
                                
            
                                                            
                                                    
                                                       
                     
                                     
                             
                 

   
                                                       
                                        
                                                       
                                           
                                                       

                       

                       
                                   
                          
                                 
               
      
                                                  
                                      
      
                                                  
                                         
                                                        

       

                              

      
       
                        
                                             
                                
                        
                              
                            
                             
                        
                                                   
                               
                          
            

  

  

                                                                   
                                                       
                                                                   

  

(define (Angles->M q)
  (let ((vartheta (ref q 0))
	(varphi (ref q 1))
	(varpsi (ref q 2)))
    (* (rotate-z-tuple varphi)
       (rotate-x-tuple vartheta)
       (rotate-y-tuple varpsi))))

(define (Angles->M^-1 q)
  (let ((vartheta (ref q 0))
	(varphi (ref q 1))
	(varpsi (ref q 2)))
    (* (rotate-y-tuple (- varpsi))
       (rotate-x-tuple (- vartheta))
       (rotate-z-tuple (- varphi)))))
  

                           
                                              
                                                  
                                                                      
                          
                            
                                                  
                         
       
                 
                 
                     
                                                          
                              
                                                                  
                                                                   

                                                                        
                                                                                        

                                              
                                                  
                                                                      
                          
                            
                                                  
                         
       
                 
                 
                     
                                                                        
                                                                                    

                                              
                                                  
                                                                      
                          
                            
                                                  
                         
       
                 
                 
                     
                                                                        
          

  

(define ea_x
  (+ (* (cos varphi) d/dvartheta)
     (* (* (sin varphi) (tan vartheta)) d/dvarphi)
     (* (/ (* -1 (sin varphi)) (cos vartheta)) d/dvarpsi)))

(define ea_y
  (+ (* (sin varphi) d/dvartheta)
     (* (* -1 (cos varphi) (tan vartheta)) d/dvarphi)
     (* (/ (cos varphi) (cos vartheta)) d/dvarpsi)))

(define ea_z d/dvarphi)

(define so3a-vector-basis
  (down ea_x ea_y ea_z))

(define so3a-dual-basis
  (vector-basis->dual so3a-vector-basis alternate-angles))

(define so3a-basis
  (make-basis so3a-vector-basis so3a-dual-basis))

  

                                     
                                                      
                                  
                                       

 

                                     
                                                      
                                  
                                       
 

                                     
                                                      
                                  
                                       
 

                                        
                                  
                                       
                                           

                           
          
                  
             
              
         
                 
                                 
                                    
                                         
                       
                    
                      
                                                  
                                                  
                                                   

  

(define so3a-structure-constants
  (up (down (down 0 0 0) (down 0 0 -1) (down 0 1 0))
      (down (down 0 0 1) (down 0 0 0) (down -1 0 0))
      (down (down 0 -1 0) (down 1 0 0) (down 0 0 0))))

  

                               
                                                   
     
                                                        
                                                     
                                      
                                      
                                            
                                           
                                        
                            
                                                     
                                                        
                                      
                                      
                                          

                     
                                                              
                                                    
                                     
                                     
                                           
                                                 
                                       
                           
                                                           
                                                       
                                     
                                     
                                          
                                  
                                       
                                  

                   
                                                              
                                                    
                                     
                                     
                                           
                                                 
                                       
                           
                                                           
                                                       
                                     
                                     
                                          
                                  
                                       
                                                                               

                   
                                                              
                                                    
                                     
                                     
                                           
                                                 
                                       
                           
                                                           
                                                       
                                     
                                     
                                          
                                  
                                       
                                                                           

           
                                  
         
                                                                               
         
                                                                           

  

(define eap_x
  (+ (* (cos varpsi) d/dvartheta)
     (* (/ (* -1 (sin varpsi)) (cos vartheta)) d/dvarphi)
     (* (* (sin varpsi) (tan vartheta)) d/dvarpsi)))

(define eap_y
  d/dvarpsi)

(define eap_z
  (+ (* (sin varpsi) d/dvartheta)
     (* (/ (cos varpsi) (cos vartheta)) d/dvarphi)
     (* (* -1 (cos varpsi) (tan vartheta)) d/dvarpsi)))

  

                                        
                                                      
                                  
                                       
 

                                        
                                                      
                                  
                                       
 

                                        
                                                      
                                  
                                       
 

  

(define so3ap-vector-basis
  (down eap_x eap_y eap_z))

(define so3ap-dual-basis
  (vector-basis->dual so3ap-vector-basis alternate-angles))

(define so3ap-basis
  (make-basis so3ap-vector-basis so3ap-dual-basis))

  

           
                      
                         
                                  
                                       
                                       

                       
          
                  
             
              
         
                 
                                 
                                    
                                         
                        
                     
                       
                                                  
                                                  
                                                   

  

(define so3ap-structure-constants
  (up (down (down 0 0 0) (down 0 0 1) (down 0 -1 0))
      (down (down 0 0 -1) (down 0 0 0) (down 1 0 0))
      (down (down 0 1 0) (down -1 0 0) (down 0 0 0))))

  

                                                                   

                                            

                                             
                             
                                
                                         
                                                 
   
                                                             
                                          
                                                         
                                                          
                                           

   
                       
                              
                                  
                                
                                 
            
                                                             
                                                    
                                                       
                     
                                     
                             
                 
   
                                                             
                                          
                                                         
                                                          
                                           

  

;;; A theorem of SO3
  
                                       

                                     
                                     
                                     

                  
                     
                  
                 
             
                                          
                                                 
      
                        
    
   
                  
                                        
                  
                                      
                      
     
          


                  
                     
                  
                 
             
                                          
                                                 
      
                        
    
   
                  
                                        
                  
                                      
                      
     
          

                                     
                        
                                 

  