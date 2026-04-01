                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Coordinate Transformation to State Transformation

  
                                                                

                
                   
                    
          
                           
                               
                           
    
  

  
                        
                                  
               
                  
       
                                
      
             
  

  
                               

                
                         
             
                                  
              
                    
  

(define (F->C F)
  (define (C local)
    (let ((n (vector-length local)))
      (define (f-bar q-prime)
	(define q
	  (compose F (Gamma q-prime)))
	(Gamma q n))
      ((Gamma-bar f-bar) local)))
  C)

;;; The following transformations are applicable to 
;;;  configuration coordinates. 

(define (rectangular->polar rectangular-tuple)
  (let ((x (ref rectangular-tuple 0))
        (y (ref rectangular-tuple 1)))
    (let ((r (sqrt (+ (square x) (square y))))
          (phi (atan y x)))
      (up r phi))))

(define (r->p tqv)
  (rectangular->polar (coordinate tqv)))


(define (polar->rectangular polar-tuple)
  (let ((r (ref polar-tuple 0)) 
        (phi (ref polar-tuple 1)))
    (let ((x (* r (cos phi))) 
          (y (* r (sin phi))))
      (up x y))))

(define (p->r tqv)
  (polar->rectangular (coordinate tqv)))

  
                 
          
              
               
                                
                                       
                                                    
                                                  


                             
                                      
                 

                
                                             
                                          
                                                
                                       
                          
                
  

  
                           

                                 
                        
                                  
                                    
                         
              
                                   
                              
                                                       

                                 
                        
                                   
                                          

                                 

                
                                           
                                 
                                         
                                           
                        
                     
                                  

                
                      
                                              
                             
      
                            
                                          
                                                
  

  
                                                     

                        
                              
                             
                        
                                           

                                      
                        
                            
                               
                                     
                               

                          
                    
                                          

                
                                           
                                 
                                         
                                           
                        
                     
                                  

                
                      
                                              
                             
      
                            
                                          
                                                
  

;;; Spherical Coordinates (radius, colatitude, longitude)

(define (spherical->rectangular q)
  (let ((r (ref q 0))
	(theta (ref q 1))
	(phi (ref q 2)))
    (let ((x (* r (sin theta) (cos phi)))
	  (y (* r (sin theta) (sin phi)))
	  (z (* r (cos theta))))
      (coordinate-tuple x y z))))  

(define (s->r local)
  (spherical->rectangular (coordinate local)))

(define (rectangular->spherical q)
  (let ((x (ref q 0))
	(y (ref q 1))
	(z (ref q 2)))
    (let ((r (sqrt (+ (* x x) (* y y) (* z z)))))
      (let ((theta (acos (/ z r)))
	    (phi (atan y x)))
	(up r theta phi)))))

(define (r->s local)
  (rectangular->spherical (coordinate local)))

  
                         
                    
                                         
              
                          

                             
                              
                             
                                        

                
                                       
               
                                             
                                                       
                                            

                
                     
                                         
             
                                            
                                                      
                                                            
                                         
                          
         
  

;;; Rotations about the rectangular axes

(define Rx (lambda (angle) (lambda (q)
  (let ((ca (cos angle))
	(sa (sin angle)))
    (let ((x (ref q 0))
	  (y (ref q 1))
	  (z (ref q 2)))
      (up
       x
       (- (* ca y) (* sa z))
       (+ (* ca z) (* sa y))))))))

(define Ry (lambda (angle) (lambda (q)
  (let ((ca (cos angle))
	(sa (sin angle)))
    (let ((x (ref q 0))
	  (y (ref q 1))
	  (z (ref q 2)))
      (up
       (+ (* ca x) (* sa z))
       y
       (- (* ca z) (* sa x))))))))

(define Rz (lambda (angle) (lambda (q)
  (let ((ca (cos angle))
	(sa (sin angle)))
    (let ((x (ref q 0))
	  (y (ref q 1))
	  (z (ref q 2)))
      (up
       (- (* ca x) (* sa y))
       (+ (* ca y) (* sa x))
       z))))))



