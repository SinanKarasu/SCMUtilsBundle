                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

;;; Now to do the Poincare section.  
;;;  Map explorer:
;;;   Left button starts a trajectory.
;;;   Middle button continues a trajectory.
;;;   Right button interrogates coordinates.

(define-optionals* (explore-map window poincare-map (mode-or-n scmutils:default-object))
  (let* ((default-n 1000)
	 (collector
	  (cond ((default-object? mode-or-n)
		 (default-collector (default-monitor window)
				    poincare-map
				    default-n))
		((number? mode-or-n)
		 (default-collector (default-monitor window)
				    poincare-map
				    mode-or-n))
		(else poincare-map))))
    (define (button-loop ox oy)
      (pointer-coordinates window
	(lambda (x y button)
          (case button
            ((0)
             (display "Started: ")
             (write-line (list x y))
             (collector x y button-loop map-failed))
            ((1)
             (if (eq? ox 'ignore)
                 (button-loop 'ignore oy)
                 (begin (display "Continued: ")
                        (write-line (list ox oy))
                        (collector ox oy button-loop map-failed))))
            ((2)
             (display "Hit: ")
             (write-line (list x y))
             (button-loop ox oy))))))
    (define (map-failed)
      (display "Illegal point \n")
      (button-loop 'ignore 'ignore))
    (newline)
    (display "Left button starts a trajectory.")
    (newline)
    (display "Middle button continues a trajectory.")
    (newline)
    (display "Right button interrogates coordinates.")
    (newline)
    (button-loop 'ignore 'ignore)))

(define default-collector (lambda (monitor pmap n) (lambda (x y done fail)
  (let lp ((n n) (x x) (y y))
    (monitor x y)
    (if (fix:> n 0)
        (pmap x y
              (lambda (nx ny)
                (lp (fix:- n 1) nx ny))
              fail)
        (done x y))))))

(define default-monitor (lambda (win) (lambda (x y)
  (plot-point win x y))))

(define (pointer-coordinates window continue)
  (beep)
  (get-pointer-coordinates window continue))

                            
                                    
                                    
                                         
                    
                    
  

  
                                                                
                          

                                               
                         
                               
                                 
                                                  
                                
                
           
                     
  
  
;;; For iterating maps of the shape used by explore-map.

(define iterated-map (lambda (map n) (lambda (x y continue fail)
  (if (fix:< n 0) (error "iterated-map: cannot invert map"))
  (let loop ((x x) (y y) (i n))
    (if (fix:= i 0) 
	(continue x y)
	(map x y
	     (lambda (nx ny)
	       (loop nx ny (fix:- i 1)))
	     fail))))))

(define (display-map window poincare-map x y n)
  (plot-point window x y)
  (if (fix:> n 0)
      (poincare-map 
       x y
       (lambda (nx ny)
	 (display-map window poincare-map nx ny (fix:- n 1)))
       (lambda ()  
	   (newline)
	   (display "Illegal point: ")
	   (write (list x y))))))


;;; For example, first a simple problem.

(define standard-map (lambda (K) (lambda (x y continue fail)
  (let ((yp (flo:pv (flo:+ y (flo:* K (flo:sin x))))))
    (continue (flo:pv (flo:+ x yp)) yp)))))

(define standard-map-inverse (lambda (K) (lambda (x y continue fail)
  (let ((xp (flo:pv (flo:- x y))))
    (continue xp (flo:pv (flo:- y (flo:* K (flo:sin xp)))))))))

;;; This is the 0-2pi principal value:

(define (flo:pv x)
  (flo:- x (flo:* |2pi| (flo:floor (flo:/ x |2pi|)))))

   
                                 
                        
                                  
                                    
                         
              
                                   
                              
                                                       

                                 
                        
                                   
                                          

                                 

                                                      
                                                

                                                      
                                        
                       

                                     
                                
                            
                                                       

                                                
                                               

                                              
                                   
                                         
               
                                    
                          
                                 
                                     
             
                
                    
                 
           
                                          
                        

                                                    
                       
                                      

                        
                       
                             
                                                 
                                       
                       
                                    
              
      
                                                              
         

                    

                                                             
                       

                                  

                        
                       
                             
                                                 
                                        
                       
                                    
              
      
                                                              
         

                    

                                                    
                                                   
                       

                                  

                        
                       
                             
                                                 
                                       
                       
                                     
              
      
                                                              
         

                    
  

  
                                                                
                                                                     
                                        

                                                      
                             
                    
                                
                    
                                     
                               
                        
                          
                       
                                  
                          
                           
                    
                             
                         
            
                         
                   
      
                          
                        
                       
       
                            
                          
                         
      
                          
                    
                           
                                        
           
                                              
           
                                                   
           
                                                    
                      

                                                               
                     

                              
                                                      
                                       

                                              
                                   
                           
               
                                    
                          
                                 
                                     
             
                
                    
                 
        
                                          
                        

  
