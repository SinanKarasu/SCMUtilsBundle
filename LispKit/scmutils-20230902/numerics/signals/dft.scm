                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Assume we have loaded the dumb fft program.
;; [scmutils-lispkit] stripped MIT declare form

(define (fft x)
  (map heuristic-round-complex
       ((cadr (make-transform-pair (length x))) x)))

(define (ifft x)
  (map heuristic-round-complex
       ((caddr (make-transform-pair (length x))) x)))

  
                            
                                         

                            
                         

                                   
                         

                                       
                            
                          
      
                
                        
                                     
                         

                                     
                             

                                     
                             

                                     
                             

                                     
                         

                                       
                            
                          
      
                
                        

                                     
                         

                                     
                                 

                                     
                                    

                                     
                                 

                                     
                         
  

;;; But I want both the time domain and the frequency domain to be
;;; centered so that 0 is in the middle of the sample sequence.

(define (rotate-list l n2)
  (append (list-tail l n2) (list-head l n2)))

(define (dft x)
  (let ((n (length x)))
    (assert (power-of-2? n))
    (let ((n2 (quotient n 2)))
      (rotate-list (fft (rotate-list x n2)) n2))))

(define (idft x)
  (let ((n (length x)))
    (assert (power-of-2? n))
    (let ((n2 (quotient n 2)))
      (rotate-list (ifft (rotate-list x n2)) n2))))

;;; Suppose we have a function that takes real arguments in the
;;; interval [-a,+a) and we want to sample that interval to make a
;;; discrete sequence of length n for the dft program:

(define (samples n f a)
  (assert (power-of-2? n))
  (map f (iota n (- a) (/ (* 2 a) n))))

  
                                               
                         

                                               
                             

                                               
                             

                                               
                             

                                               
                         


                                               
                         

                                               
                                 

                                               
                                 

                                               
                                 

                                               
                         

                          

         
                         
                       
        

                  

                   

                       
                              
  
