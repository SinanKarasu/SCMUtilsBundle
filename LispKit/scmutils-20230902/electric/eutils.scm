                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Combining impedances -- simple stuff -- see MARTHA for more stuff

(define (series z1 z2) (+ z1 z2))

(define (parallel z1 z2) (/ (* z1 z2) (+ z1 z2)))

(define (divider z1 z2) (/ z2 (+ z1 z2)))

(define (resistor R)			;R
  (lambda (s) R))

(define (capacitor C)			;C
  (lambda (s) (/ 1 (* C s))))

(define (inductor L)			;L
  (lambda (s) (* L s)))


(define (dB V)
  (* 20 (logmag V)))

(define (logmag V)
  (log10 (magnitude V)))

(define (freq->s f)
  (* :2pi f +i))

(define (phase V)
  (atan (imag-part V) (real-part V)))

(define (logf->f logf)
  (expt 10 logf))

  
                     
                  
                                         

                             

           
                 
                   
           
             

                    

                                

                    

                                  
       
                       


                                     
                              
                                             

                           
                       

                           
                      

                                       

                                   
                                         
                                             



                 
                                     


                                     

           
                
                   
           
             

                            
                                   
              
  
