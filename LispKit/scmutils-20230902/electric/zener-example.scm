                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Combining impedances

(define (series z1 z2) (+ z1 z2))

(define (parallel z1 z2) (/ (* z1 z2) (+ z1 z2)))

(define (divider z1 z2) (/ z2 (+ z1 z2)))

;;; The Zener diode model
(define Zener-diode-current (lambda (Vz Gz) (lambda (v)
  (cond ((< v (- Vz)) (* Gz (+ v Vz)))
	((> v 0.6) (* Gz (- v 0.6)))
	(else 0)))))

(define load-line-current (lambda (VOC RTH) (lambda (v)
  (/ (- VOC v) RTH))))

(define (operating-point RIN RL VI Vz Gz)
  (let ((RTH (parallel RIN RL))
	(VOC (* (divider RIN RL) VI)))
    (let ((iZ (Zener-diode-current Vz Gz))
	  (ll (load-line-current VOC RTH)))
      (bisect
       (lambda (v)
	 (+ (iZ (- v)) (ll v)))
       (- VI)
       (+ VI)
       1e-15))))

  
                                                    

                                             
                       

                                   
                          
                 
                                                   
           
        
                        

                                             
                       

      
                          
                 
                                                   
           
        
                        

                                              
      
                          
                 
                                                  
           
        
                           

      
                          
                 
                                                  
           
        
                           

                                           

                                           
                       

                      
      
                          
                 
                                                 
           
        
                           
  
  
                            
                               
                               
                            
                          

                                             
                                 
                            

                                           
  
                               
  
                                                      

                    
                               

                       
                          
  

;;; The Zener becomes inactive when the divider
;;; voltage goes below the Zener breakdown 
;;; voltage.

(define (RL-min VI VZ RIN)
  (/ (* VZ RIN) (- VI VZ)))
