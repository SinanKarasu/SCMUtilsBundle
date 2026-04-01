                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Wave variables used in scattering parameters.  
;;; Everything is a function of the complex frequency

;;; Normalization impedance, usually 50 Ohms

(define Zn (resistor 50))			       

(define wave-normalization
  (* 2 (sqrt (abs (real-part Zn)))))

(define Sa (lambda (Zn) (lambda (V I)
  (/ (+ V (* Zn I))
     wave-normalization))))

(define ((Sb Zn) V I)
  (/ (- V (* (conjugate Zn) I))
     wave-normalization)