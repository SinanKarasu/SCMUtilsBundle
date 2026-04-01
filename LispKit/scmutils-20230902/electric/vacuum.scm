                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; A Vacuum diode's v-i characteristic is approximated by the Childs-Langmuir Law.
;;;  The parameter P is called the perveance.

(define vacuum-diode-plate-current (lambda (P) (lambda (vPK)
  (if (> vPK 0)
      (let ((iP (* P (expt vPK 3/2))))
	iP)
      0))))

  
                                               
  
                             
  


               

                                                                 
                     
  
                                     
  


                                                                     
                     
  
                                          
  


                                              
                                                                 

                          
                        


                                                                    
                                         
  
                   
                      
          
                      
                       
                         
  
      
                                 

                    
                                                                     

                          
  
                                
  

                          
  
                
  

                              
  
                 
  

                                     
  
                           
  


                           
  
                              
  

                               
  
                                 
  

                                      
  
                           
  
  

;;; A Vacuum triode's characteristic is also approximated
;;;  by a modified Childs-Langmuir Law.  

(define vacuum-triode-plate-current (lambda (P mu) (lambda (vGK vPK)
  (let ((veff (+ vGK (/ vPK mu))))
    (if (> veff 0)
        (let ((iP (* P (expt veff 3/2))))
          iP)
        0)))))

;;; But this is not really very accurate, and it does not
;;;  account for grid current.  So we need a better model.
;;; One suggestion, by Kristjan Dempwolf and Udo Zolzer,
;;; "A Physically-motivated Triode Model for Circuit 
;;;  Simulations" takes eight parameters:

(define vacuum-triode-currents (lambda (GK CK muK gammaK GG CG xiK IG0) (lambda (vGK vPK continue)
  ;; continue = (lambda (iK iG iP) ...)
  (let ((veff (+ vGK (/ vPK muK))))
    (let* ((iK (* -1
                  GK
                  (expt (/ (log (+ 1 (exp (* CK veff))))
                           CK)
                        gammaK)))
           (iG (+ IG0
                  (* GG
                     (expt (/ (log (+ 1 (exp (* CG vGK))))
                              CG)
                           xiK))))
           (iP (- (+ iG iK))))
      (continue iK iG iP))))))

  
                                              

                      
                                                  
                                                     


                                    

                            
  
                                                                   
  

                            
  
                                                                  
  

                           
  
                                                                 
  
  