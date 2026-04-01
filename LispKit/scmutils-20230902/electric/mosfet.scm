                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Simple MOSFET models, lamb is channel-length modulation parameter

(define-optionals* (n-channel_enhancement-mode_mosfet-current K VT (lamb scmutils:default-object))
  (if (default-object? lamb) (set! lamb 0))
  (define (the-nfet vGS vDS)
    (let* ((vov (- vGS VT))
	   (zero-volts (zero-like vov))
	   (zero-amperes
	    (if (with-units? vov) (& 0 &ampere) 0)))
      (cond ((<= vov zero-volts)	;Cutoff
	     zero-amperes)
	    ((<= zero-volts vov vDS)	;Saturation (Active)
             (let ((iD (* (/ K 2) (expt vov 2))))
               (if (= lamb 0)
                   iD
                   (* iD (+ 1 (* lamb vDS))))))
	    (else			;Ohmic (Switched On)
	     ;;(<= 0 vDS vov)
             (let ((iD (* K (- vov (/ vDS 2)) vDS)))
               (if (= lamb 0)
                   iD
                   (* iD (+ 1 (* lamb vDS)))))))))
  the-nfet)

(define-optionals* (p-channel_enhancement-mode_mosfet-current K VT (lamb scmutils:default-object))
  (if (default-object? lamb) (set! lamb 0))
  (define (the-pfet vSG vSD)
    (let* ((vov (- vSG VT))
	   (zero-volts (zero-like vov))
	   (zero-amperes
	    (if (with-units? vov) (& 0 &ampere) 0)))
      (cond ((<= vov zero-volts)	;Cutoff
	     zero-amperes)
	    ((<= zero-volts vov vSD)	;Saturation (Active)
             (let ((iD (* -1 (/ K 2) (expt vov 2))))
               (if (= lamb 0)
                   iD
                   (* iD (+ 1 (* lamb vSD))))))
	    (else			;Ohmic (Switched On)
	     ;;(<= 0 vSD vov)
             (let ((iD (* -1 K (- vov (/ vSD 2)) vSD)))
               (if (= lamb 0)
                   iD
                   (* iD (+ 1 (* lamb vSD)))))))))
  the-pfet)

	   
;;; Cox is capacitance/area; mu is carrier mobility

(define (mosfet-K mu Cox W/L)
  (* mu Cox W/L))


;;; k is relative permittivity of insulator, 
;;; tox is thickness of insulator

(define (Cox k tox)
  (/ (* k :epsilon_0) tox))

  


                                       
             
                                                      
            
                                                     
                    
                            
                                       
                 
                
                                 
                   
                   
                           
                   
          


                     
                                 
           
       

                                     
                                  
                       

                               
                       

                               
                       

                                       
                                 
           
                        
  
