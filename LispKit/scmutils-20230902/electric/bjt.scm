                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Nonlinear Hybrid-pi model -- from Getreu p.18

(load "/usr/local/scmutils/src/electric/junction-diode")

  
                                                              
                    
                         
        
                              
                             
                        

                                                
                                                                       
                                           
  

;;; my convention: 
;;;   npn: voltages measured from collector to base to emitter
;;;        currents measured into collector and base and out of emitter. 
;;;   pnp: voltages measured from emitter to base to collector
;;;        currents measured into emitter and out of base and collector.

(define npn-currents (opt*-lambda (IS q/kT beta-f beta-r (VA scmutils:default-object)) (lambda (VBE VCE continue)
  ;; continue = (lambda (IC IB IE) ...)
  (let* ((VBC (- VBE VCE))
	 (IS
	  (if (default-object? VA)
	      IS
	      (/ IS (+ 1 (/ VBC VA))))))
    (let ((ICC ((diode-current IS q/kT) VBE))
	  (IEC ((diode-current IS q/kT) VBC)))
      (let ((ICT (- ICC IEC)))
	(let ((IC (- ICT (/ IEC beta-r)))
	      (IB (+ (/ ICC beta-f) (/ IEC beta-r)))
	      (IE (+ ICT (/ ICC beta-f))))
	  (continue IC IB IE))))))))

(define pnp-currents (opt*-lambda (IS q/kT beta-f beta-r (VA scmutils:default-object)) (lambda (VEB VEC continue)
  ;; continue = (lambda (IC IB IE) ...)
  (let* ((VCB (- VEB VEC))
	 (IS
	  (if (default-object? VA)
	      IS
	      (/ IS (+ 1 (/ VCB VA))))))
    (let ((ICC ((diode-current IS q/kT) VEB))
	  (IEC ((diode-current IS q/kT) VCB)))
      (let ((ICT (- ICC IEC)))
	(let ((IC (- ICT (/ IEC beta-r)))
	      (IB (+ (/ ICC beta-f) (/ IEC beta-r)))
	      (IE (+ ICT (/ ICC beta-f))))
	  (continue IC IB IE))))))))

  
                                                               
                                       
                                           
                                             
                            
                                       
                                           
                                 
                        

                                                               
                                       
                                           
                                             
                            
                                       
                                           
                                 
                        
  

  
                                           
                                                                        

                                           
                                                                        

                 
                                    
                                        
     
                          


                           
                         
  

