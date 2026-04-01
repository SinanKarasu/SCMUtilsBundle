                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; In active region, a mosfet has the characteristic:

(define iD-sat (lambda (K VT) (lambda (vG)
  (* 1/2 K (square (- vG VT))))))


(- ((iD-sat 'K 'V_T) (- 'v_I (* 'i_D 'R_S))) 'i_D)
  
                                      
                    
                       
                         
                   
                         
              
  

(let ((K 'K) (RS 'R_S) (id 'i_D) (vt 'V_T) (vi 'v_I))
  (-
   (- ((iD-sat K vt) (- vi (* id RS))) id)
   (+ (* 1/2 K (square RS) (square id))
      (* -1 (+ (* K RS (- vi vt)) 1) id)
      (* 1/2 K (square (- vi vt))))))

(define (quadratic-solution a b c)
  (list (/ (+ (- b) (sqrt (- (square b) (* 4 a c))))
	   (* 2 a))
	(/ (- (- b) (sqrt (- (square b) (* 4 a c))))
	   (* 2 a))))

(let ((K 'K) (RS 'R_S) (vt 'V_T) (vi 'v_I))
  (quadratic-solution (* 1/2 K (square RS))
		      (* -1 (+ (* K RS (- vi vt)) 1))
		      (* 1/2 K (square (- vi vt)))))




(let ((K (& 'K (/ ampere volt)))
      (RS (& 'R_S ohm))
      (id (& 'i_D ampere))
      (vt (& 'V_T volt))
      (vi (& 'v_I volt)))
  (-
   (- ((iD-sat K vt) (- vi (* id RS))) id)
   (+ (* 1/2 K (square RS) (square id))
      (* -1 (+ (* K RS (- vi vt)) 1) id)
      (* 1/2 K (square (- vi vt))))))


(let ((K (& 'K (/ ampere (square volt))))
      (RS (& 'R_S ohm))
      (id (& 'i_D ampere))
      (vt (& 'V_T volt))
      (vi (& 'v_I volt)))
  ((iD-sat K vt) (- vi (* id RS))))



(let ((K (& 'K (/ ampere (square volt))))
      (RS (& 'R_S ohm))
      (id (& 'i_D ampere))
      (vt (& 'V_T volt))
      (vi (& 'v_I volt)))
  (-
   (- ((iD-sat K vt) (- vi (* id RS))) id)
   (+ (* 1/2 K (square RS) (square id))
      (* -1 (+ (* K RS (- vi vt)) 1) id)
      (* 1/2 K (square (- vi vt))))))



(let ((K (& 'K (/ ampere (square volt))))
      (RS (& 'R_S ohm))
      (vt (& 'V_T volt))
      (vi (& 'v_I volt)))
  (quadratic-solution (* 1/2 K (square RS))
		      (* -1 (+ (* K RS (- vi vt)) 1))
		      (* 1/2 K (square (- vi vt)))))
  
   
                                        
                                               
                        
         
   
                                        
                                                      
                        
          
  


;;; Power MOSFET

(let ((K (& 2 (/ ampere (square volt))))
      (RS (& 8 ohm))
      (vt (& 2 volt))
      (vi (& 3 volt)))
  (quadratic-solution (* 1/2 K (square RS))
		      (* -1 (+ (* K RS (- vi vt)) 1))
		      (* 1/2 K (square (- vi vt)))))

  
                                                             
  

(let ((K (& 2 (/ ampere (square volt))))
      (RS (& 20 ohm))
      (vt (& 2 volt))
      (vi (& 6.5 volt)))
  (quadratic-solution (* 1/2 K (square RS))
		      (* -1 (+ (* K RS (- vi vt)) 1))
		      (* 1/2 K (square (- vi vt)))))
  
                                 
  



(let ((K (& 2 (/ ampere (square volt))))
      (RS (& 8 ohm))
      (vt (& 2 volt))
      (vi (& 2 volt)))
  (quadratic-solution (* 1/2 K (square RS))
		      (* -1 (+ (* K RS (- vi vt)) 1))
		      (* 1/2 K (square (- vi vt)))))
  
                              
  
;;; So negative root is correct.

;;; vO 
(let ((K (& 2 (/ ampere (square volt))))
      (RS (& 8 ohm))
      (vt (& 2 volt))
      (vi (& 3 volt)))
  (* RS
     (cadr
      (quadratic-solution (* 1/2 K (square RS))
			  (* -1 (+ (* K RS (- vi vt)) 1))
			  (* 1/2 K (square (- vi vt)))))))
  
                          
  

(let ((K (& 2 (/ ampere (square volt))))
      (RS (& 8 ohm))
      (vt (& 2 volt))
      (vi (& 4 volt)))
  (* RS
     (cadr
      (quadratic-solution (* 1/2 K (square RS))
			  (* -1 (+ (* K RS (- vi vt)) 1))
			  (* 1/2 K (square (- vi vt)))))))
  
                           
  

;;; Source Follower

(define (vOS vI)
  (let ((K (& 2 (/ ampere (square volt))))
	(RS (& 8 ohm))
	(VT (& 2 volt)))
    (* RS
       (cadr
	(quadratic-solution (* 1/2 K (square RS))
			    (* -1 (+ (* K RS (- vI VT)) 1))
			    (* 1/2 K (square (- vI VT))))))))

(vOS (& 4 volt))
  
                          
  


((D vOS) (& 4 volt))
                       

((D vOS) (& 3 volt))
                       

((D vOS) (& 5 volt))
                       

;;; Symbolic

(define (vOSs vI)
  (let ((K (& 'K (/ ampere (square volt))))
	(RS (& 'R_S ohm))
	(VT (& 'V_T volt)))
    (* RS
       (cadr
	(quadratic-solution (* 1/2 K (square RS))
			    (* -1 (+ (* K RS (- vI VT)) 1))
			    (* 1/2 K (square (- vI VT))))))))
(vOSs (& 'v_I volt))
  
  
                                       
                                                            
              
      
  

((D vOSs) (& 'v_I volt))
  
                                                          
  



;;; Common Source Voltage Amplifier with source degeneration

(define (vOD vI)
  (let ((K (& 2 (/ ampere (square volt))))
	(VDD (& 50 volt))
	(RS (& 20 ohm))
	(RL (& 100 ohm))
	(VT (& 2 volt)))
    (- VDD
       (* RL
	  (cadr
	   (quadratic-solution (* 1/2 K (square RS))
			       (* -1 (+ (* K RS (- vI VT)) 1))
			       (* 1/2 K (square (- vI VT)))))))))

(vOD (& 6.5 volt))
  
              
  


((D vOD) (& 6.5 volt))
                         

(define (vODs vI)
  (let ((K (& 'K (/ ampere (square volt))))
	(VDD (& 'VDD volt))
	(RS (& 'R_S ohm))
	(RL (& 'R_L ohm))
	(VT (& 'V_T volt)))
    (- VDD
       (* RL
	  (cadr
	   (quadratic-solution (* 1/2 K (square RS))
			       (* -1 (+ (* K RS (- vI VT)) 1))
			       (* 1/2 K (square (- vI VT)))))))))


((D vODs) (& 'V_I volt))
  
                                                                   
                                                         
  


;;; Differential Amplifier

  

                                                        
                         
                          
               
                       
                                       
                    
                                    
                             
             
     
       


                                                
           
       
                      
     
                      
                  
                          
                                          
                          
         
                         
            
        
                      
                                       
       

                                                
           
       
                      
     
                      
                  
                          
                                          
                          
                                        
                                  
                  
       

                                                
           
       
                      
     
                      
                  
                          
                                          
                          
                                        
                                  
           
  
        
                
            
                                 
                          
                                 
                
              
     
  

                                  

                        
                                                              
             
         
                        
       
                        
                    
                     
                                     
                     
                                          
                                    
       
  
           
                                        
                
        
     
  

                        
                                                              
             
         
                        
       
                        
                    
                     
                                     
                     
                                          
                                    
       
  
           
    
                                                     
        
           
  


  