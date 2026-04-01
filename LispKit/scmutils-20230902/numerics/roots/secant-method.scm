                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Secant method

(define (secant-method f guess1 guess2 argepsilon valepsilon zeroepsilon maxiter)
  (define (secant-iteration pk-1 fpk-1 pk fpk count)
    ;;(pp (list pk-1 fpk-1 pk fpk))
    (cond ((close-enuf? pk-1 pk argepsilon) pk)
	  ((< (magnitude fpk) valepsilon) pk)
	  ((> count maxiter)
	   `(maxiter: ,pk-1 ,fpk-1 ,pk fpk count))

	  ((< (magnitude (- fpk-1 fpk)) zeroepsilon)
	   (let* ((pk+1 (/ (+ pk pk-1) 2))
		  (fpk+1 (f pk+1)))
	     (secant-iteration pk fpk pk+1 fpk+1 (+ count 1))))
	  (else
	   (let* ((pk+1
		   (- pk
		      (* (- pk pk-1)
			 (/ fpk (- fpk fpk-1)))))
		  (fpk+1 (f pk+1)))
	     (secant-iteration pk fpk pk+1 fpk+1 (+ count 1))))))	   
  (secant-iteration guess1 (f guess1) guess2 (f guess2) 0))

  
                                                
                        

                                                 
                            

                                                
                           

                                                   
                           

                                                   
        

                                                  
                           

                                      
                                          
                                                       
                           
  
