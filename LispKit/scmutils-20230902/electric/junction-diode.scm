                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

  (define (safe-exp x)
    (if (differential? x)
	(exp x)
	(cond ((< x -500) (exp -501))
	      ((> x +500) (exp 501))
	      (else (exp x)))))

(define diode-current (opt*-lambda (IS q/kT (n scmutils:default-object)) (lambda (v)
  (if (default-object? n) (set! n 1.0))	 ; 1<n<2 depending on junction.
  (* IS (- (safe-exp (* (/ q/kT n) v)) 1)))))

  
                           

                                    
      
  
                                 
  

  

(define diode-incremental-resistance (opt*-lambda (IS q/kT (n scmutils:default-object)) (lambda (VD)
  (if (default-object? n) (set! n 1.0))	 ; 1<n<2 depending on junction.
  (/ 1
     (* (/ q/kT n)
	(* IS (safe-exp (* (/ q/kT n) VD))))))))


  
                                                            
                                    

                                                    
                                    
               
  
                          
  

                                                    
                                    
               
  
                                     
  

                                                

                                                                              
                                
  
                            
  

  


