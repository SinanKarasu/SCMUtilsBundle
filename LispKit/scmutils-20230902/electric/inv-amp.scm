                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define (inverting-amplifier rs rf op)
  (cascade (series->2-port (resistor rs))
	   (parallel-parallel op
			      (series->2-port (resistor rf)))))

(define LF357
  (opamp 1e5				;Avol
	 10.0				;Rout
	 1e12				;Rin
	 (* :2pi 60)			;principal-pole
	 ))

  
    
                          
                          
                                             
        

                                                   
                                   
                         
  