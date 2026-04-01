                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(set! *divide-out-terms* #f)
        

(define (bridge Z1 Z2 Z3 Z4)
  (parallel-series (l-network Z1 Z2)
		   (cascade (l-network Z3 Z4)
			    (polarity-reverse))))
            

((impedance
  (terminate 
   (bridge (resistor 'R_1)
	   (resistor 'R_2)
	   (resistor 'R_3)
	   (resistor 'R_4))
   (capacitor 'C)))
 's)

((impedance
  (terminate 
   (bridge (resistor 'R_1)
	   (resistor 'R_2)
	   (resistor 'R_3)
	   (resistor 'R_4))
   (resistor 'R_5)))
 's)
  
  
                   
                   
                   
                   
                   
                   
                   
                    
               
               
               
               
               
               
               
                 
  
;;; Correct


((impedance
  (terminate-open
   (bridge (resistor 'R_1)
	   (resistor 'R_2)
	   (resistor 'R_3)
	   (resistor 'R_4))))
 's)
  
                                                                           
  
;;;Correct

((impedance
  (terminate-short
   (bridge (resistor 'R_1)
	   (resistor 'R_2)
	   (resistor 'R_3)
	   (resistor 'R_4))))
 's)
  
                                                                      
                                                       
  
;;;Correct


