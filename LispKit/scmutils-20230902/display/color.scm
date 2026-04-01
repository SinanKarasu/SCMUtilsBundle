                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (with-color window color thunk)
  (dynamic-wind (lambda ()
		  (graphics-operation window
				      'set-foreground-color
				      color))
		thunk
		(lambda ()
		  (graphics-operation window
				      'set-foreground-color
				      *foreground-color*))))
