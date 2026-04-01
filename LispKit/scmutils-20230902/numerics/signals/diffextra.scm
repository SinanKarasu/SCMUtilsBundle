                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  



(define diff:make-rectangular
  (diff:binary-op g:make-rectangular
		  (lambda (x y) 1)
		  (lambda (x y) 1)))

(define diff:real-part
  (diff:unary-op g:real-part g:real-part))

(define diff:imag-part
  (diff:unary-op g:imag-part g:imag-part))


(assign-operation 'make-rectangular
		  diff:make-rectangular
		  differential? differential?)

(assign-operation 'real-part diff:real-part differential?)

(assign-operation 'imag-part diff:imag-part differential?)


  
                                   
                    
                                    
                              
                              
                               
     

         
                              
                              
                                 

             
           
                                       
                                   
        

                               
                      
                   
                   
                               
                     
                 
                     
                      
                                 

             
                                                    
                                 
        

  

