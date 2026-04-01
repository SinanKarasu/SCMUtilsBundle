                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Traditional Grad, Div, Curl, Lap in 3d rectangular coords

(define Grad
  (make-operator
   (lambda (f)				; function on 3d space
     (vector ((partial 0) f) ((partial 1) f) ((partial 2) f)))
   'Grad))

(define Div
  (make-operator
   (lambda (f3)				;3d vector of functions on 3d space
     (g:+ ((partial 0) (g:ref f3 0))
	  ((partial 1) (g:ref f3 1))
	  ((partial 2) (g:ref f3 2))))
   'Div))

(define Curl
  (make-operator
   (lambda (f3)				;3d vector of functions on 3d space
     (let ((Dx (partial 0)) (Dy (partial 1)) (Dz (partial 2))
	   (fx (g:ref f3 0)) (fy (g:ref f3 1)) (fz (g:ref f3 2)))
       (vector (g:- (Dy fz) (Dz fy))
	       (g:- (Dz fx) (Dx fz))
	       (g:- (Dx fy) (Dy fx)))) )
   'Curl))

(define Lap
  (make-operator
   (lambda (f)				; function on 3d space
     (g:+ ((expt (partial 0) 2) f)
	  ((expt (partial 1) 2) f)
	  ((expt (partial 2) 2) f)))
   'Lap))

  
                                                              

         
                                                                     

                        
  
                                
                                
                                 
  

                       
  
                                 
                                 
                                  
  

                        
  
   
                                                                         
                                                                         
                                                                          
  

                       
  
                                             
                                             
                                              
  

                                           
                       
  
   
                                                
                                                
                                                 
                                                
                                                
                                                 
                                                
                                                
                                                  
  

              

                                                              

                                                              

         
                                                                     


                               
                


                              
       

                  
            
               
       

                   
                               
               
                

                        
                    
                                        
               
       

  

  
                                                

           
                                               

                    

           
                
               
                                
         

            
                
              
             
          

            
                
                                                   
                                  
          

                    

                               
  
          
  

                              
  
                                             
                                             
                                              
  

       

                                     
                              

                                    
                                           

                         
  