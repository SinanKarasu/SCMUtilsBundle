                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Torroidal cores are specified with AL,
;;;   AL is the inductance in nano-henrys 
;;;   per square of the number of turns.

;;; I like the answer in henrys or 
;;;   microhenrys, so I scale accordingly:

(define-optionals* (torroid-inductance AL N (Hy? scmutils:default-object))
  (let ((Hy/nHy 1e-9) (uHy/nHy 1e-3))
    ;;default is microhenrys
    (if (default-object? Hy?)	  
	(* AL uHy/nHy  N N)
	(* AL Hy/nHy  N N))))

(define-optionals* (torroid-turns AL Inductance (Hy? scmutils:default-object))
  (let ((Hy/nHy 1e-9) (uHy/nHy 1e-3))
    ;;default is microhenrys
    (if (default-object? Hy?)
	(sqrt (/ Inductance (* AL uHy/nHy)))
	(sqrt (/ Inductance (* AL Hy/nHy))))))



   
               
                                          
                         
                         
                 
                 
                 
                     

                              
           

                                   
                                  
                               
                                     
  