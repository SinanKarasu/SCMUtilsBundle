                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

((access with-directory-rewriting-rule
	 (->environment '(RUNTIME COMPILER-INFO)))
 ;; This assumes that this file appears in a subdirectory of the
 ;; scmutils top-level directory.
 (let ((pathname (directory-pathname (current-load-pathname))))
   (pathname-new-directory pathname
			   (except-last-pair (pathname-directory pathname))))
 "/usr/local/scmutils/"
 (lambda () (load "load-real")))