                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(if (not (file-processed? "general/comutils" "scm" "com"))
    (cf "general/comutils"))
(load "general/comutils")


(with-symbols-canonicalized
    (lambda ()
      (for-each (lambda (subdir)
		  (with-working-directory-pathname subdir
		    (lambda () (load "compile"))))
		'("general"
		  "kernel"
		  "simplify"
		  "display"
		  "enclose"
		  "numerics"
		  "poly"))))

(with-case-preserved
    (lambda ()
      (for-each (lambda (subdir)
		  (with-working-directory-pathname subdir
		    (lambda () (load "compile"))))
		'("units" "mech"))))

