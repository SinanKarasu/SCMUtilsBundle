                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

  
                                                         
                                      
          
                                          
                                                
                      
  

(if (not (file-processed? "general/comutils"
			  "scm"
			  (compiler:compiled-code-pathname-type
                           file-types:program)))
    (cf "general/comutils"))

(if (not (file-processed? "general/let-macro"
			  "scm"
			  (compiler:compiled-code-pathname-type
                           file-types:program)))
    (cf "general/let-macro"))

(load "general/comutils")
(load "general/let-macro")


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
		'("solve"
		  "units"
		  "mechanics"
		  "calculus"))))

  
                                   
          
                                          
                                                
                   
  
