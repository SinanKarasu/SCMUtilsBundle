                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(fluid-let ((compiler:use-multiclosures? #f))
  (for-each cf-conditionally
	    '("weak"
	      "memoize"
	      "canonicalizer")))

(for-each cf-conditionally
	  '(
            "equals"
	    "stack-queue"
            "ambsch"
	    "resource-limit"
	    "logic-utils"
	    "list-utils"
	    "table"
	    "sets"
	    "permute"
	    "line-prefix"
	    "hashcons"
	    "eq-properties"

	    "gjs-cselim"

	    "equation-style-unifier"

	    ))

(with-working-directory-pathname "infix"
  (lambda () (load "compile")))

