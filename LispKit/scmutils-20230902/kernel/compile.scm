                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(for-each cf-conditionally
	  '("utils"
	    "numeric"
	    "iterat"
	    "structs"
	    "express"

	    "modarith"

	    "ghelper"
	    "generic"
	    "mathutil"

	    "extapply"

	    "types"
	    
	    "operator"
	    "diff"
	    "deriv"
	    "function"
;;;	    "function-memoized"

	    "matrices"
	    "vectors"
	    "quaternion"
	    "numbers"

	    "strutl"
	    "pseries"

	    "numsymb"
	    "heuristic"


;;;         "litfun"           ; Has upper/lower case

	    "genenv"
	    "custom-repl"
	    ))


(with-case-preserved
    (lambda ()
      (cf-conditionally
       "litfun")))
