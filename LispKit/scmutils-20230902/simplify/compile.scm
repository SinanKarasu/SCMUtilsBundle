                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(fluid-let ((compiler:use-multiclosures? #f))
  (for-each cf-conditionally
	    '("simplify"
	      )))

(for-each cf-conditionally
	  '("pcf"
	    "rcf"
	    "split-poly"
	    "fpf"

	    "symbenv"
	    "rule-syntax"
	    "matcher"
	    "rule-simplifier"

	    "unifier-rule-simplifier"

	    ))

(let ((fn "syntax"))
  (if (not (file-processed? fn "scm"
			    (compiler:compiled-code-pathname-type
                             file-types:program)))
      (cf fn))
  (let ((environment (nearest-repl/environment)))
    (load fn environment)
    (load "rule-syntax" environment)
    (for-each (lambda (name)
		(link-variables system-global-environment name
				environment name))
	      '(rule-system))))

(for-each cf-conditionally
	  '("rules"
            "expand-nary"
	    "default"
	    ))

(for-each cf-conditionally
	  '( "sparse"
	     "sparse-interpolate"
	     "sparse-gcd"
	     
	     "pcf-fpf"))

