                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(if (not (file-processed? "mit-scheme"
			  "scm"
			  (compiler:compiled-code-pathname-type
                           file-types:program)))
    (cf "mit-scheme"))

(load "mit-scheme")

(for-each cf-conditionally
	  '(
	    "infix-parser"
            "parser-utils"
	    "parser-tokens"
	    "tokenizer"
	    "structure"
	    "parse-algebraic-expressions"
	    "rpn-to-lisp"
	    ))