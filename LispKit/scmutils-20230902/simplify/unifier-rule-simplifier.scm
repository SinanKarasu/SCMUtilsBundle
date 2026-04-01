                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;         Match and Substitution Language Interpreter

;; [scmutils-lispkit] stripped MIT declare form

;;;   This is a descendent of the infamous 6.001 rule interpreter,
;;; originally written by GJS for a lecture in the faculty course held
;;; at MIT in the summer of 1983, and subsequently used and tweaked
;;; from time to time.  This subsystem has been a serious pain in the
;;; ass, because of its expressive limitations, but I have not had the
;;; guts to seriously improve it since its first appearance. -- GJS

;;; Experiment of 1 May 2016 -- GJS

;;; "Call-by-value", as per Alan Bundy.

(define (rule-simplifier the-rules)
  (define (simplify-expression expression)
    (if (pair? expression)
	(let ((ssubs (map simplify-expression expression)))
	  (let ((result (try-rules ssubs the-rules)))
	    (if result
		(simplify-expression result)
		ssubs)))
	expression))
  (rule-memoize simplify-expression))


(define (try-rules expression the-rules)
  (define (scan rules)
    (if (null? rules)
	#f
	(or ((car rules) expression)
	    (scan (cdr rules)))))
  (scan the-rules))


;;;;  Rule applicator, using unifier matcher.

(define (rule:make pattern-expression consequent)
  (define (the-rule test-expression)
    (unify:internal pattern-expression
                    test-expression
                    '()
                    (lambda (dictionary)
                      (apply consequent
                             (map unify:content
                                  dictionary)))))
  the-rule)

  
                                      
                                                           

                                   
                                        
                 
                           
                               
                                       
                         
                     
                            
                  
              
                        
          
                       
                           
                 
                               
            
                                          
                          
                                                 
             
                         
                              
           
                                       
             
                                     
  
