                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Almost right... Make patterns recursive...

(define-syntax let&
  (rsc-macro-transformer
   (lambda (form defn-env)
     (define (make-let&-match pattern access-chain source)
       (apply append
	      (map (lambda (v i)
		     (cond ((eq? v '_) '())
			   ((symbol? v)
			    (list `(,v (ref ,source ,@access-chain ,i))))
			   ((list? v)
			    (make-let&-match v (append access-chain (list i)) source))
			   (else (error "Ill-structured LET&" form))))
		   pattern (iota (length pattern)))))
     (if (list? (cadr form))
	 (let ((extends (filter (lambda (b) (list? (car b))) (cadr form))))
	   (if (null? extends)
	       `(let ,@(cdr form))
	       (let ((gens (map (lambda (x) (generate-uninterned-symbol)) extends)))
		 (let ((newbindings
			(let loop ((bindings (cadr form)) (gens gens))
			  (if (null? bindings)
			      '()
			      (let ((b (car bindings)))
				(cond ((symbol? (car b))
				       (cons b (loop (cdr bindings) gens)))
				      ((list? (car b))
				       (append (make-let&-match (car b) '() (car gens))
					       (loop (cdr bindings) (cdr gens))))
				      (else (error "Ill-structured LET&" form))))))))
		   `(let ,(map (lambda (gen extend)
				 `(,gen ,(cadr extend)))
			       gens extends)
		      (let ,newbindings
			  ,@(cddr form)))))))
	 (error "Cannot make named LET&, sorry..." form)))))

  
   
          
         
                          
                              
                  
    

   
          
         
                                      
                              
                 
                                                      
       

   
          
         
                                                  
                              
                            
             
                                  
                                  
       
       

                                         
   
          
         
                                                    
                              
                            
             
                                  
                                  
       
       
  

  
                      

                       
                             
                        
                

      
                     
                 
                      
                                                                
                                              

                                
                                                   
    
  
                              
                                           
  

  
