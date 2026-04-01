                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define *opaque-procedure-table* '())

(define-optionals* (make-opaque name (function-type scmutils:default-object))
  (if (default-object? function-type)
      (set! function-type (default-function-type 1)))
  (cond ((assq name *opaque-procedure-table*)
	 =>
	 (lambda (entry)
	   (let ((value (environment-lookup generic-environment name)))
	     (if (and (not (literal-function? value))
		      (or (not (eq? value (cadr entry)))
			  (not (simple:equal? function-type (caddr entry)))))
		 (set-car! (cdr entry) value)
		 (set-car! (cddr entry) function-type)))))
	((environment-bound? generic-environment name)
	 (set! *opaque-procedure-table*
	       (cons (list name
			   (environment-lookup generic-environment name)
			   function-type)
		     *opaque-procedure-table*)))
	(else (error "Cannot find procedure to opaqify" name)))
  (environment-define generic-environment
		      name
		      (literal-function name function-type))
  (environment-define numerical-environment
		      name
		      (cadr (assq name *opaque-procedure-table*)))
  name)

(define (make-transparent name)
  (cond ((assq name *opaque-procedure-table*)
	 =>
	 (lambda (entry)
	   (environment-assign! generic-environment name (cadr entry))))
	(else 'done)))
	 
(define (compile-opaque name)
  (cond ((assq name *opaque-procedure-table*)
	 =>
	 (lambda (entry)
	   (let ((procedure (cadr entry))
		 (function-type (caddr entry)))
	     ;; Must use function type
	     (let ((arity (procedure-arity-range procedure)))
	       (if (not (eq? (car arity) (cdr arity)))
		   (error "I don't know how to compile this kind of procedure"
			  name))
	       (let ((cproc
		      (lambda->numerical-procedure
		       (lambdafy (car arity)
			 (lambda names
			   (g:simplify (apply procedure names)))))))
		 (environment-assign! numerical-environment name cproc))))))
	(else (error "No opaque definition for procedure" name))))

  
                   

                                                   
                                                                     
                                                                    
                                  
                                                      
                                                       


                      

                  
                     

        
                                                      

                                       
                                

                        
                         
                  
                   
                      

                            
                         
                  
                   
                          

                              

                           
                                                         
                                                                  
         

                                                              
                                         
                                                      

                           
                                                         
                                                               

                         
                     

                           
                                                         
                                                                  
  

  
                                            
                        

                                          

                     

        
                                                          

                                       
                                 

                       
                         
                  
                   
                        

                            
                         
                  
                   
                          

                              

                           
                                                        
                                                                  
  

  
                                   

                       
                         
                  
                   
               

                 
                 

                           
                                                        
                                                                  
                                                                

                       
                         
                  
                   
               

                 
                       
                        

                     

                           
                                                        
                                                                     
                              
                                                                                    
                              
                                                
                                                               

                                                         
                                                        

                                                     
           
                           
                                      
                                          

                    
                
          
                                                                      

                       
                                                            
                                          
              

           

                               
                      
                     
                 
                                                                
                  

                              
            
                             
                                       

                  
                               
                    
                        
             
                                                         
                   

                       
  

  
                                                            
                                                                   

                      
                         
                  
                   
                       
                
                 
                  
           
             
                

                 
                       

                                                    

                     

              
                         
                
         
   
   

                                                     
         
                
         
                   
                                                               
                                                               
                                                               
                                                                
                                        
  

  
                                       

                   
                   
                              
                           
                                                                        
               
                                                    
        
                     
                                                     
                                           
                                       
                                                    
                                           
                                 
                                               
                                  
                        
                               
                      
         



    
                      
                      
                                 
            
      

  

  

                      
                         
                  
                   
                       
                
                 
                  
              
                   
           
             
                   

                      
                         

                 
                      
                       
           
                     
                        
           
                     
                        

              
                         
                
         
   
   




       
                    
                                       
                                           

                                         

                                       
                            
                         

                                               
                         
                                 

              
                         
                
         
   
   
                    
                                                 
                                                     
                                           
                                                   
                           




                       

              
                         
                
         
   
   
       
                    
                                       
                                           

  
