                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; The following order incrementer was mentioned in a lecture by
;;;  William Kahan on 16 October 1993 at the Fields Institute in
;;;  Waterloo, Canada.  He claimed that this made any reflexive 
;;;  integration method into a higher order reflexive method.



(define (ordinc:aa-baa alpha beta)
  (lambda (oldmethod)
    (define (newmethod . args)
      (let ((oldmap (apply oldmethod args)))
	(define (newmap state)
	  (define (newstep h succeed fail)
	    (let ((ah (* alpha h)))
	      ((oldmap state)
	       ah
	       (lambda (state1 n1)
		 ((oldmap state1)
		  ah
		  (lambda (state2 n2)
		    ((oldmap state2)
		     (* -1 beta h)
		     (lambda (state3 n3)
		       ((oldmap state3)
			ah
			(lambda (state4 n4)
			  ((oldmap state4)
			   ah
			   (lambda (state5 n5)
			     (succeed state5
				      (+ n1 n2 n3 n4 n5)))
			   fail))
			fail))
		     fail))
		  fail))
	       fail)))
	  newstep)
	newmap))
    newmethod))

(define ordinc/kahan
  ;; (assert (= (- (* 4 a) b) 1))
  ;; (assert (= (- (* 4 (expt a 3)) (expt b 3)) 0))
  (ordinc:aa-baa (/ 1 (- 4 (expt 4 1/3)))
		 (/ (expt 4 1/3) (- 4 (expt 4 1/3)))))


  
                

                   
                                                      
                             
                        
                                
                         
                                     
                                      
                               
                                      
                                
                       
          
          
                    
                             
                            
                     
     
                     
                    
                     
                     
                     
                     
                     
                    
                                                      

                   
                                                                     
                             
                        
                                
                         
                                     
                                      
                               
                                      
                                
                       
          
          
                    
                             
                            
                     
     
                    
                    
                                                      

                                                                
                            
                                                
                                                             

                   
                                                      
                           
                               
                                      
                                      
                               
                                      
                                
                       
          
          
                    
                             
                            
                     
     
                     
                     
                    
                      
                     
                     
                   
                                                           


                   
                                                                     
                           
                               
                                      
                                      
                               
                                      
                                
                       
          
          
                    
                             
                            
                     
     
                     
                     
                     
                     
                     
                    
                     
                     
                    
                     
                     
                    
                     
                     
                     
                    
                     
                     
                    
                    
                    
                    
                    
                     
                                                     


                    
                           
                                                             
                          
                                    

                   
                                               
                           
                              
                                      
                               
                                      
                                
                       
          
          
                    
                             
                            
                     
     
                     
                     
                     
                     
                     
                     
                     
                     
                     
                     
                    
                     
                     
                     
                     
                    
                     
                    
                    
                     
                     
                     
                    
                     
                     
                     
                    
                   
                     
                    
                    
                     
                     
                    
                    
                     
                    
                                                          




  