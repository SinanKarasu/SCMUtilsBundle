                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Graphs
;;; For quick-and-dirty graphs of functions use MAKE-FUNCTION-GRAPH. 
;;; For anything more complex, use MAKE-PARAMETRIC-GRAPH (next page).

(define-optionals* (make-function-graph pspec f xlo xhi (n scmutils:default-object))
  (let* ((plotter (if (pair? pspec) (car pspec) pspec))
	 (trace-number (if (pair? pspec) (cdr pspec) 0))
	 (n (if (default-object? n) (plotter 'HORIZONTAL-RESOLUTION) n)))
    (let ((dx (/ (- xhi xlo) n)))
      (let lp ((i 0))
	(if (= i n)
	    'done
	    (let ((x (+ xlo (* i dx))))
	      (plotter 'PLOT-A-POINT x (f x) trace-number)
	      (lp (+ i 1))))))))
	          
  
                         

                               

              
                                                      

           

                                      

                
                                                         

           

                       
                        

           

                   
  

;;; Here each call to F is expected to yield a scheme vector of values.
;;;  The trace specification maps a horizontal and a vertical for each 
;;;  trace to two vector indices.  Each spec is a pair of the two indices
;;;  the CAR is the vector index mapped to the horizontal, and the CDR is
;;;  vector index mapped to the vertical.  One can skip a trace by placing 
;;;  a #f in that position.

(define-optionals* (make-parametric-graph plotter f tlo thi trace-specs (n scmutils:default-object))
  (plotter (- (length trace-specs) 1))
  (let* ((n (if (default-object? n) (plotter 'HORIZONTAL-RESOLUTION) n))
	 (dt (/ (- thi tlo) n))
	 (the-plotters
	  (let sloop ((specs trace-specs) (trace-number 0))
	    (if (null? specs)
		'()
		(cons (plotter 'FAST-POINT-PLOTTER trace-number)
		      (sloop (cdr specs) (+ trace-number 1)))))))
    (let lp ((i 0))
      (if (= i n)
	  'done
	  (let ((t (+ tlo (* i dt))))
	    (let ((v (f t)))
	      (let sloop ((specs trace-specs) (plotters the-plotters))
		(if (null? specs)
		    'done
		    (let ((trace-spec (car specs)))
		      (if trace-spec
			  ((car plotters)
			   (vector-ref v (car trace-spec))
			   (vector-ref v (cdr trace-spec))))
		      (sloop (cdr specs) (cdr plotters))))))
	    (lp (+ i 1)))))))

  
                         

                        
                                                
                
                  
             

                
                                                                      

           

                
                                                      

           
                    

                                     
                                     
                                     
                                     

           

                             
                                                      

                   
  

  
                         

                          

                       
                        
                                              
                
                    

                    

              
                        
                                              
                
                    

                

           

                   
  
