                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; A vector field is an operator that takes a smooth real-valued
;;; function of a manifold and produces a new function on the manifold
;;; which computes the directional derivative of the given function at
;;; each point of the manifold.

(define (vector-field? vop)
  (and (operator? vop)
       (eq? (operator-subtype vop) 'vector-field)))


;;; As with other differential operators such as D, a vector-field
;;; operator multiplies by composition.  Like D it takes the given
;;; function to another function of a point.

(define-optionals* (procedure->vector-field vfp (name scmutils:default-object))
  (if (default-object? name)
      (set! name 'unnamed-vector-field))
  (let ((the-field (make-operator vfp name 'vector-field '(1 . 1))))
    ;; [scmutils-lispkit] stripped MIT declare form
    the-field))


;;; A vector field is specified by a function that gives components,
;;; as an up tuple, relative to a coordinate system, for each point,
;;; specified in the given coordinate system.

(define vector-field-procedure (lambda (components coordinate-system) (lambda (f)
  (compose (* (D (compose f (coordinate-system '->point)))
	      components)
	   (coordinate-system '->coords)))))

;; (define (components->vector-field components coordinate-system #!optional name)
;;   (if (default-object? name) (set! name `(vector-field ,components)))
;;   (procedure->vector-field
;;    (vector-field-procedure components coordinate-system)
;;    name))


;;; Sam Ritchie (Nov 2021) noticed that introducing heavy memoization here
;;; speeds things up!  See end of general/memoize.scm for this hack.

(define-optionals* (components->vector-field components coordinate-system (name scmutils:default-object))
  (if (default-object? name) (set! name `(vector-field ,components)))
  (let ((vfp (vector-field-procedure components coordinate-system)))
    (procedure->vector-field (samritchie-memoizer vfp) name)))


;;; We can extract the components function for a vector field, given a
;;; coordinate system.

(define vector-field->components (lambda (vf coordinate-system) (lambda (coords)
  (assert (vector-field? vf) "Bad vector field: vector-field->components")
  ((vf (coordinate-system '->coords)) 
   ((coordinate-system '->point) coords)))))

(define (vf:zero f)
  ;;(assert (manifold-function? f))
  zero-manifold-function)

(define (vf:zero-like op)
  (assert (vector-field? op) "vf:zero-like")
  (make-op vf:zero
	   'vf:zero
	   (operator-subtype op)
	   (operator-arity op)
	   (operator-optionals op)))

(assign-operation 'zero-like vf:zero-like vector-field?)


(define (vf:zero? vf)
  (assert (vector-field? vf) "vf:zero?")
  (eq? (operator-procedure vf) vf:zero))

(assign-operation 'zero? vf:zero? vector-field?)


;;; It is often useful to construct a literal vector field

(define (literal-vector-field name coordinate-system)
  (let ((n (coordinate-system 'dimension)))
    (let ((function-signature
	   (if (fix:= n 1) (-> Real Real) (-> (UP* Real n) Real))))
      (let ((components
	     (s:generate n 'up (lambda (i)
				 (literal-function (string->symbol
						    (string-append
						     (symbol->string name)
						     "^"
						     (number->string i)))
						   function-signature)))))
	(components->vector-field components coordinate-system name)))))

;;; For any coordinate system we can make a coordinate basis.

(define coordinate-basis-vector-field-procedure (lambda (coordinate-system . i) (lambda (f)
  (compose ((apply partial i) (compose f (coordinate-system '->point)))
	   (coordinate-system '->coords)))))

;; (define (coordinate-basis-vector-field coordinate-system name . i)
;;   (procedure->vector-field
;;    (apply coordinate-basis-vector-field-procedure coordinate-system i)
;;    name))

;;; Sam Ritchie (Nov 2021) noticed that introducing heavy memoization here
;;; speeds things up!

(define (coordinate-basis-vector-field coordinate-system name . i)
  (let ((vfp
         (apply coordinate-basis-vector-field-procedure
                coordinate-system i)))
    (procedure->vector-field (samritchie-memoizer vfp) name)))

  
                                                           
                        
                                        
                     
                
           
                                    
  

(define (coordinate-system->vector-basis coordinate-system)
  (coordinate-system 'coordinate-basis-vector-fields))

  
                 

                                                                         
                                                       
                                   
  

;;; Given a vector basis, can make a vector field as a linear
;;; combination.  This is for any basis, not just a coordinate basis.
;;; The components are evaluated at the point, not the coordinates.

(define (basis-components->vector-field components vector-basis)
  (procedure->vector-field
   (lambda (f)
     (lambda (point)
       (* ((vector-basis f) point)
	  (components point))))
   `(+ ,@(map (lambda (component basis-element)
		`(* ,(diffop-name component)
		    ,(diffop-name basis-element)))
	      (s:fringe components)
	      (s:fringe vector-basis)))))


;;; And the inverse

(define (vector-field->basis-components v dual-basis)
  (s:map/r (lambda (w) (w v)) dual-basis))


  
                                                           

                                                                            
                             
                         

                                              

                                                                
                              
  

  
                                           

                                                      
                                         
          
                                                       
  
  

  
                                                    

                                          

                                                 

                                                               
          
 
  

                                      
          
                                  
  

                            
          
           
  
  

  
                                                         

                                                   

                                                 

                                                                   

                                                          
          
                                                                       
                                                                    
        
  
                                                        


                           
                                          
          
                 
  
                                               

                       
                                          
          
                                          
                                          
      
  
                

                          
                                          
          
          
  
                

                                                        
              
                                     
                 
                    

        
                                                             

                                                          
          
   
                                                  
                                                          
                                                  
                                                       
     
  
                              
  

  
                                             
                        
          
          
  

                                             
                            
          
          
  

                                            
                     
          
                               
  

                                            
                  
          
          
  

                                            
                           
          
                                      
  
  

  
                                                       

                                  
                                        
 
             
                   
                                                       
           
   
  
                        
                                        
  
  

;;; However, one can make a coordinate version of a vector field

(define (coordinatize sfv coordsys)
  (define (v f)
    (lambda (x)
      (let ((b
             (compose (sfv (coordsys '->coords))
                      (coordsys '->point))))
        (* ((D f) x) (b x)))))
  (make-operator v))

  
    
                                                           
                                                       
                    
          
                                                          
                                                          
                                                           
  

                                        

                                           


                                               

                                 
                                                               
                            
                             
                   
  
          
          
                            
                            
                            
                             
           
  
  

;;; We can use the coordinatized vector field to build an
;;; evolution along an integral curve.

(define evolution (lambda (order) (lambda (delta-t vector-field) (lambda (manifold-function) (lambda (manifold-point)
  (series:sum
    (((exp (* delta-t vector-field))
      manifold-function)
     manifold-point)
    order))))))

  
                                        

                                           

    
                                                   
                                 
          
                            
                          
                          
         
                           
                          
         
      
  
  