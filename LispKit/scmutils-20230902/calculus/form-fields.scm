                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; 1Form fields

;;; A form-field of rank n is an operator that takes n vector fields
;;; to a real-valued function on the manifold.  A 1form field takes a
;;; single vector field.

(define (form-field? fop)
  (and (operator? fop)
       (eq? (operator-subtype fop) wedge)))

(define (|1form-field?| fop)
  (and (form-field? fop) (= (get-rank fop) 1)))

;;; 1form fields multiply by wedge.  
;;;   (See wedge.scm for definition of get-rank.)

(define-optionals* (procedure->1form-field fp (name scmutils:default-object))
  (if (default-object? name)
      (set! name 'unnamed-1form-field))
  (let ((the-field (make-operator fp name wedge '(1 . 1))))
    ;; [scmutils-lispkit] stripped MIT declare form
    the-field))

;;; Dummy... forward reference so I can define dx, dy before wedge.
(define (wedge f1 f2)
  (error "Wedge not yet defined"))

(define (ff:zero vf)
  (assert (vector-field? vf))
  zero-manifold-function)

(define (ff:zero-like op)
  (assert (form-field? op) "ff:zero-like")
  (make-op ff:zero
	   'ff:zero
	   (operator-subtype op)
	   (operator-arity op)
	   (operator-optionals op)))

(assign-operation 'zero-like ff:zero-like form-field?)


(define (ff:zero? ff)
  (assert (form-field? ff) "ff:zero?")
  (eq? (operator-procedure ff) ff:zero))

(assign-operation 'zero? ff:zero? form-field?)


;;; A 1form is specified by a function that gives components, in a
;;; down tuple, relative to a coordinate system.

(define |1form-field-procedure| (lambda (components coordinate-system) (lambda (vf)
  (define (internal vf)
    (assert (vector-field? vf))
    (compose (* components
		(vector-field->components vf coordinate-system))
	     (coordinate-system '->coords)))
  (s:map/r internal vf))))


(define-optionals* (components->1form-field components coordinate-system (name scmutils:default-object))
  (if (default-object? name) (set! name `(|1form-field| ,components)))
  (procedure->1form-field
   (|1form-field-procedure| components coordinate-system)
   name))


;;; We can extract the components function for a form, given a
;;; coordinate system.

(define (|1form-field->components| form coordinate-system)
  (assert (form-field? form) "Bad form field: 1form-field->components")
  (let ((X (coordinate-system->vector-basis coordinate-system)))
    (compose (form X) (coordinate-system '->point))))


;;; It is often useful to construct a 1form field

(define (literal-1form-field name coordinate-system)
  (let ((n (coordinate-system 'dimension)))
    (let ((function-signature
	   (if (fix:= n 1) (-> Real Real) (-> (UP* Real n) Real))))
      (let ((components
	     (s:generate n 'down
			 (lambda (i)
			   (literal-function (string->symbol
					      (string-append
					       (symbol->string name)
					       "_"
					       (number->string i)))
					     function-signature)))))
	(components->1form-field components coordinate-system name)))))

;;; To get the elements of a coordinate basis for the 1-form fields

(define coordinate-basis-1form-field-procedure (lambda (coordinate-system . i) (lambda (vf)
  (define (internal vf)
    (assert (vector-field? vf)
	    "Bad vector field: coordinate-basis-1form-field")
    (vf (compose (apply component i) (coordinate-system '->coords))))
  (s:map/r internal vf))))


;; (define (coordinate-basis-1form-field coordinate-system name . i)
;;   (procedure->1form-field
;;    (apply coordinate-basis-1form-field-procedure coordinate-system i)
;;    name))

;;; Sam Ritchie speedup hack Nov 2021
;;; see general/memoize.scm

(define (coordinate-basis-1form-field coordinate-system name . i)
  (let ((ofp
         (apply coordinate-basis-1form-field-procedure
                coordinate-system
                i)))
    (procedure->1form-field (samritchie-memoizer ofp) name)))

  
                                                          
                        
                                       
                     
                
           
                                      
  

(define (coordinate-system->1form-basis coordinate-system)
  (coordinate-system 'coordinate-basis-1form-fields))


  
                                                                         
                                     
  

;;; Given component functions defined on manifold points and a 1-form
;;; basis, to produce the 1-form field as a linear combination.

(define (basis-components->1form-field components |1form-basis|)
  (procedure->1form-field
   (lambda (v)
     (* components (|1form-basis| v)))))

(define (|1form-field->basis-components| w vector-basis)
  (s:map/r w vector-basis))



;;; This is one of the two incompatible definitions of "differential".
;;; This differential is a special case of exterior derivative.
;;; The other one appears in maps.scm.

(define (function->1form-field f)
  (define (internal v)
    (assert (vector-field? v))
    (lambda (m) ((v f) m)))
  (assert (function? f))
  (procedure->1form-field
   (lambda (v) (s:map/r internal v))
   `(d ,(diffop-name f))))

(define differential-of-function function->1form-field)

  
                                           

                                                 

               
                          
                                                    
                                             
                                              
            

                      
                           
                                                  
                                                  
                                                   
            

                                   
          
                                            
                                            
                                             
  

                                                                  
          
                                                               
  

                                                 

                                                                     
          
     
                                                                         
                                                                          
                                                                               
                                                                             
                                                      
  

  

  
                                                 
                                                    

              
        

              
        

                                                             
          
                                               
                                               
        
  

                                                                 
          
                                               
                                        
        
  

                                                                            
          
                           
                           
                                     
                                   
  

    
                                                    
                                       
                
               
                                   
      
          
                           
                           
                                     
                                   
  



                                                    

                                          


                                 
          
         
  

                       
          
  
  

                                 
          
 
  

                       
          
  
  

                       
          
                                  
  

                                                 
          
        
  

                                                          
          
 
  

                                                              
          
 
  

                                                              
          
 
  

                                                                  
          
 
  
  
