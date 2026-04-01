                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(environment-define system-global-environment 'SO3-environment
  (extend-top-level-environment
   (access generic-environment scmutils-base-environment)))

(with-working-directory-pathname (directory-pathname (current-load-pathname))
  (lambda () 
    (load "coord" scmutils-base-environment)
    (load "dgutils" generic-environment)

    (load "indexed" generic-environment)

    (load "manifold" generic-environment)
    (load "vector-fields" generic-environment)
    (load "form-fields" generic-environment)
    (load "basis" generic-environment)

    (load "wedge" generic-environment)
    (load "exterior-derivative" generic-environment)
    (load "Lie" generic-environment)
    (load "interior-product" generic-environment)
    (load "ode" generic-environment)

    (load "maps" generic-environment)

    (load "covariant-derivative" generic-environment)
    (load "curvature" generic-environment)
    (load "metric" generic-environment)
    ;; Connection derived from metric
    (load "connection" generic-environment)

    ;; Hodge star depends on metric
    (load "gram-schmidt" generic-environment)
    ;; gram-schmidt runs very slowly!
    (load "hodge-star" generic-environment)

    (load "tensors" generic-environment)

    (load "vector-calculus" generic-environment)

    (load "so3" SO3-environment)

    ;; special relativity
    (load "frame-maker" scmutils-base-environment)
    (load "SR-boost" generic-environment)
    (load "SR-frames" generic-environment)


    ))
