                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; The following files allow one to compile stuff on the fly.

(load "comcon" scmutils-base-environment)
(load "magic" scmutils-base-environment)

(load "jinx-utils" scmutils-base-environment)
(load "jinx-cselim" scmutils-base-environment)

;; (define cselim text/cselim)
;; (define cselim gjs/cselim)
(define cselim (compose text/cselim gjs/cselim))
;; (define cselim (compose gjs/cselim expand-nary))

(load "enclose" scmutils-base-environment)

(load "opaque" scmutils-base-environment)
