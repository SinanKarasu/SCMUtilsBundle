                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(load "units"      scmutils-base-environment)
(load "system"     scmutils-base-environment)
(load "with-units" scmutils-base-environment)
(load "SI-units"   scmutils-base-environment)
(load "hms-dms-radians" generic-environment)

(load "convert"    generic-environment)

;;; For display/print
(environment-define scmutils-base-environment
		    'with-si-units->expression
		    (lambda (x)
		      (with-units->expression SI x)))

;;; In mechanics loader (load "constants"   generic-environment)
