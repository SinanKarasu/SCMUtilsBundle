                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


;;; ../simplify/simplify.scm uses hash-memoize-1arg 
;;;                              in memoize.scm
;;;                        and canonical-copy
;;;                              in hashcons.scm
;;; ./memoize.scm uses weak.scm

(load "equals" scmutils-base-environment)

(load "weak" scmutils-base-environment)
(load "memoize" scmutils-base-environment)
(load "hashcons" scmutils-base-environment)

;;; No one uses this
;(load "canonicalizer" scmutils-base-environment)

;;; ../simplify/pcf-fpf.scm ../simplify/pcf.scm and
;;; ../simplify/sparse-gcd.scm use the following:
(load "resource-limit" scmutils-base-environment)

;;;(environment-assign! scmutils-base-environment '*auditing-memoizers* #f)

;;; Nothing uses ambsch at this time, but will.
;;; ./ambsch.scm uses ./stack-queue
(load "stack-queue" scmutils-base-environment)
(load "ambsch" scmutils-base-environment)

(load "logic-utils" scmutils-base-environment)
(load "list-utils" scmutils-base-environment)
(load "table" scmutils-base-environment)
(load "sets" scmutils-base-environment)
(load "permute" scmutils-base-environment)
(load "line-prefix" scmutils-base-environment)
(load "eq-properties" scmutils-base-environment)

(load "gjs-cselim" scmutils-base-environment)

(load "equation-style-unifier" scmutils-base-environment)

(with-working-directory-pathname "./infix/"
  (lambda () (load "load-parser" scmutils-base-environment)))
