                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Scmutils top-level loader

(load-option 'synchronous-subprocess)
(load-option 'edwin)
(load-option 'x11-screen)

(set! load-debugging-info-on-demand? #t)

(ge user-initial-environment)

(add-subsystem-identification! "ScmUtils" '("Mechanics" "Spring 2023"))

(define scmutils-base-environment user-initial-environment)

(environment-define scmutils-base-environment
		    '*environment*
		    'scmutils-base-environment)

(load "general/comutils" scmutils-base-environment)


;;; Patch to bypass new equal? that slows everything down
;;; (load "equal-11" scmutils-base-environment)


(start-canonicalizing-symbols!)


(environment-define scmutils-base-environment
		    'derivative-symbol
		    (string->symbol "D"))

(define (in-scmutils-directory relative-path thunk)
  (with-working-directory-pathname
      (merge-pathnames (pathname-as-directory relative-path)
		       (directory-pathname (current-load-pathname)))
    thunk))

;;; (load-option 'hash-table)
(load-option 'synchronous-subprocess)
;(load-option 'x11)
(load-option 'edwin)

(in-scmutils-directory "./general"
		       (lambda ()
			 (load "load" scmutils-base-environment)))
(in-scmutils-directory "./kernel"
		       (lambda ()
			 (load "load" scmutils-base-environment)))

;;; kernel/genenv.scm defines the generic environment
(environment-define system-global-environment 'generic-environment
		    (access generic-environment scmutils-base-environment))

(environment-define system-global-environment 'user-generic-environment
		    (extend-top-level-environment
		     (access generic-environment scmutils-base-environment)))

(environment-define user-generic-environment
		    '*environment*
		    'user-generic-environment)

(in-scmutils-directory "./simplify"
		       (lambda ()
			 (load "load" scmutils-base-environment)))

(environment-define system-global-environment
		    'symbolic-environment
		    (access symbolic-environment scmutils-base-environment))

(environment-define system-global-environment
		    'rule-environment
		    (access rule-environment scmutils-base-environment))

(define symbolic-operators
  (hash-table/key-list symbolic-operator-table))

(in-scmutils-directory "./display"
		       (lambda ()
			 (load "load" scmutils-base-environment)))

(in-scmutils-directory "./enclose"
		       (lambda ()
			 (load "load" scmutils-base-environment)))
(in-scmutils-directory "./numerics"
		       (lambda ()
			 (load "load" scmutils-base-environment)))
(in-scmutils-directory "./poly"
		       (lambda ()
			 (load "load" scmutils-base-environment)))


(start-preserving-case!)

(in-scmutils-directory "./kernel"
		       (lambda ()
			 (load "litfun" scmutils-base-environment)))

(in-scmutils-directory "./solve"
                       (lambda ()
			 (load "load" scmutils-base-environment)))

(in-scmutils-directory "./units"
		       (lambda ()
			 (load "load" scmutils-base-environment)))      

(in-scmutils-directory "./mechanics"
		       (lambda ()
			 (load "load" scmutils-base-environment)))

(in-scmutils-directory "./calculus"
		       (lambda ()
			 (load "load" scmutils-base-environment)))

;;; Should be a place to put useful stuff like this.
(define (Sigma a b proc)
  (g:sigma proc a b))

(in-scmutils-directory "./general"
		       (lambda ()
			 (load "let-macro"
			       user-generic-environment)))

;;; To fix the problem that students cannot change find-path.

(in-scmutils-directory "./mechanics"
		       (lambda ()
			 (load "find-path-patch"
			       user-generic-environment)))

  
                                     

                          
                   
                 
                                     

  

(start-scmutils-print)
(init-amb)
(ge user-generic-environment)
