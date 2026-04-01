                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

(define (cf-conditionally filename)
  (sf-conditionally filename)
  (if (not (file-processed? filename "bin"
			    (compiler:compiled-code-pathname-type
                             file-types:program)))
      (compile-bin-file filename)))

(define scheme-version-12? 
  (substring? "12."
              (get-subsystem-identification-string "Release")))

(define (start-canonicalizing-symbols!)
  (if (environment-bound? system-global-environment
			  '*parser-canonicalize-symbols?*)
      (if scheme-version-12?
	  (param:reader-fold-case? #t)
	  (set! *parser-canonicalize-symbols?* #t))))

(define (stop-canonicalizing-symbols!)
  (if (environment-bound? system-global-environment
			  '*parser-canonicalize-symbols?*)
      (if scheme-version-12?
	  (param:reader-fold-case? #f)
	  (set! *parser-canonicalize-symbols?* #f))))

(define start-preserving-case! stop-canonicalizing-symbols!)

(define stop-preserving-case! start-canonicalizing-symbols!)

(define (with-case-preserved thunk)
  (if scheme-version-12?
      (let ((old-value (param:reader-fold-case?)))
        (dynamic-wind
            (lambda () (param:reader-fold-case? #f))
            thunk
            (lambda () (param:reader-fold-case? old-value))))
      (fluid-let ((*parser-canonicalize-symbols?* #f))
	(thunk))))

(define (with-symbols-canonicalized thunk)
  (if scheme-version-12?
      (let ((old-value (param:reader-fold-case?)))
        (dynamic-wind
            (lambda () (param:reader-fold-case? #t))
            thunk
            (lambda () (param:reader-fold-case? old-value))))
      (fluid-let ((*parser-canonicalize-symbols?* #t))
	(thunk))))

(define (self-relatively thunk)
  (let ((place (ignore-errors current-load-pathname)))
    (if (pathname? place)
	(with-working-directory-pathname
	 (directory-namestring place)
	 thunk)
	(thunk))))

(define (load-relative filename)
  (self-relatively (lambda () (load filename))))
