                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

(define (canonicalize-input-filename filename)
  (->namestring (canonicalize-input-pathname filename)))

(define (canonicalize-input-pathname filename)
  (let ((pathname (->pathname filename)))
    (or (pathname->input-truename pathname)
	(canonicalize-input-pathname
	 (error:file-operation pathname
			       "find"
			       "file"
			       "file does not exist"
			       canonicalize-input-pathname
			       (list filename))))))

(define (pathname->input-truename pathname)
  (let ((pathname (merge-pathnames pathname)))
    (and (eq? true (file-exists? pathname))
	 pathname)))

(define (canonicalize-output-filename filename)
  (->namestring (canonicalize-output-pathname filename)))

(define (canonicalize-output-pathname filename)
  (pathname->output-truename (->pathname filename)))

(define (pathname->output-truename pathname)
  (merge-pathnames pathname))

(define (canonicalize-overwrite-filename filename)
  (->namestring (canonicalize-overwrite-pathname filename)))

(define (canonicalize-overwrite-pathname filename)
  (pathname->overwrite-truename (->pathname filename)))

(define (pathname->overwrite-truename pathname)
  (merge-pathnames pathname))

(define (pathname-components pathname receiver)
  (receiver (pathname-host pathname)
	    (pathname-device pathname)
	    (pathname-directory pathname)
	    (pathname-name pathname)
	    (pathname-type pathname)
	    (pathname-version pathname)))

(define (pathname-relative? pathname pathname*)
  (let ((diff (enough-pathname pathname pathname*)))
    (and (not (equal? (pathname-directory pathname) (pathname-directory diff)))
	 (make-pathname (pathname-host diff)
			(pathname-device diff)
			(pathname-directory diff)
			(pathname-name pathname)
			(pathname-type pathname)
			(pathname-version pathname)))))

(define home-directory-pathname user-homedir-pathname)
(define init-file-truename init-file-pathname)
(define pathname->absolute-pathname merge-pathnames)
(define pathname->string ->namestring)
(define pathname-directory-path directory-pathname)
(define pathname-directory-string directory-namestring)
(define pathname-name-path file-pathname)
(define pathname-name-string file-namestring)
(define string->pathname ->pathname)