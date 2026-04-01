                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Patches for a running Scheme Mechanics System.

;;; For MACs, to fix problem with pointer coordinates in a running Scheme.
;;; Put the next procedure in a file, say mac-patch.scm, then execute 
;;;  (load "mac-patch" scmutils-base-environment)

(define-optionals* (make-window/X11 width height x y (display scmutils:default-object))
  (if (default-object? display) (set! display #f))
  (let ((window
	 (make-graphics-device 'X 
			       display
			       (x-geometry-string x y width height)
			       true)))
    ;; Prevent this window from receiving the keyboard focus.
    (if (not (string-ci=? "OS X" microcode-id/operating-system-variant))
	(x-graphics/disable-keyboard-focus window))
    ;; Inform the window manager that this window does not do any
    ;; keyboard input.
    (x-graphics/set-input-hint window false)
    ;; OK, now map the window onto the screen.
    (x-graphics/map-window window)
    (x-graphics/flush window)
    window))


;;; To fix pendulum action-angle procedures in a running Scheme.
;;; Put the next two procedures in a file, say pendulum-patch.scm, then execute 
;;;  (load "pendulum-patch" generic-environment)

(define pendulum-oscillating-state-to-aa-state (lambda (alpha beta) (lambda (state)
  (let ((E ((Hpendulum alpha beta) state)))
    (let ((action (pendulum-oscillating-action alpha beta E))
	  (angle ((pendulum-oscillating-phase alpha beta) state)))
      (up (time state) angle action))))))

(define pendulum-circulating-state-to-aa-state (lambda (alpha beta) (lambda (state)
  (let ((E ((Hpendulum alpha beta) state)))
    (let ((action (pendulum-circulating-action alpha beta E))
	  (angle ((pendulum-circulating-phase alpha beta) state)))
      (up (time state) angle action))))))

