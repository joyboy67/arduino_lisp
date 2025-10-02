;;;; Created on 2010-12-09 08:15:31


(in-package :arduino-lisp)



(defconstant low 0)
(defconstant high 255)
(defconstant output 'OUTPUT)
(defconstant input 'INPUT)


(defun pinMode (pin mode)
  (declare (type number pin))
  (declare (ignorable pin))
           
  (unless (or (eq mode input)
              (eq mode output))
    (error "pinMode mode: ~A must be INPUT or OUTPUT" mode))
  )


(defun digitalWrite (pin mode)
  (declare (type number pin))
  (declare (ignorable pin))
           
  (unless (or (eq mode low)
              (eq mode high))
    (error "pinMode mode: ~A must be INPUT or OUTPUT" mode))
  )


(defun delay (millis)
  (declare (type number millis))
  (declare (ignorable millis))
  )


(defun Serial-begin (speed)
  (declare (type number speed))
  (declare (ignorable speed))
  )

  
(defun Serial-end ()

  )


(defun Serial-read ()
0
  )


(defun Serial-peek ()
0
  )


(defun Serial-flush ()

  )


(defgeneric Serial-write (val &optional x)
  )


(defmethod Serial-write ((val integer) &optional x)
  (declare (ignorable val))
  (when x 
    (error "Serial-write"))
  )


(defmethod Serial-write ((val string) &optional x)
  (declare (ignorable val))
    (when x 
    (error "Serial-write"))
  )


(defmethod Serial-write (val &optional x)
  (when x 
    (error "Serial-write"))
  (error "Serial-write val: ~A must be an integer or string." val)
  )
  

(defmethod Serial-write ((buf array) &optional val)
  (declare (ignorable val))
  )
 

(defun Serial-print (val &optional type)
  (unless (or (numberp val)
              (characterp val)
              (stringp val))
    (error "Serial-print val: ~A wrong type." val))
  
  (when type
    (unless (or (eq 'byte type)
                (eq 'bin type)
                (eq 'oct type)
                (eq 'dec type)
                (eq 'hex type)
                (integerp type))
      (error "Serial-print val: ~A wrong type." val))) 
  )


(defun Serial-println (val &optional type)
  (unless (or (numberp val)
              (characterp val)
              (stringp val))
    (error "Serial-print val: ~A wrong type." val))
  
  (when type
    (unless (or (eq 'byte type)
                (eq 'bin type)
                (eq 'oct type)
                (eq 'dec type)
                (eq 'hex type)
                (integerp type))
      (error "Serial-print val: ~A wrong type." val))) 
  )


(defun Serial-available ()
  0
  )


(defun analogReference (type)
  (unless (or (eq 'DEFAULT type)
              (eq 'INTERNAL type)
              (eq 'INTERNAL1V1 type)
              (eq 'INTERNAL2V56 type)
              (eq 'EXTERNAL type))
    (error "analogReference type ~A wrong type." type))
  )


(defun analogWrite (pin val)
  (declare (type number pin))
  (declare (ignorable pin val))
  )
  

(defun analogRead (pin)
  (declare (type number pin))
  (declare (ignorable pin))
  0
  )


(defun millis ()
  (* 10 (get-internal-real-time))
  )

(defun micros ()
  (* 10 (get-internal-real-time))
  )


(defun delayMicroseconds (us)
  (declare (type number us))
  (declare (ignorable us))
  )


(defgeneric tone (pin frequency &optional duration)
  )


(defmethod tone ((pin number) (frequency number) &optional duration)
  (declare (ignorable pin frequency duration))
  (when duration
    (unless (numberp duration)
      (error "tone duration: ~A wrong type." duration)))
  )


(defun noTone (pin)
  (declare (type number pin))
  (declare (ignorable pin))
  )


(defun shiftOut (dataPin clockPin bitOrder value)
  (declare (type number dataPin clockPin bitOrder value))
  (declare (ignorable dataPin clockPin bitOrder value))
  )


(defgeneric pulseIn (pin value &optional timeout)
  )


(defmethod pulseIn ((pin number) (value number) &optional timeout)
  (declare (type number pin value))
  (declare (ignorable pin value))
  (when timeout
    (unless (numberp timeout)
      (error "pulseIn timeout: ~A wrong type." timeout)))
  )


(defun attachInterrupt (interrupt function mode)
  (declare (type number interrupt))
  (declare (type function function))
  (declare (ignorable interrupt function))
  (unless (or (eq 'LOW mode)
              (eq 'CHANGE mode)
              (eq 'RISING mode)
              (eq 'FALLING mode)  
              (error "attachInterrupt mode: ~A wrong type." mode)))
  )


(defun detachInterrupt (interrupt)
  (declare (type number interrupt))
  (unless (or (eq 0 interrupt)
              (eq 1 interrupt)))
  (error "detachInterrupt interrupt: ~A wrong type." interrupt)
  )


(defun constrain (x a b)
  (declare (type number x a b))
  (declare (ignorable x a b))
  0
  )


(defun a-map (value fromLow fromHigh toLow toHigh)
  (declare (type number value fromLow fromHigh toLow toHigh))
  (declare (ignorable value fromLow fromHigh toLow toHigh))
  0
  )


(defun pow (base exponent)
  (declare (type number base exponent))
  (declare (ignorable base exponent))
  0.0
  )






