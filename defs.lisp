;;;; Created on 2011-01-05 14:45:25


(in-package :arduino-lisp)


(defvar *func-types* nil) ; Used to get type of function.
(defvar *a-statements* nil) ; Used to get the c++ name of arduino functions.


(defun load-a-statements ()
  (dolist (a '(
               (pinMode |pinMode| t)
               (digitalWrite |digitalWrite| t)
               (digitalRead |digitalRead| t)
               (delay |delay| t)
               (Serial-begin |Serial.begin| t)
               (Serial-end |Serial.end|)
               (Serial-read |Serial.read|)
               (Serial-peek |Serial.peek|)
               (Serial-flush |Serial.flush|)
               (Serial-write |Serial.write| t)
               (Serial-print |Serial.print| t)
               (Serial-println |Serial.println| t)
               (Serial-available |Serial.available|)
               (analogReference |analogReference| t)
               (analogWrite |analogWrite| t)
               (analogRead |analogRead| t)
               (millis |millis|)
               (micros |micros|)
               (delayMicroseconds |delayMicroseconds| t)
               (tone |tone| t)
               (noTone |noTone|)
               (shiftOut |shiftout| t)
               (pulseIn |pulseIn| src)
               (attachInterrupt |attachInterrupt| t)
               (detachInterrupt detachInterrupt t)
               (interrupts |interrupts|)
               (noInterrupts |noInterrupts|)
               (min |min| t)
               (max |max| t)
               (abs |abs| t)
               (constrain |constrain| t)
               (a-map |map| t)
               (pow |pow| t)
               (sqrt |sqrt| t)
               (sin |sin| t)
               (cos |cos| t)
               (tan |tan| t)
               (mod |%| t)
               ))
    (push a *a-statements*))
  )


(defparameter *special-forms* ; (form . func-for-form).
  '(
    (let . build-let)
    (let* . build-let)
    (block . build-block )
    (return-from . build-return-from)
    (tagbody . build-tagbody)
    (go . build-go)
    (progn . build-progn)
    (defun . build-defun)
    (setf . build-setf)
    (setq . build-setf)
    (psetq . build-setf)
    (if . build-if)
    (aref . build-aref))
  )


(defun load-func-types ()
  (setf *func-types* 
        `(
          ((+ - / * 1+ 1- a-map digitalRead analogRead serial-read serial-peek Serial-available sizeof constrain bitRead bit
              boole boole-clr boole-set boole-1 boole-2 boole-c1 boole-c2 boole-and boole-ior boole-xor boole-eqv
              boole-nand boole-nor boole-andc1 boole-andc2 boole-orc1 boole-c2 ash integer-length byte-size dpb 
              deposit-field random most-positive-fixnum most-negative-fixnum float numerator denominator floor 
              ceiling truncate round mod rem ffloor fceiling ftruncate fround min max abs
              length)
           integer)
          
          ((pulseIn millis micros)
           unsigned-long)
          
          ((lowByte highByte)
           byte)
          
          ((sin cos tan sinh cosh tanh asin acos atan asinh acosh atanh cis pi 
                sqrt isqrt pow gcd lcm exp expt log signum phase)
           float)
          
          ((= > < >= <= not and or string= string< string> stringp logtest integerp floatp ldb-test)
           bool)))
  )
        

;;;;< ------ Structs ------ >


(defstruct nil-node
  (value nil)
  )


(defstruct t-node
  (value t)
  )


(defstruct (func-call-node (:conc-name node-))
  name ; Used for named types i.e. defun.
  src  ; Node source code.
  )


(defstruct (let-node (:conc-name let-))
  vars ; List of local vars.
  src  ; Node source code.
  )                     
                        

(defstruct (block-node (:conc-name block-))
  name  ; Name of block.
  src  ; Block src.
  )


(defstruct (return-from-node (:conc-name return-from-))
  name ;Return from name.
  results 
  )


(defstruct (tagbody-node (:conc-name tagbody-))
  src  ; Tagbody src.
  )
 

(defstruct (tag-node (:conc-name tag-))
  tag  ; Tag.
  )

   
(defstruct (go-node (:conc-name go-))
  tag  ; Tag to go to.
  )

 
(defstruct (progn-node (:conc-name progn-))
  src
  )


(defstruct (defun-node (:conc-name defun-))
  name  ; Func name.`
  parms ; List of local vars.
  src  ; Node source code.
  ) 


(defstruct (setf-node (:conc-name setf-))
  vars
  values
  )

 
(defstruct (if-node (:conc-name if-))
  condition
  true-src
  false-src
  )


(defstruct (math-node (:conc-name math-))
  func
  args
  )


(defstruct (logic-node (:conc-name logic-))
  func
  args
  )


(defstruct (number-node (:conc-name number-))
  value  ; Value of number.
  )


(defstruct (array-node (:conc-name array-))
  dim ; Dimensions 
  value
  elt-type
  )


(defstruct (aref-node (:conc-name aref-))
  array-name
  index
  )


(defstruct (string-node (:conc-name string-))
  value  ; Value of string.
  )


(defstruct (symb-node (:conc-name symb-))
  lisp-name ; Name of symbol in lisp.
  name  ; Name of symbol in C++.
  value-type ; Type of the value.
  value-sub-type
  (type 'null)  ; Default to no type.
  value ; Value if any.
  )


(defstruct (C++-Class-node (:conc-name C++-Class-))
  name
  )


(defstruct (gen-func-call-node (:conc-name gen-func-))
  name
  class
  src
  )
  

(defun get-func-name (func)
  "Return C++ name of function if any."
  (let ((f-name (rest (assoc func *a-statements*))))
    (if f-name
        (first f-name)
        func))
  )


(defun func-return-type (func)
  (let ((type (some (lambda (f)
                        ;(format t "~A~%" f)
                      (when (member func (first f))
                        (second f)))
                    *func-types*)))
    (if type
        type
        'cons))
  )








