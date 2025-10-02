;;;; Created on 2011-02-10 14:42:37



(defmacro include-servo ()
  `(include "<Servo.h>" 
            (
             ((make-servo)
              (C++-Class |Servo|))
             
             ((servo-attach servo-read servo-readMicroseconds)
              integer)
             
             ((servo-attached)
              bool))
            
            ((servo-attach |attach| t)
             (servo-detach |detach|)
             (servo-write |write|)
             (servo-writeMicroseconds |writeMicroseconds| t)
             (servo-read |read|)
             (servo-readMicroseconds |readMicroseconds|)
             (servo-attached |attached|))
            )
  )


(defstruct (servo (:include C++-Class-node (name '|Servo|)))
  )


(defmethod servo-attach ((servo servo) (pin integer))
  )


(defmethod servo-detach ((servo servo))
  )


(defmethod servo-write ((servo servo) (pin integer))
  )


(defmethod servo-writeMicroseconds  ((servo servo) (pin integer))
  )


(defmethod servo-read ((servo servo))
  )


(defmethod servo-readMicroseconds ((servo servo))
  )


(defmethod servo-attached ((servo servo))
  )


;;;; Test
  

