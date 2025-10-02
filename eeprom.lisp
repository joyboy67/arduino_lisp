;;;; Created on 2011-02-28 07:32:33


(defmacro include-eeprom ()
  `(include "<EEPROM.h>" 
            (((eeprom-read)
             integer))
            
            ((eeprom-read |EEPROM.read| t)
             (eeprom-write |EEPROM.write| t))
            )
  )


(defun eeprom-read (loc)
  (declare (type integer loc))
  (declare (ignorable loc))
  )


(defun eeprom-write (loc val)
  (declare (type integer loc val))
  (declare (ignorable loc val))
  )