;;;; Created on 2010-08-10 13:36:36


(defconstant OUTPUT 'OUTPUT)
(defconstant INPUT 'INPUT)


(defparameter blink ; Working.
  '(
    (defvar LED_Pin 13)
    
    (defun a-setup ()
      (pinMode LED_Pin OUTPUT))
    
    (defun a-loop ()
      (digitalWrite LED_Pin HIGH)
      (delay 1000)
      (digitalWrite LED_Pin LOW)
      (delay 1000)))
  )


(defparameter fading
  '(
    (defvar pin 9)
    
    (defun a-setup ()
      )
    
    (defun a-loop ()
      (do ((fadevalue 0 (+ fadevalue 5)))
          ((> fadevalue 255))
        (analogWrite pin fadeValue)
        (delay 30))
      
      (do ((fadevalue 255 (- fadevalue 5)))
          ((< fadevalue 0))
        (analogWrite pin fadeValue)
        (delay 30))))
  )

(defparameter fading-iter
  '(
    (defvar pin 9)
    
    (defun a-setup ()
      )
    
    (defun a-loop ()
      (iter (for fadevalue from 0 to 255 by 5)
        (analogWrite pin fadeValue)
        (delay 30))
      
      (iter (for fadevalue from 255 to 1 by -5)
        (analogWrite pin fadeValue)
        (delay 30))))
  )
    
    
(defparameter tonePitchFollower 
  '(
    (defun a-setup ()
     (Serial-begin 9600))
    
    (defun a-loop ()
     (let ((sensorReading (analogRead 0))
           (thisPitch 0))
       (Serial-println sensorReading)
       (setf thisPitch (a-map sensorReading 400 1000 100 1000))
       (tone 8 thisPitch 10))))
  )

(defparameter dotimes-test 
  '(
    (defun a-setup ()
     (Serial-begin 9600))
    
    (defun a-loop ()
     (dotimes (x 10) (serial-print x))))
  )

(defparameter do-test
  '(
    (defun a-setup ()
      (do ((i 0 (1+ i)))
          ((> i 9))
        (pinmode (+ i 13) output)))
    
    (defun a-loop ()
      (let ((x 0))
        (digitalwrite 13 x))))
  )


(defparameter analoginoutserial 
  '( 
    (defconstant analogInPin 0) 
    (defconstant analogOutPin 9)
    (defvar sensorValue 0) 
    (defvar outputValue 0)
    
    (defun a-setup ()
    (Serial-begin 9600))
    
    (defun a-loop ()
      (setf sensorValue (analogRead analogInPin))
      (setf outputValue (a-map sensorValue 0 1023 0 255))
      (analogWrite analogOutPin outputValue)
      (Serial-print "sensor = " )
      (Serial-print sensorValue)
      (Serial-print "\t output = ")
      (Serial-println outputValue)
      (delay 10))
    )
  ) 


(defparameter AnalogReadSerial
  '(
    (defun a-setup ()
      (serial-begin 9600)
      )
    
    (defun a-loop ()
      (let (sensorValue)
        (setf sensorValue (analogread A0))
        (serial-println sensorValue DEC)))
    )
  )
                           
                        
(defparameter button
  '(
    (defconstant buttonPin 2) ; The number of the pushbutton pin
    (defconstant ledPin 13) ; The number of the LED pin
    
    ; Variables will change:
    (defvar buttonState 0)
    
    (defun a-setup ()
           ; Initialize the LED pin as an output:
           (pinMode ledPin OUTPUT)     
           ; Initialize the pushbutton pin as an input:
           (pinMode buttonPin INPUT))
    
    (defun a-loop ()
          (setf buttonState (digitalRead buttonPin))
          (if (= buttonstate HIGH)
              (digitalWrite ledPin HIGH) 
              (digitalWrite ledPin LOW)))
    )
  )   
                           
                    
(defparameter BlinkWithoutDelay
  '(
    (defconstant ledPin 13)
    (defvar ledState LOW)
    (defvar previousMillis 0)
    (defvar interval 1000)
    
    (defun a-setup ()
      (pinMode ledPin OUTPUT))
    
    (defun a-loop ()
      (let ((currentMillis (millis)))
        (when (> (- currentMillis previousMillis) interval)
          (setf previousMillis currentMillis)
          
          (if (= ledState LOW)
              (setf ledState HIGH)
              (setf ledState LOW))
          
          (digitalWrite ledPin ledState))))
    )
  )
   
   
 (defparameter Debounce
   '(
     (defconstant buttonPin 2)
     (defconstant ledPin 13)
     (defvar ledState high)
     (defvar buttonState 0)
     (defvar lastButtonState low)
     (defvar lastDebounceTime 0)
     (defvar debounceDelay 50)
     
     (defun a-setup ()
       (pinmode buttonPin input)
       (pinmode ledPin output)
     )
     
     (defun a-loop ()
       (let ((reading (digitalread buttonPin)))
       
         (if (not (= reading lastButtonState))
             (setf lastDebounceTime (millis)))
     
         (if (> (- (millis) lastDebounceTime) debounceDelay)
             (setf buttonState  reading))
         
         (digitalWrite ledPin buttonState)
         (setf lastButtonState reading)))
     )
   )


(defparameter StateChangeDetection
  '(
    (defconstant buttonPin  2)
    (defconstant ledPin 13)
    
    (defvar buttonPushCounter 0)
    (defvar buttonState 0)
    (defvar lastButtonState 0)
    
    (defun a-setup() 
      (pinMode buttonPin INPUT)
      (pinMode ledPin OUTPUT)
      
      (serial-begin 9600))
    
    (defun a-loop() 
      (let ((buttonState (digitalRead buttonPin)))
        
        (if (not (= buttonState lastButtonState))
            (if (= buttonState HIGH) 
                (progn
                  (incf buttonPushCounter)
                  (serial-println "on")
                  (serial-print "number of button pushes:  ")
                  (serial-println buttonPushCounter DEC))
                (serial-println "off")))
        
        (setf lastButtonState buttonState)
        
        (if (= (mod buttonPushCounter 4) 0) 
            (digitalwrite ledPin HIGH)
            (digitalWrite ledPin LOW))))
    )
  )


(defparameter Pitches
  '(
    (defconstant threshold 10)
    (defconstant NOTE_A4 440)
    (defconstant NOTE_B4 494)
    (defconstant NOTE_C3 131)
    
    (defvar notes #(NOTE_A4 NOTE_B4 NOTE_C3))
    
    (defun a-setup ()
      )
    
    (defun a-loop ()
      (let ((sensorReading)) 
        (iter (for thisSensor from 0 to 2)
          (setf sensorReading (analogRead thisSensor))
          (if (> sensorReading threshold)
              (tone 8 (aref notes thisSensor) 20))
          (serial-println ""))))
    )
  )


(defparameter Smoothing
  '(
    (defconstant numReadings 10)
    (defvar readings (make-array 10))
    (defvar index 0)
    (defvar total 0)
    (defvar average 0)
    (defvar inputPin #xA0)
    
    (defun a-setup ()
      (serial-begin 9600)
      (iter (for thisReading from 0 to (- numReadings 1))
        (setf (aref readings thisReading) 0)))
    
    (defun a-loop ()
      (setf total (- total (aref readings index)))
      (setf (aref readings index) (analogread inputPin))
      (setf total (+ total (aref readings index)))
      (incf index)
      
      (if (>= index numReadings)
          (setf index 0))
      
      (setf average (/ total numReadings))

      (Serial-println average DEC))
    )
  )
      
      
(defparameter Test-Arrays
  '(
    (defvar timer 100)
    (defvar ledPins #(2 7 4 6 5 13))
    
    (defun  a-setup()
      (iter (for thisPin from 0 to (- (length ledPins) 1))
        (pinMode (aref ledPins thisPin) OUTPUT))
      )      
    
    
    (defun  a-loop() 
      (iter (for thisPin from 0 to (- (length ledPins) 1))
        (digitalWrite (aref ledPins thisPin) HIGH)   
        (delay timer)                  
        (digitalWrite (aref ledPins thisPin) LOW))    
      
      (iter (for thisPin from (- (length ledPins) 1) to 0) 
        (digitalWrite (aref ledPins thisPin) HIGH)   
        (delay timer)                  
        (digitalWrite (aref ledPins thisPin) LOW)))
    )
  )    


(defparameter Memsic2125
  '(
    (defconstant xPin 2)
    (defconstant yPin 3)
    
    (defun a-setup() 
      (serial-print 9600)
      (pinMode xPin INPUT)
      (pinMode yPin INPUT))
    
    (defun  a-loop()
      (let (pulseX 
            pulseY
            accelerationX
            accelerationY)
        
        (setf pulseX (pulseIn xPin HIGH))  
        (setf pulseY (pulseIn yPin HIGH))
        
        (setf accelerationX (* (- (/ pulseX 10) 500) 8))
        (setf accelerationY (* (- (/ pulseY 10) 500) 8))
        
        (Serial-print accelerationX)
        (Serial-print "\t")
        (Serial-print accelerationY)
        (Serial-print "")
        
        (delay 100)))
    )
  )

;;;;< Servo Tests

(defparameter servo-test
  '(
    (include-servo)
    (defvar myservo (make-servo))
    (defvar potpin 0)
    (defvar val 0)
    
    (defun a-setup ()
      (servo-attach myservo 9))
    
    (defun a-loop ()
      (setf val (analogread potpin))
      (setf val (a-map val 0 1023 0 179))
      (servo-write myservo val)
      (delay 15))
    )
  )


(defparameter servo-sweep
  '(
    (include-servo)
    (defvar myservo (make-servo))
    
    (defun a-setup ()
      (servo-attach myservo 9))
    
    (defun a-loop ()
      (iter (for pos from 0 to 179)
        (servo-write myservo pos)
        (delay 15))
      
      (iter (for pos from 179 downto 0)
        (servo-write myservo pos)
        (delay 15)))
    )
  )


;;;;< EEPROM Tests

(defparameter eeprom-clear
  '(
   (include-eeprom)
   
   (defun a-setup ()
     (iter (for i from 0 to 511)
       (eeprom-write i HIGH)))
   
   (defun a-loop ()
     )
   )
  )


           #|
#include <EEPROM.h>

// start reading from the first byte (address 0) of the EEPROM
int address = 0;
byte value;

void setup()
{
  Serial.begin(9600);
}

void loop()
{
  // read a byte from the current address of the EEPROM
  value = EEPROM.read(address);
  
  Serial.print(address);
  Serial.print("\t");
  Serial.print(value, DEC);
  Serial.println();
  
  // advance to the next address of the EEPROM
  address = address + 1;
  
  // there are only 512 bytes of EEPROM, from 0 to 511, so if we're
  // on address 512, wrap around to address 0
  if (address == 512)
    address = 0;
    
  delay(500);
}
|#
      
      
(defparameter eeprom-read-test
  '(
   (include-eeprom)
   
    (defvar address 0)
    (defvar value)
    
   (defun a-setup ()
     (serial-begin 9600))
   
   (defun a-loop ()
     (setf value (eeprom-read address))
     (serial-print address)
     (serial-print "\\t")
     (serial-print value)
     (serial-println)
     (setf address (+ 1 address))
     
     (when (= 512 address)
         (setf address 0))
     
     (delay 500))
   )
  )
      
      
      
      