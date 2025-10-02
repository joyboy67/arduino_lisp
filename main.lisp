;;;; 2010-08-03 10:39:49
;;;; Behold, the power of lisp!


(in-package :arduino-lisp)



;;;;< ------ To Do ------ >


; Multi setf (aref ... ) not working.
; Add the new Arduino String class functions.



;;;;< ------ Gobal symbols ------ >


(defvar *global-symbols* nil) ; Global env.
(defvar *source-tree* nil) ; Used for debugging.
(defvar *include-files* nil) ; Used to hold a list of header file to include in the C++ source.


;;;;< ------ Main ------ >


(defun arduino-compile (src)
  "Compile the lisp source and write a Arduino source file."
  (let ((path (make-pathname :directory '(:absolute "/") :name "arduino-c++" :type "txt"))
        (code (a-compile src)))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "~A~%" code)))
  )


(defun a-compile (src)
  "Create C++ text for lisp source."
  (setf *global-symbols* nil) ; Clear *global-symbols*.
  (setf *func-types* nil) ; Clear func-types.
  (setf *a-statements* nil) ; Clear arduino function names.
  (setf *include-files* nil) ; Clear list of include files.
  
  (load-func-types) ; Load *func-types* with func/types.
  (load-a-statements) ; Load *a-statements* with arduino function names.
  
  (let ((source (get-specials (get-includes(expand-source src))))) ; Load *global-symbols* and remove specials from source.
    (setf *global-symbols* (reverse *global-symbols*))
    (setf *source-tree* (build-source source *global-symbols*)) ; Create source node tree.
    (with-output-to-string (s)
      (generate-includes s)
      (generate-code (append *global-symbols* *source-tree*) s) ; Create the C++ source code.
      s))
  )


;;;;< ------ Helper Functions ------>
                        
              
(defun convert-symbol (sym)
  "Replace char if not alphanumeric or underscore. To make the sym C++ valid."
  (intern (coerce (substitute-if-not #\_ #'alphanumericp (coerce (symbol-name sym) 'list))
                  'string))
  )
         

(defun expand-source (s)
  "Expand a list of s-exprs." 
  (cond
    ((null s)
     nil)
    
    ((atom s)
     s)       
    
    (t 
     (let ((func (first s))) ; Get function name.
       (case func
         (defun
           (if (stringp (fourth s)) ; Check for Documentation string.
               `(defun ,(second s) ,(third s) ,@(expand-source (rest (rest (rest (rest s)))))) ; Skip documentation.
               `(defun ,(second s) ,(third s) ,@(expand-source (rest (rest (rest s)))))))
         
         (lambda
           `(lambda ,(second s) ,(expand-source (rest (rest s)))))
         
         (mapcar
          (expand-source (x-mapcar (rest s))))
         
         (mapc
          (expand-source (x-mapc (rest s)))) 
         
         (defvar
           `(defvar ,(second s) ,(expand-source (third s))))
         
         (defconstant
           `(defconstant ,(second s) ,(expand-source (third s))))
         
         (setf
          `(setf ,@(expand-source (rest s))))
         
         (SB-KERNEL:%ASET
          `(setf (aref ,(expand-source (second s)) ,(expand-source (third s)) ) ,(expand-source (fourth s))))
         
         (psetq
          `(psetq ,@(expand-source (rest s))))
         
         (psetf
          `(psetf ,@(expand-source (rest s))))
         
         (incf
          `(setf ,(expand-source (second s)) (+ 1 ,(expand-source (second s)))))
         
         (decf
          `(setf ,(expand-source (second s)) (- ,(expand-source (second s)) 1)))
         
         (and
          `(and ,@(expand-source (rest s))))
         
         (or
          `(or ,@(expand-source (rest s))))
         
         (otherwise
          (mapcar #'expand-source (macroexpand s)))))))
  )


;;;;< ------ Build the source tree ------>


(defun get-specials (src)
  "Add special var to *global-symbols* and remove from source."
  (cond
    ((null src)
     nil)
    
    ((and (consp (first src)) ; Test for defvar.
          (eq 'defvar (first (first src))))
     (push (build-defvar (first src) *global-symbols*) *global-symbols*)
     (get-specials (rest src))) ; Remove statement from source.
    
    ((and (consp (first src)) ; Test for defconstant.
          (eq 'defconstant (first (first src))))
     (push (build-constant (first src) *global-symbols*) *global-symbols*)
     (get-specials (rest src))) ; Remove statement from source.
    
    (t ; Leave statement alone.
     (cons (first src) (get-specials (rest src)))))
  )


(defun get-includes (src)
  "Process include statements."
  (cond
    ((null src)
     nil)
    
    ((and (consp (first src)) ; Test for include.
          (eq 'include (first (first src))))
     (let ((file (second (first src)))
           (funcs (third (first src)))
           (a-stmts (fourth (first src))))
       (push file *include-files*) ; Add include file name.
       (dolist (f funcs) ; Add functions.
         (push f *func-types*))
       (dolist (a a-stmts) ; Add statements.
         (push a *a-statements*))
       (get-includes (rest src))))
    
    (t ; Leave statement alone.
     (cons (first src) (get-includes (rest src)))))
  ) 


(defun build-source (src &optional (env nil))
  "Build a tree of nodes."
  (when src
    (let ((s (build-node (first src) env)))
      (if (null s) ; Skip null statements.
          (build-source (rest src) env) ; Build a source node from the statement.
          (cons s (build-source (rest src) env)))))
  )


(defun build-node (src env)
  "Return a source node."
  (if (consp src)
      (if (math-op-p (first src))
          (build-math src env) ; Build math node.
          (if (logic-func-p (first src))
              (build-logic src env) ; Build logic node.
              (let ((func (rest (assoc (first src) *special-forms*)))) ; Lookup statement.         
                (if func
                    (funcall func src env)
                    (if (eq 'make-array (first src))
                        (build-array (rest src) env)
                        (build-func-call src env))))))
      
      (cond
        ((null src)
         (make-nil-node))
        ((eq t src)
         (make-t-node))
        ((numberp src)
         (build-number src))
        ((stringp src)
         (build-string src))
        ((arrayp src)
         (build-array src env))
        ((symbolp src)
         (build-symbol src env))
        ((c++-class-node-p src)
         (build-c++-class src env))))
  )


(defun build-progn (src env)
  "Build a progn node."
  (make-progn-node :src (build-source (rest src) env))
  )


(defun build-let (src env)
  "Build a let node."
  (let ((vars (collect-let-vars (second src) env))
        (body (rest (rest src))))
    
    ; Remove doc string if any.
    (when (stringp (first body))
      (setf body (rest body)))
    
    ; Process declare statements.
    (setf (values vars body) (process-declare vars body))
    
    
    (make-let-node :vars vars
                   :src (build-source body (append vars env))))
  )


(defun build-defun (src in-env)
  "Build a defun node."
  (let ((name (second src))
        (vars (collect-defun-vars (third src)))
        (body (rest (rest (rest src)))))
    
    ; Remove doc string if any.
    (when (stringp (first body))
      (setf body (rest body)))
    
    ; Process declare statements.
    (setf (values vars body) (process-declare vars body))
    
    (make-defun-node  :name name
                      :parms vars
                      :src (build-source body (append vars in-env))))
  )


(defun process-declare (v b)
  "Return a list of vars and the truncated body."
  (let ((vars v)
        (body b)
        (decl nil))
    
    (dolist (d body)
      (if (eq (first d) 'declare)
          (progn
            (push (rest d) decl)
            (setf body (rest body)))
          (return)))
    
        ; Process declare statements.
    (let ((dl (build-declare decl)))
      (dolist (d dl)
        (dolist (v vars)
          (when (eq (symb-lisp-name v) (first d))
            (setf (symb-value-type v) (rest d))))))
    
    (values vars body))
  )


(defun build-declare (declares)
  "Return a list dotted pairs of var name and var type."
  (let ((result nil))
    (dolist (d declares)
      (dolist (tp d)
        (when (eq (first tp) 'type)
          (dolist (v (rest (rest tp)))
            (push (cons v (second tp)) result)))))
    result)
  )


(defun build-block (src env)
  "Build a block node."
  (let ((name (make-symb-node :lisp-name (second src)
                              :name (get-new-name (second src))
                              :type 'block-name)))
    (make-block-node :name name
                     :src (build-source (rest (rest src)) (cons name env))))
  )


(defun build-return-from (src env)
  "Build a return from node."
  (make-return-from-node :name (get-symbol (second src) env)
                         :results (build-node (third src) env))
  )


(defun build-tagbody (src env)
  "Build a tag body noe."
  (let ((tags (iter (for tag in (rest src))
                (when (atom tag)
                  (collect (make-symb-node :lisp-name tag
                                           :name (gensym)
                                           :type 'tag))))))

    (make-tagbody-node :src (iter (for s in (rest src))
                              (if (atom s)
                                  (collect (build-tag s (append tags env)))
                                  (collect (build-node s (append tags env)))))))
  )


(defun build-tag (tag env)
  "Build a tag node."
  (make-tag-node :tag (get-symbol tag env))
  )
    
    
(defun build-go (src env)
  "Build a go node."
  (declare (ignorable env))
  (make-go-node :tag (get-symbol (second src) env))
  )


(defun build-setf (src in-env)
  "Build a setf node."
  (let ((var-vals (mapcar (lambda (vv)
                            (let ((setf-target (build-node (first vv) in-env))
                                  (setf-value (build-node (second vv) in-env)))
                              (cons setf-target
                                    (if (symb-node-p setf-target)
                                        (check-var-type (symb-lisp-name setf-target) 
                                                        setf-value
                                                        in-env)
                                        setf-value))))
                          (group (rest src) 2))))
    
    (make-setf-node :vars (mapcar #'first var-vals)
                    :values (mapcar #'rest var-vals)))
  )


(defun build-if (src env)
  "Build a if node."
  (make-if-node :condition (build-node (second src) env)
                :true-src (build-node (third src) env)
                :false-src (when (fourth src)
                             (build-node (fourth src) env)))
  )


(defun build-math (src env)
  "Build a math node."
  (make-math-node :func (first src)
                  :args (build-source (rest src) env))
  )


(defun build-logic (src env)
  "Build a logic node."
  (if (eq 'not (first src))
      (make-logic-node :func 'not
                       :args (build-node (second src) env))
      (make-logic-node :func (first src)
                       :args (build-source (rest src) env)))
  )


(defun build-number (src)
  "Build a number node."
  (make-number-node :value src)
  )


(defun build-array (src env)
  "Build an array node."
  (if (arrayp src)
      (make-array-node :dim (array-dimensions src)
                       :value (iter (for s in-vector src)
                                (collect
                                    (if (symbolp s)
                                        (symb-name (get-symbol s env))
                                        s)))
                       :elt-type (get-type  (build-node (aref src 0) env) env))
      (let ((dim (if (consp (first src))
                     (first src)
                     (list (first src)))))
        (make-array-node :dim dim
                         :value nil
                         :elt-type 'integer)))
  )


(defun build-aref (src env)
  "Build an aref node."
  (make-aref-node :array-name (build-node (second src) env)
                  :index (build-node (third src) env))
  )


(defun build-string (src)
  "Build a string node."
  (make-string-node :value (coerce src 'string))
  )


(defun build-symbol (src env)
  "Build a symbol node."
  (let ((symb (get-symbol src env)))
    (make-symb-node :lisp-name src
                    :name (if symb
                              (symb-name symb)
                              src)
                    :type 'symbol))
  )


(defun build-constant (src env)
  "Build a constant node."
  (let ((node (build-node (third src) env)))
    (make-symb-node :lisp-name (second src) 
                    :name (gensym (mkstr (second src) #\_))
                    :type 'const
                    :value-type (get-type node env)
                    :value node))
  )


(defun build-c++-class (src env)
  "Build a C++ class node."
  (declare (ignore env))
  (make-c++-class-node :name (c++-class-name src))
  )


(defun build-defvar (src env)
  "Build a defvar node."
  (let* ((node (build-node (third src) env))
         (type (get-type node env)))
    (make-symb-node :lisp-name (second src) 
                    :name (gensym (mkstr (second src) #\_))
                    :type 'var
                    :value-type type
                    :value-sub-type (when (eq 'array type)
                                      (list (array-elt-type node) (array-dim node)))
                    :value node))
  )


(defun build-func-call (src env)
  "Build a func call node."
  (let* ((name (first src))
         (body (build-source (rest src) env)))
    
    (if (eq 'STANDARD-GENERIC-FUNCTION
            (type-of (symbol-function name)))
        (make-gen-func-call-node :name name
                                 :class (when (and (symb-node-p (first body))
                                                   (eq 'c++-class (symb-value-type (first body))))
                                          (symb-value-sub-type (first body)))
                                 :src body)
        (make-func-call-node :name name
                             :src body)))
  )


(defun collect-let-vars (src env)
  "Return a list of vars."
  (iter (for v in src)
    (collect (if (listp v)
                 (let ((val (build-node (second v) env)))
                   (make-symb-node :lisp-name (first v)
                                   :name (get-new-name (first v))
                                   :type 'var
                                   :value-type (get-type val env)
                                   :value val))
                 (make-symb-node :lisp-name v
                                 :name (gensym)
                                 :type 'var
                                 :value-type nil
                                 :value (make-nil-node)))))
  )


(defun collect-defun-vars (src)
  "Return a list of vars."
  (iter (for v in src)
    (collect (make-symb-node :lisp-name v
                             :name (get-new-name v)
                             :type 'parm
                             :value-type 'null
                             :value nil)))
  )


(defun collect-vars (src)
  "Return a list of vars."
  (iter (for v in src)
    (when (and (not (null v))
               (symbolp v))
      (collect v)))
  )


(defun check-var-type (var val env)
  "Lookup var in vars and fix type if needed. Error if not found."
  (let ((v (get-symbol var env)))
    
    (if (not (symb-node-p v))
        (error "Var: ~A not found.~%" var)
        (when (or (eq 'null (symb-value-type v))
                  (null (symb-value-type v)))
          (setf (symb-value-type v) (get-type val env))
          (when (array-node-p val)
            (setf (symb-value-sub-type v) (array-elt-type val)))))
    val)
  )


(defun get-symbol (name env)
  (some (lambda (symb)
          (if (eq (symb-lisp-name symb) name)
              symb))
        env)
  )


;;;;< ------ Conversion Funcs ------ >


(defun x-mapc (s)
  (let ((x (gensym)))
    `(progn
       (iter (for ,x in ,(second s))
         (funcall ,(first s) ,x))
       ,(second s)))
  )


(defun x-mapcar (s)
  (let ((x (gensym)))
    `(iter (for ,x in ,(second s))
       (collect (funcall ,(first s) ,x))))
  )  


;;;;<------ Code Generation ------>



(defun generate-code (src-tree stream)
  "Generate the C++ code from a source tree."
  (when src-tree
    (mapc (lambda (s)
            (generate-node-code s stream)
            (unless (or (defun-node-p s)
                        (block-node-p s)
                        (tagbody-node-p s)
                        (progn-node-p s)
                        (if-node-p s))
              (format stream ";"))
            (format stream "~%"))
          src-tree))
  )


(defun generate-parm-code (vars stream)
  "Generate C++ code for a parm."
  (when vars
    (let ((len (length vars)))
      (cond
        ((= 1 len)
         (init-var (first vars) stream))
        (t
         (init-var (first vars) stream)
         (dolist (var (rest vars))
           (format stream "; ")
           (init-var var stream))))))
  )


(defun generate-var-code (var stream)
  "Generate C++ code for a var."
  (init-var var stream)
  (unless (or (null (symb-value var))
              (c++-class-node-p (symb-value var))
              (consp (symb-value-type var)))
    (case (symb-value-type var)
      (array
       (let ((a (symb-value var)))
         (when (array-value a)
           (format stream " = ")
           (array-contents (symb-value var) stream)
           (format stream ";~%"))))
      
      (boolean
       (format stream " = ~A;~%" (if (symb-value var) 'true 'false)))
      
      (otherwise
       (unless (or (null (symb-value-type var))
                   (nil-node-p (symb-value var)))
         (format stream " = " )
         (generate-node-code (symb-value var) stream)))))
  )


(defun init-var (var stream)
  (when (eq 'const (symb-type var))
    (format stream "const "))
  
  (let ((var-name (convert-symbol (symb-name var))))
    (if (consp (symb-value-type var))
        (format stream "~A ~A" (second (symb-value-type var)) var-name)
        (case (symb-value-type var)
          (string
           (format stream "String ~A" var-name))
          
          (standard-char
           (format stream "char ~A" var-name))
          
          (integer
           (format stream "int ~A" var-name))
          
          (fixnum
           (format stream "int  ~A" var-name))
          
          (UNSIGNED-BYTE
           (format stream "unsigned byte ~A" var-name))
          
          (unsigned-long 
           (format stream "unsigned long ~A" var-name))
          
          (float
           (format stream "float ~A" var-name))
          
          (array
           (format stream "int ~A" var-name)
           (dolist (d (array-dim (symb-value var)))
             (format stream "[~A]" d)))
          
          (boolean
           (format stream "bool ~A" var-name))
          
          (c++-class
           (format stream "~A ~A" (c++-class-name (symb-value var)) var-name))
          
          (otherwise
           (ERROR "Var: ~A has no type." var-name)))))
  )


(defun array-contents (array stream)
  "Return a string to init an array."
  (format stream "{~A" (first (array-value array)))
  (dolist (e (rest (array-value array)))
    (format stream ", ~A" e))
  (format stream "}")
  )


(defgeneric generate-node-code (node stream)
  (:documentation "Generate the C++ code for this node.")
  )


(defmethod generate-node-code ((node nil-node) stream)
  )


(defmethod generate-node-code ((node t-node) stream)
  )


(defmethod generate-node-code ((node let-node) stream)
  "Return the C code for the let statement."
  (iter (for v in (let-vars node))
    (generate-node-code v stream)
    (format stream ";~%"))
  (format stream "~%") 
  (generate-code (let-src node) stream)
  )


(defmethod generate-node-code ((node block-node) stream)
  (format stream "{~%")
  (generate-code (block-src node) stream)
  (format stream "~A: ;}" (symb-name (block-name node)))
  )


(defmethod generate-node-code ((node return-from-node) stream)
  (format stream "~%goto ~A;"
          (symb-name (return-from-name node)))
  )


(defmethod generate-node-code ((node progn-node) stream)
  (format stream "{~%")
  (generate-code (progn-src node) stream)
  (format stream "~%}")
  )


(defmethod generate-node-code ((node tagbody-node) stream)
  (format stream "{~%")
  (generate-code (tagbody-src node) stream)
  (format stream "}~%")
  )


(defmethod generate-node-code((node tag-node) stream)
  (format stream "~A: " (symb-name (tag-tag node)))
  )


(defmethod generate-node-code ((node go-node) stream)
  (format stream "goto ~A" (symb-name (go-tag node)))
  )


(defmethod generate-node-code ((node defun-node) stream)
  (let ((func-name (if (eq 'a-setup (defun-name node))
                       '|setup|
                       (if (eq 'a-loop (defun-name node))
                           '|loop|
                           (convert-symbol (defun-name node))))))
    (format stream "~%void ")
    (format stream "~A(" func-name)
    (generate-parm-code (defun-parms node) stream)
    (format stream ")~%{~%")
    (generate-code (defun-src node) stream)
    (format stream "~%}~%"))
  
  )


(defmethod generate-node-code ((node setf-node) stream)
  "Set the value of var."
  (iter (for var in (setf-vars node))
    (for val in (setf-values node))
    (generate-node-code var stream)
    (format stream " = ")
    (generate-node-code val stream))
  )


(defmethod generate-node-code ((node if-node) stream)
  (if (null (if-false-src node))
      (progn
        (format stream "~%if (")
        (generate-node-code (if-condition node) stream)
        (format stream ")~%{~%")
        (if (not (nil-node-p (if-true-src node))) (generate-node-code (if-true-src node) stream))
        (format stream ";~%}~%"))
      (progn
        (format stream "~%if (")
        (generate-node-code (if-condition node) stream)
        (format stream ")~%{~%")
        (if (not (nil-node-p (if-true-src node))) (generate-node-code (if-true-src node) stream))
        (format stream ";~%}~% else ~%{~%")
        (if (not (nil-node-p (if-false-src node))) (generate-node-code (if-false-src node) stream))
        (format stream ";~%}~%")))
  )


(defmethod generate-node-code ((node math-node) stream)
  (let ((func (get-func-name (math-func node))))
    (cond
      ((eq func '1+)
       (generate-node-code (first (math-args node)) stream)
       (format stream " + 1"))
      ((eq func '1-)
       (generate-node-code (first (math-args node)) stream)
       (format stream " - 1"))
      (t
       (if (math-node-p (first (math-args node)))
           (progn
             (format stream "(")
             (generate-node-code (first (math-args node)) stream)
             (format stream ")"))
           (generate-node-code (first (math-args node)) stream))
       (iter (for s in (rest (math-args node)))
         (format stream " ~A " func)
         (if (math-node-p s)
             (progn
               (format stream "(")
               (generate-node-code s stream)
               (format stream ")"))
             (generate-node-code s stream))))))
  )


(defmethod generate-node-code ((node logic-node) stream)
  (if (eq 'not (logic-func node))
      (progn
        (format stream "!")
        (generate-node-code (logic-args node) stream))                 
      (let ((func (if (eq '= (logic-func node))
                      '==
                      (if (eq 'and (logic-func node))
                          '&&
                          (if (eq 'or (logic-func node))
                              (symb #\| #\|)
                              (logic-func node))))))
        (format stream "(")
        (generate-node-code (first (logic-args node)) stream)
        (iter (for s in (rest (logic-args node)))
          (format stream " ~A " func) 
          (generate-node-code s stream))
        (format stream ")")))
  )


(defmethod generate-node-code ((node number-node) stream)
  (format stream "~A" (number-value node))
  )


(defmethod generate-node-code ((node array-node) stream)
  )

  
(defmethod generate-node-code ((node aref-node) stream)
  (generate-node-code (aref-array-name node) stream)
  (format stream "[")
  (generate-node-code (aref-index node) stream)
  (format stream "]")
  )


(defmethod generate-node-code ((node symb-node) stream)
  (case (symb-type node)
    (var (generate-var-code node stream))
    (parm (init-var node stream))
    (const (init-var node stream))
    (otherwise
     (format stream "~A" (symb-name node))))
  )


(defmethod generate-node-code ((node string-node) stream)
  (format stream "~S" (string-value node))
  )


(defmethod generate-node-code ((node c++-class-node) stream)
  ;(format stream "~A" (c++-class-name node))
  )


(defmethod generate-node-code ((node func-call-node) stream)
  "Generate code for a function call with parms."
  (let ((func-name (get-func-name (node-name node))))
    (if (eq func-name 'length)
        (progn
          (format stream "sizeof(")
          (generate-node-code (first (node-src node)) stream)
          (format stream ") / (")
          (generate-node-code (first (node-src node)) stream)
          (format stream "[0]);~%"))
        (if (null (node-src node)) ; Check for no parms.
            (format stream "~A()" func-name)
            (progn
              (format stream "~A(" func-name)
              (generate-node-code (first (node-src node)) stream)
              (mapc (lambda (s) 
                      (format stream ", ")
                      (generate-node-code s stream))
                    (rest (node-src node)))
              (format stream ")")))))
  )


(defmethod generate-node-code ((node gen-func-call-node) stream)
  ;(generate-node-code (first (gen-func-src node)) stream)
  (format stream "~A."(symb-name (first (gen-func-src node))))
  (format stream "~A(" (get-func-name (gen-func-name node)))
  (generate-node-code (second (gen-func-src node)) stream)
  (mapc (lambda (s) 
                      (format stream ", ")
                      (generate-node-code s stream))
                    (rest (rest (gen-func-src node))))
  (format stream ")")
  )


(defmethod generate-node-code (node stream)
  "Catch any undefined nodes."
  (error "Unnknown node; ~S" node)
  )


(defun generate-includes (stream)
  (dolist (i *include-files*)
    (format stream "#include ~A" i))
  (format stream "~%~%")
  )


;;;;< ------ Convert Code Methods ------ >


(defun convert-code-to-string (code)
  (with-output-to-string (result)
    (iter (for c in code)
      (collect (convert-list-string c result))))
  )



(defun convert-list-string (list stream)
  (if (atom list)
      (if (stringp list)
          (format stream "~S" list)
          (format stream "~A" list))
      (dolist (l list)
        (if (stringp l)
            (format stream "~S" l)
            (format stream "~A" l))))
  )

  
(defgeneric get-type (node env)
  (:documentation "Get the type of the value of a node.")
  )


(defmethod get-type ((node func-call-node) env)
  (func-return-type (node-name node))
  )


(defmethod get-type ((node number-node) env)
  "Return the type of number."
  (if (integerp (number-value node))
      'integer   
      'float)
  )


(defmethod get-type ((node array-node) env)
  'array
  ;(array-elt-type node)
  )


(defmethod get-type ((node aref-node) env)
  (symb-value-sub-type (get-symbol (symb-lisp-name (aref-array-name node)) env))
  ) 


(defmethod get-type ((node string-node) env)
     'string
  )


(defmethod get-type ((node symb-node) env)
  (if (or (eq 'low (symb-lisp-name node))
          (eq 'high (symb-lisp-name node)))
      'integer   
      'symbol)
  )


(defmethod get-type ((node nil-node) env)
     nil
  )


(defmethod get-type ((node t-node) env)
     t
  )


(defmethod get-type ((node math-node) env)
  'integer
  )


(defmethod get-type ((node c++-class-node) env)
  'C++-Class
  )


(defmethod get-type (node env)
  "Default type."
     'cons
  )
  

(defun math-op-p (src)
  (case src
    ((+ - / * 1+ 1- mod)
     t))
  )

  
(defun logic-func-p (src)
  (eq 'bool (func-return-type src))
  )

  
(defun get-new-name (var)
  (gensym (mkstr var #\_))
)



