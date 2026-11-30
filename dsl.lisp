;;;; Domain-specific language

;;; Technical sources:
;;; https://letoverlambda.com/index.cl/guest/chap2.html
;;; https://letoverlambda.com/index.cl/guest/chap3.html
;;; https://metaspec.dev

;;;; Macros

;;; defclosure
;;; defines flattened syntax for a basic closure.
;;; Usage:
;;; (defclosure
;;;     ((arg1 arg2 ...))
;;;     ((let1 let2 ...))
;;;     ((larg1 larg2 ...))
;;;     ((inner function body here))
;;; )

(defmacro defclosure 
    ;; See https://letoverlambda.com/index.cl/guest/chap2.html
    ;; on how a closure is structured in Common Lisp
    ;; and https://metaspec.dev/s_let.html
    ;; on why before_l isn't returned
    (name ((&optional &rest arg)) ((&optional &rest letvar))
    ((&optional &rest largs)) ; arguments split over new line for readability
    ((&body l)))
    (declare (inline))
    "Defines a simple, named closure.
    Arguments:
    arg         - list of closure arguments
    letvar      - letvar form
    largs       - list of lambda arguments
    prepare     - code to run before l, returns nothing.
    l           - lambda function form
    
    In the prepare body:
    Use (return-from before_l) to return with lambda early."
    `(defun ,name ,arg                  ; name and outer function args here
        (let (,@letvar)                 ; letvar, this can be whatever
            (lambda (,@largs) (,@l)); return lambda
        )
    )
)

;;; fromlist
;;; indicates a control expression for list enumeration.
;;; Usage:
;;; (defmacro enumlist index enum init-list retvar appendvar
;;;     ((query))
;;;     ((cond))
;;; )
;;; Fixed args:
;;; index = index var
;;; enum = enumeration variable
;;; initlist = inital form of enum
;;; retvar = variable to return
;;; appendvar = variable to append
;;; Keyword args:
;;; :queryname corresponds to name of query block

(defmacro fromlist (index enum init-list retvar appendvar
        ((&body query)) ((&body cond))
        &key (queryname `queryblock)
    )
    "fromlist runs some code for every item in a list and checks cond to append.
    Query block should process the appendvar before checking condition.
    
    Args:
    index       - index variable
    enum        - variable name for list to loop over
    retvar      - variable name to return, must be a list
    appendvar   - variable name to append to retvar, must be a list
    
    Keyword Arg:
    :queryname  - name of query block, default is queryblock"
    `(let ((,enum ,init-list) (,retvar ())) (
        ;; set enum var to initial list form
        (loop for ,index from 0 to (- (list-length ,enum) 1) do
        ;; indexes start at zero in Common Lisp
        ;; https://metaspec.dev/f_nth.html
            (let (,appendvar (nth ,index ,enum))
            ;; let variable block gets nth entry of enum as appendvar
                (block ,queryname (,@query))
                (if (,@cond) (setq ,retvar (append ',retvar ',appendvar)))
            )
        )
        (,retvar)
    ))
)

;;; Define and export

(defpackage "redund-dsl"
    (:export "defclosure")
)