;;;; File logic

;;; All file logic revolves around file objects,
;;; which contain lock structs, which contain
;;; lock compatibility matrices that can be ran.

;;; Technical sources:
;;; https://metaspec.dev/chap-4.html
;;; https://metaspec.dev/chap-7.html

(require "fromlist" "dsl.lisp")
(require "seqdlmlcm" "server/dlm/seqdlm_func.lisp")
(require "filelock" "server/dlm/seqdlm_func.lisp")
(require "newfilelock" "server/dlm/seqdlm_func.lisp")

(defclass managedfile ()
    (
        (LOCKS 
            :type list
            :reader getlocks
        )
        (FILEPATH
            :type file
            :reader getfile
        )
        (INMEMORY
            ;; figure out error detection
        )
        (FILEID
            :type integer
            :reader getfileid
        )
    )
    (defmethod enumlcm ((m managedfile))
        (fromlist i lcms (getlocks m) ret app
            ;; list call is to ensure that the resulting retvar is a list of lists.
            ((setq app (list (funcall (filelock-lcmfunc app) "none"))))
            ((t))
        )
    )
)

(defstruct ioreq
    (requestedfile (pathname "example.txt") :type pathname)
    (readperms nil :type boolean)
    (writeperms '(nil) :type list)
    (machid 0 :type integer)
)