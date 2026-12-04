;;;; File logic

;;; All file logic revolves around file objects,
;;; which contain lock structs, which contain
;;; lock compatibility matrices that can be ran.

;;; Managed Files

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
        (FILESTATE
            :type string
            :reader getfstate
        )
    )
    (defmethod enumlcm ((m managedfile))
        "Gets every lock compatibility matrix's parameters.
        Each sublist is the parameters for one LCM."
        (fromlist i lcms (getlocks m) ret app
            ;; list call is to ensure that the resulting retvar is a list of lists.
            ;; nil occurs only as a fourth entry to indicate no change in lock
            ;; first line will never result in a new LCM, so always remove nil
            ((
                (setq app (list (funcall (filelock-lcmfunc app) "none")))
                (setq app (remove nil (app)))
            ))
            ((t))
        )
    )
)

(defstruct ioreq
    "Defines the internal structure of an I/O request."
    (requestedfile (pathname "example.txt") :type pathname)
    (readperms nil :type boolean)
    (writeperms '(nil) :type list)
    (machid 0 :type integer)
)

;;; Data flushing

;;; technical sources:
;;; https://gigamonkeys.com/book/files-and-file-io

;;; flush

;;; Args:
;;;

(defun flush ; usage of this is to be minimized by seqdlm algorithm
    (d_start d_end &rest mfile) 
    (declare (type managedfile mfile))
    (with-open-file (f (getfile mfile) :if-does-not-exist nil)
        (block flushfunc ; here to allow Redundustry to return from flush early
            (let ((f_length (file-length f)))
                (tagbody ; avoid overindentation w/ tagbody
                    (if (not (eq f nil)) ; check if f exists
                        ;; Check if all three are true:
                        ;;  - is d_start nonnegative?
                        ;;  - is d_end less than d_end?
                        (if (and (<= 0 d_start) (< d_start d_end))
                            (go flengthcheck)
                            ()
                        )
                    )
                flengthcheck ; enter if checks in tagbody pass
                    (if (< f_length d_end)
                        (progn
                            (if (>= d_start f_length)
                                ;; do nothing if d_start is at or after EOF
                                (return-from flushfunc)
                            )
                            (setq d_end f_length) ; Cap d_end to f_length
                        )
                    )
                    (go flushdata) ; flush data as long as program hasn't returned early
                flushdata
                    (
                        ; data flushing routine here
                    )
                )
            )
        )
    )
)