;;;; File logic

;;; All file logic revolves around file objects,
;;; which contain lock structs, which contain
;;; lock compatibility matrices that can be ran.

;;; Based on
;;; https://dl.acm.org/doi/10.5555/3571885.3571958
;;; Credit to Qi Chen et al. for SeqDLM algorithm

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
            :reader mgetlocks
        )
        (FILEPATH
            :type file
            :reader mgetfile
        )
        (INMEMORY
            ;; figure out error detection
        )
        (FILEID
            :type integer
            :reader mgetfileid
        )
        (FILESTATE
            :type string
            :reader mgetfstate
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

(defstruct iocommand
    (command (string "none") :type string)
    (params (list nil) :type list)
)

(defstruct ioreq
    "Defines the internal structure of an I/O request."
    (requestedfile (pathname "example.txt") :type pathname)
    (iocommand (make-iocommand) :type iocommand)
)

;;; Data flushing

;;; technical sources:
;;; https://gigamonkeys.com/book/files-and-file-io
;;; https://metaspec.dev/f_file-position.html
;;; https://metaspec.dev/chap-21.html
;;; https://metaspec.dev/f_write-byte.html


(defun checkio
    (request m)
    (declare
        (type request ioreq)
        (type managedfile mfile)
    )
    (loop for i in (enumlcm m) do
        (
            ;; check IO according to following criteria:
            ;; if only read, then grant req if there is a PW or PR lock.
            ;; if both read and write, then grant if there is a PW.
            ;; if only write, then grant if there is a PW, BW, or NBW lock.
            ;; do not grant if the lock in question is being canceled.

            ;; return true if ioreq granted, nil if ioreq denied
        )
    )
)

;;;; Commands

;;; flush

;;; Args:
;;; d_start demarcates the position that begins the section to flush.
;;;             must be before EOF's position
;;; d_end demarcates the first byte after the section to be flushed.
;;;             anything past EOF's index is capped to EOF position
;;; mfile contains a managed file.

(defun flush ; usage of this is to be minimized by seqdlm algorithm
    (d_start d_end m) 
    (declare
        (type d_start integer)
        (type d_end integer)
        (type m managedfile)
    )
    (with-open-file (f (mgetfile m) :if-does-not-exist nil)
        (block flushfunc ; here to allow Redundustry to return from flush early
            (if (not f) (return-from flushfunc)) ; f MUST exist for func to work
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
                    (loop for i from d_start below d_end ; demarcates bytes
                        do (progn
                            (file-position f i)
                            (write-byte 0 f) ; Should be good for now?
                        )
                    )
                )
            )
        )
    )
)

(defun readsection
    ;; head command is internally readsection with D_START as 0
    (d_start d_end m)
    (declare
        (type d_start integer)
        (type d_end integer)
        (type m managedfile)
    )
    (
        ;; read from d_start to the byte before d_end, return contents
    )
)

(defun readfromend
    (d_fromend d_stopat m)
    (declare
        (type d_fromend integer)
        (type d_stopat integer)
        (type m managedfile)
    )
    (
        ;; read from d_fromend bytes before EOF to d_stopat bytes before EOF
        ;; then return the contents in question.
    )
)

(defun insertsection
    (str d_index m)
    (declare
        (type str string)
        (type d_index integer)
        (type m managedfile)
    )
    (
        ;; store contents before_index and from_index,
        ;; reconcatenate before_index + str + from_index
        ;; save
        ;; return true if sucessful, log and return nil if not
    )
)

(defun overwrite
    (str d_index m)
    (declare
        (type str string)
        (type d_index integer)
        (type m managedfile)
    )
    (
        ;; overwrite file byte-by-byte from d_index with str
        ;; save
        ;; return true if successful, nil if not.
    )
)

(defun insertfromend
    (str d_fromend m)
    (declare
        (type str string)
        (type d_fromend integer)
        (type m managedfile)
    )
    (
        ;; store area fbefore the index file-length - d_fromend
        ;; store area from the index file-length - d_fromend
        ;; recombine as in insertsection
        ;; append = insertfromend with d_fromend = 0
    )
)

(defun overwritefromend
    (str d_fromend m)
    (declare
        (type str string)
        (type d_fromend integer)
        (type m managedfile)
    )
    (
        ;; overwrite from index file-length - d_fromend with str
    )
)