(defpackage #:almighty-html/utils
  (:use #:cl)
  (:export #:*collapse-attribute-whitespace*
           #:write-escaped-html-text
           #:write-escaped-html-attribute
           #:escape-html-attribute
           #:escape-html-text-content
           #:clsx
           #:without-props
           #:merge-props))
(in-package #:almighty-html/utils)

(defparameter *collapse-attribute-whitespace* t
  "When non-NIL, runs of whitespace (including newlines and tabs) in HTML
attribute values are collapsed to a single space during rendering.")

(declaim (inline whitespace-char-p))
(defun whitespace-char-p (ch)
  (or (char= ch #\Space)
      (char= ch #\Tab)
      (char= ch #\Newline)
      (char= ch #\Return)
      (char= ch #\Page)))

(defun write-escaped-html-text (str stream &key (escape-quotes t))
  "Write STR to STREAM with HTML text characters escaped using chunked writes.
When ESCAPE-QUOTES is non-NIL (the default), double and single quotes are also escaped."
  (declare (type string str))
  (let ((start 0)
        (len (length str)))
    (declare (type fixnum start len))
    (dotimes (i len)
      (let* ((ch (char str i))
             (rep (case ch
                    (#\& "&amp;")
                    (#\< "&lt;")
                    (#\> "&gt;")
                    (#\" (when escape-quotes "&quot;"))
                    (#\' (when escape-quotes "&#x27;")))))
        (when rep
          (when (> i start)
            (write-string str stream :start start :end i))
          (write-string rep stream)
          (setf start (1+ i)))))
    (when (< start len)
      (write-string str stream :start start :end len))))

(defun write-escaped-html-attribute (str stream &key (collapse-whitespace nil))
  "Write STR to STREAM with HTML attribute characters (&, \", <, >) escaped.
When COLLAPSE-WHITESPACE is non-NIL, runs of whitespace (newlines, tabs, or
multiple spaces) are collapsed to a single space in the same pass."
  (declare (type string str))
  (let ((start 0)
        (len (length str))
        (i 0))
    (declare (type fixnum start len i))
    (loop while (< i len)
          do (let ((ch (char str i)))
               (cond
                 ((and collapse-whitespace
                       (whitespace-char-p ch)
                       (or (char/= ch #\Space)
                           (and (< (1+ i) len)
                                (whitespace-char-p (char str (1+ i))))))
                  (when (> i start)
                    (write-string str stream :start start :end i))
                  (write-char #\Space stream)
                  (incf i)
                  (loop while (and (< i len) (whitespace-char-p (char str i)))
                        do (incf i))
                  (setf start i))
                 (t
                  (let ((rep (case ch
                               (#\& "&amp;")
                               (#\" "&quot;")
                               (#\< "&lt;")
                               (#\> "&gt;"))))
                    (when rep
                      (when (> i start)
                        (write-string str stream :start start :end i))
                      (write-string rep stream)
                      (setf start (1+ i)))
                    (incf i))))))
    (when (< start len)
      (write-string str stream :start start :end len))))

(defun escape-html-text-content (str &key (escape-quotes t))
  "Escape STR for safe inclusion in HTML text content. Non-strings are returned unchanged."
  (if (stringp str)
      (with-output-to-string (out)
        (write-escaped-html-text str out :escape-quotes escape-quotes))
      str))

(defun escape-html-attribute (str &key (collapse-whitespace nil))
  "Escape STR for safe inclusion in an HTML attribute value. Non-strings are returned unchanged."
  (if (stringp str)
      (with-output-to-string (out)
        (write-escaped-html-attribute str out :collapse-whitespace collapse-whitespace))
      str))

(defun clsx (&rest args)
  "Construct a space-separated CSS class string conditionally.
Ignores NIL and empty strings, and flattens nested lists."
  (with-output-to-string (out)
    (let ((first-p t))
      (labels ((emit (x)
                 (cond
                   ((null x))
                   ((consp x)
                    (dolist (item x) (emit item)))
                   ((stringp x)
                    (when (> (length x) 0)
                      (if first-p
                          (setf first-p nil)
                          (write-char #\Space out))
                      (write-string x out)))
                   (t
                    (let ((s (princ-to-string x)))
                      (when (> (length s) 0)
                        (if first-p
                            (setf first-p nil)
                            (write-char #\Space out))
                        (write-string s out)))))))
        (dolist (arg args)
          (emit arg))))))

(defun without-props (plist &rest keys)
  "Return a new plist with all entries whose key is in KEYS removed."
  (loop for (k v) on plist by #'cddr
        unless (member k keys :test #'eq)
          collect k and collect v))

(defun merge-props (&rest plists)
  "Merge PLISTS left-to-right into a new plist, preserving key order.
Later keys override earlier ones."
  (let ((head nil)
        (tail nil))
    (flet ((set-prop (k v)
             (loop for cell on head by #'cddr
                   when (eq (car cell) k)
                     do (setf (cadr cell) v)
                        (return-from set-prop))
             (let ((pair (list k v)))
               (if tail
                   (setf (cddr tail) pair
                         tail pair)
                   (setf head pair
                         tail pair)))))
      (dolist (plist plists)
        (loop for (k v) on plist by #'cddr
              do (set-prop k v))))
    head))
