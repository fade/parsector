;;; parsector.lisp - Parsector library implementation

;;; Copyright 2021 Samuel Hunter <samuel (at) shunter (dot) xyz>
;;; Copyright 2026 Brian O'Reilly <fade@deepsky.com>
;;; BSD-3-Clause

(uiop:define-package #:parsector
  (:documentation "Monadic parser combinator library")
  (:nicknames #:parsector)
  (:use #:cl)
  (:import-from #:alexandria
                #:curry
                #:rcurry
                #:string-designator)
  (:export #:parser-error
           #:parser-error-line
           #:parser-error-position
           #:parser-error-column
           #:parser-error-expected
           #:parser-error-return-trace

           #:ok
           #:fail
           #:char-if
           #:char-of
           #:char-in
           #:none-of
           #:string-of
           #:eof
           
           #:any-char
           #:a-space
           #:spaces
           #:newline
           #:tab
           #:upper
           #:lower
           #:alpha-num
           #:letter
           #:hex-digit
           #:oct-digit
           #:crlf
           #:end-of-line

           #:flatmap
           #:let!
           #:handle
           #:handle-rewind
           #:try!

           #:progn!
           #:prog1!
           #:prog2!
           #:or!
           #:choice
           #:between

           #:collect
           #:collect1
           #:many
           #:many1
           #:collect-into-string
           #:sep
           #:sep-by
           #:end-by
           #:end-by1
           #:parse-count
           #:many-till

           #:reduce!
           #:skip
           #:skip-many

           #:optional
           #:lookahead
           #:not-followed-by
           #:chainl
           #:chainl1
           #:chainr
           #:chainr1

           #:digit
           #:natural
           #:sign
           #:an-integer
           #:a-float

           #:defparser
           #:cps-parser
           #:call-with-continuations

           #:parse

           ;; New Parsec-compatible combinators
           #:label
           #:unexpected
           #:option
           #:sep-end-by
           #:sep-end-by1
           #:skip-many1

           ;; Parser state access
           #:get-position
           #:get-line
           #:get-column
           #:get-input

           ;; Expression parser
           #:build-expression-parser
           #:infix
           #:prefix
           #:postfix
           #:assoc-left
           #:assoc-right
           #:assoc-none

           ;; Token/Lexer support
           #:make-language-def
           #:make-token-parser
           #:token-parser-identifier
           #:token-parser-reserved
           #:token-parser-operator
           #:token-parser-reserved-op
           #:token-parser-char-literal
           #:token-parser-string-literal
           #:token-parser-natural
           #:token-parser-integer
           #:token-parser-float
           #:token-parser-natural-or-float
           #:token-parser-decimal
           #:token-parser-hexadecimal
           #:token-parser-octal
           #:token-parser-symbol
           #:token-parser-lexeme
           #:token-parser-white-space
           #:token-parser-parens
           #:token-parser-braces
           #:token-parser-angles
           #:token-parser-brackets
           #:token-parser-semi
           #:token-parser-comma
           #:token-parser-colon
           #:token-parser-dot
           #:token-parser-semi-sep
           #:token-parser-semi-sep1
           #:token-parser-comma-sep
           #:token-parser-comma-sep1
           #:deftoken

           ;; Permutation parsing
           #:permute
           #:perm-opt
           #:perm-req

           ;; Debugging
           #:parser-trace
           #:parser-traced))

(in-package #:parsector)



(deftype function-designator ()
  '(or function symbol))

(defstruct (parse-stream (:constructor parse-stream (stream))
                         (:constructor string-parse-stream (string index end))
                         (:conc-name pstream-)
                         (:copier nil)
                         (:predicate nil))
  (stream nil)
  ;; When parsing a string, STRING is read directly from INDEX to END
  ;; instead of going through a stream.
  (string nil :type (or null simple-string) :read-only t)
  (index 0 :type fixnum)
  (end 0 :type fixnum :read-only t)
  (line 1)
  (column 0)
  ;; The one stream a string parse hands out, created on first
  ;; request and kept so it shares the parse's cursor.
  (input-stream-slot nil :type (or null stream)))

(defun save (pstream)
  "Return the position, line, and column of PSTREAM."
  (with-accessors ((stream pstream-stream)
                   (line pstream-line)
                   (column pstream-column)) pstream
    (list (if (pstream-string pstream)
              (pstream-index pstream)
              (file-position stream))
          line
          column)))

(defun rewind (pstream snapshot)
  "Set the (stream) position, line, and column of PSTREAM with the SNAPSHOT received from SAVE."
  (with-accessors ((stream pstream-stream)
                   (line pstream-line)
                   (column pstream-column)) pstream
    (destructuring-bind (position line* column*) snapshot
      (if (pstream-string pstream)
          (setf (pstream-index pstream) position)
          (file-position stream position))
      (setf line line*
            column column*)))
  pstream)

(defun advance-pstream (pstream c)
  "Update the line and column of PSTREAM given the accepted char C and return PSTREAM."
  (with-accessors ((line pstream-line)
                   (column pstream-column)) pstream
    (if (char= c #\Newline)
        (setf line (1+ line)
              column 0)
        (setf column (1+ column))))
  pstream)

(declaim (inline peek consume))

(defun peek (pstream)
  (let ((string (pstream-string pstream)))
    (if string
        (let ((index (pstream-index pstream)))
          (when (< index (pstream-end pstream))
            (schar string index)))
        (peek-char nil (pstream-stream pstream) nil))))

(defun consume (pstream)
  (let ((string (pstream-string pstream)))
    (advance-pstream pstream
                     (if string
                         (prog1 (schar string (pstream-index pstream))
                           (incf (pstream-index pstream)))
                         (read-char (pstream-stream pstream))))))

(defmacro let@ ((&rest bindings) &body body)
  "Anaphoric self-callable LET."
  (let ((names (mapcar #'first bindings))
        (values (mapcar #'second bindings)))
    `(labels ((@ ,names ,@body))
       (@ ,@values))))



;; Parser protocol

;; A parser is a function of one argument, the parse stream. It returns
;; three values: its result (or, on failure, what it expected), a status,
;; and on failure a return trace. Bit 0 of the status is set when input
;; was consumed and bit 1 when the parser failed.

(defconstant +eok+ 0 "Status of a parser that succeeded without consuming input.")
(defconstant +cok+ 1 "Status of a parser that succeeded after consuming input.")
(defconstant +efail+ 2 "Status of a parser that failed without consuming input.")
(defconstant +cfail+ 3 "Status of a parser that failed after consuming input.")

(deftype status () '(integer 0 3))

(declaim (inline succeededp consumed))

(defun succeededp (status)
  (declare (type status status))
  (< status +efail+))

(defun consumed (status)
  "Return STATUS marked as having consumed input."
  (declare (type status status))
  (logior status +cok+))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun parser-call-form (form)
    "Return a form that calls the parser FORM evaluates to. A parser named by
a constant symbol is looked up at run time, so that the compiler does not check
the call against a forward FTYPE declaration of that name."
    (if (and (consp form)
             (member (first form) '(quote function))
             (symbolp (second form)))
        `(fdefinition ',(second form))
        form)))

(defmacro with-parse ((value status &optional (trace (gensym "TRACE")))
                      (parser pstream) &body body)
  "Run PARSER on PSTREAM and evaluate BODY with its three results bound."
  `(multiple-value-bind (,value ,status ,trace) (funcall ,(parser-call-form parser) ,pstream)
     (declare (type status ,status)
              (ignorable ,value ,trace))
     ,@body))

;; Primary parsers

(defun ok (value)
  "Return a parser that consumes nothing and returns the given value."
  (lambda (pstream)
    (declare (ignore pstream))
    (values value +eok+ nil)))


(defun fail (expected &optional trace)
  "Return a parser that consumes nothing and fails, reporting the expected value."
  (lambda (pstream)
    (declare (ignore pstream))
    (values expected +efail+ trace)))


(declaim (inline char-if))
(defun char-if (predicate &optional message)
  "Return a parser that consumes a character that satisfies the given predicate."
  (check-type predicate function-designator)
  (check-type message (or string-designator null))
  (unless message
    (setf message (format nil "Satisfies ~S" predicate)))

  (lambda (pstream)
    (declare (type parse-stream pstream))
    (let ((actual (peek pstream)))
      (cond ((and actual (funcall predicate actual))
             (consume pstream)
             (values actual +cok+ nil))
            (t (values message +efail+ nil))))))

(declaim (notinline char-if))

(defun char-of (char &optional message)
  "Return a parser that consumes the given character."
  (declare (inline char-if))
  (check-type char character)
  (char-if (curry #'char= char)
           (or message (format nil "~S" char))))

(defun char-in (charbag &optional message)
  "Return a parser that consumes a character that's only in the given charbag."
  (declare (inline char-if))
  (check-type charbag sequence)
  (char-if (rcurry #'position charbag)
           (or message (format nil "One of ~S" charbag))))

(defun none-of (charbag &optional message)
  "Return a parser that consumes a character that is not in the given charbag."
  (declare (inline char-if))
  (check-type charbag sequence)
  (char-if (lambda (c) (not (find c charbag)))
           (or message (format nil "None of ~S" charbag))))

(defun string-of (string &optional message)
  "Return a parser that consumes the given simple string.
This parser may have consumed input on a failure."
  (check-type string simple-string)
  ;; Reduce to cheaper parsers on edge cases
  (when (string= string "")
    (return-from string-of (ok "")))

  (unless message
    (setf message (format nil "~S" string)))

  (let ((length (length string)))
    (lambda (pstream)
      (declare (type parse-stream pstream))
      (let* ((actual (make-string length))
             (nread (let ((input (pstream-string pstream)))
                      (if input
                          (let* ((start (pstream-index pstream))
                                 (end (min (pstream-end pstream) (+ start length))))
                            (replace actual input :start2 start :end2 end)
                            (setf (pstream-index pstream) end)
                            (- end start))
                          (read-sequence actual (pstream-stream pstream))))))
        (cond
          ((< nread length)
           (values message (if (zerop nread) +efail+ +cfail+) nil))
          ((string= string actual)
           (values actual +cok+ nil))
          (t (values message +cfail+ nil)))))))


(defun eof (&optional value)
  "Return a parser that consumes nothing and returns the given value (or nil) if the input stream is exhausted."
  (lambda (pstream)
    (declare (type parse-stream pstream))
    (if (peek pstream)
        (values "EOF" +efail+ nil)
        (values value +eok+ nil))))


;; Parser combinators

(defun flatmap (function parser)
  "Return a new parser that applies the given function to the parser's result, and then runs the parser the function returns.
This function forms the basis of stringing multiple parsers together."
  (check-type function function-designator)
  (lambda (pstream)
    (with-parse (value status trace) (parser pstream)
      (cond ((= status +eok+)
             (funcall (funcall function value) pstream))
            ((= status +cok+)
             (with-parse (value* status* trace*) ((funcall function value) pstream)
               (values value* (consumed status*) trace*)))
            (t (values value status trace))))))


(defmacro let! ((&rest bindings) &body body)
  "Return ap arser that runs all given parsers, binds them all to their variables, evaluates the body, and then runs the parser the body returns."
  (if (null bindings)
      `(progn ,@body)
      (let ((first (gensym "PARSER"))
            (pstream (gensym "PSTREAM"))
            (consumed (gensym "CONSUMED"))
            (block (gensym "LET!")))
        ;; The first parser is built once, like FLATMAP's; the later ones and
        ;; the body are evaluated on every run, in the scope of the earlier
        ;; bindings. A body of just (OK form) returns its value directly.
        `(let ((,first ,(second (first bindings))))
           (lambda (,pstream)
             (let ((,consumed +eok+))
               (declare (type status ,consumed))
               (block ,block
                 ,(reduce
                   (lambda (binding inner)
                     (destructuring-bind (name parser-form) binding
                       (let ((status (gensym "STATUS"))
                             (trace (gensym "TRACE")))
                         `(multiple-value-bind (,name ,status ,trace)
                              (funcall ,(if (eq binding (first bindings))
                                            first
                                            (parser-call-form parser-form))
                                       ,pstream)
                            (declare (type status ,status))
                            (unless (succeededp ,status)
                              (return-from ,block
                                (values ,name (logior ,status ,consumed) ,trace)))
                            (setf ,consumed (logior ,consumed ,status))
                            ,inner))))
                   bindings
                   :from-end t
                   :initial-value
                   (if (and (null (cdr body))
                            (consp (first body))
                            (eq (first (first body)) 'ok)
                            (= (length (first body)) 2))
                       `(values ,(second (first body)) ,consumed nil)
                       (let ((value (gensym "VALUE"))
                             (status (gensym "STATUS"))
                             (trace (gensym "TRACE")))
                         `(with-parse (,value ,status ,trace) ((progn ,@body) ,pstream)
                            (values ,value (logior ,status ,consumed) ,trace))))))))))))


(defun handle (parser handler)
  "Return a new parser that, on failure, applies the handler function to the parser's expected value and parse trace (as a list), and then runs the parser the handler returns.
HANDLE does not handle partial-parse failures, which can be recovered from via HANDLE-REWIND."
  (check-type handler function-designator)
  (lambda (pstream)
    (with-parse (value status trace) (parser pstream)
      (if (= status +efail+)
          (funcall (funcall handler value trace) pstream)
          (values value status trace)))))


(defun handle-rewind (parser handler)
  "Return a new parser that saves the stream's current position and, on failure, rewinds the stream, applies the handler function to the parser's expected value and parse trace (as a list), and then runs the parser the handler returns.
HANDLE-REWIND only works when the parser is given a seekable stream."
  (check-type handler function-designator)
  (lambda (pstream)
    (let ((snapshot (save pstream)))
      (with-parse (value status trace) (parser pstream)
        (cond ((= status +efail+)
               (funcall (funcall handler value trace) pstream))
              ((= status +cfail+)
               (funcall (funcall handler value trace) (rewind pstream snapshot)))
              (t (values value status trace)))))))


(defun try! (parser)
  "Return a new parser that saves the stream's current position and, on failure, rewinds the stream before passing the failure down.
TRY! only works when the parser is given a seekable stream."
  (lambda (pstream)
    (let ((snapshot (save pstream)))
      (with-parse (value status trace) (parser pstream)
        (cond ((= status +cfail+)
               (rewind pstream snapshot)
               (values value +efail+ trace))
              (t (values value status trace)))))))


(defun progn! (&rest parsers)
  "Return a parser that strings together all given parsers and returns the last parser's result."
  (if (null (rest parsers))
      (first parsers)
      (let ((parsers (coerce parsers 'simple-vector)))
        (lambda (pstream)
          (block run
          (let ((consumed +eok+)
                (result nil))
            (declare (type status consumed))
            (loop for parser across parsers
                  do (with-parse (value status trace) (parser pstream)
                       (unless (succeededp status)
                         (return-from run (values value (logior status consumed) trace)))
                       (setf consumed (logior consumed status)
                             result value)))
            (values result consumed nil)))))))


(defun prog1! (first &rest parsers)
  "Return a parser that strings together all given parsers and returns the first parser's result."
  (if parsers
      (let ((rest (apply #'progn! parsers)))
        (lambda (pstream)
          (with-parse (value status trace) (first pstream)
            (if (succeededp status)
                (with-parse (value* status* trace*) (rest pstream)
                  (if (succeededp status*)
                      (values value (logior status status*) nil)
                      (values value* (logior status status*) trace*)))
                (values value status trace)))))
      first))


(defun prog2! (first second &rest parsers)
  "Return a parser that strings together all given parsers and returns the second parser's result."
  (if parsers
      (prog1! (progn! first second)
              (apply #'progn! parsers))
      (progn! first second)))

(defun or! (&rest parsers)
  "Return a parser that tries each given parser in order (until a partial-parse failure) and returns the result of the first successful parse."
  (let ((parsers (coerce parsers 'simple-vector)))
    (lambda (pstream)
      (block run
      (let ((expected '()))
        (loop for parser across parsers
              do (with-parse (value status trace) (parser pstream)
                   (if (= status +efail+)
                       (push value expected)
                       (return-from run (values value status trace)))))
        (values (nreverse expected) +efail+ nil))))))


(defun choice (parsers)
  "Return a parser that tries each parser in the list of `parsers` in order."
  (apply #'or! parsers))

(defun between (open middle close)
  "Return a parser that consumes OPEN, then MIDDLE, then CLOSE, and returns MIDDLE's result."
  (let! ((_open open)
         (m middle)
         (_close close))
    (ok m)))

(defun collect (parser)
  "Return a parser that runs the given parser until failure, and collects all results into a list."
  (lambda (pstream)
    (let ((items '())
          (consumed +eok+))
      (declare (type status consumed))
      (loop
        (with-parse (value status trace) (parser pstream)
          (cond ((succeededp status)
                 (push value items)
                 (setf consumed (logior consumed status)))
                ((= status +efail+)
                 (return (values (nreverse items) consumed nil)))
                (t (return (values value status trace)))))))))


(defun collect1 (parser)
  "Return a parser that runs the given parser once, keeps parsing until failure, and then collects all results into a list."
  (lambda (pstream)
    (let ((items '())
          (parsed nil)
          (consumed +eok+))
      (declare (type status consumed))
      (loop
        (with-parse (value status trace) (parser pstream)
          (cond ((succeededp status)
                 (push value items)
                 (setf parsed t
                       consumed (logior consumed status)))
                ((and (= status +efail+) parsed)
                 (return (values (nreverse items) consumed nil)))
                (t (return (values value (logior status consumed) trace)))))))))


(defun many (parser)
  "Parses zero or more occurrences of PARSER. Alias for COLLECT."
  (collect parser))

(defun many1 (parser)
  "Parses one or more occurrences of PARSER. Alias for COLLECT1."
  (collect1 parser))

(defun collect-into-string (char-parser)
  "Return a parser that runs the given character parser until failure, and collects all characters into a string."
  (let! ((chars (many char-parser)))
    (ok (coerce chars 'string))))

(defun sep (value-parser sep-parser)
  "Return a parser that accepts a sequence of VALUE-PARSER input separated by SEP-PARSER input; such as values separated by commas."
  (let! ((first value-parser)
         (rest (collect (progn! sep-parser
                                value-parser))))
    (ok (list* first rest))))

(defun sep-by (value-parser sep-parser)
  "Return a parser that accepts zero or more VALUE-PARSER inputs separated by SEP-PARSER input."
  (or! (sep value-parser sep-parser) (ok '())))

(defun end-by (p sep)
  "Parse zero or more occurrences of p, separated and ended by sep."
  (collect (prog1! p sep)))

(defun end-by1 (p sep)
  "Parse one or more occurrences of p, separated and ended by sep."
  (collect1 (prog1! p sep)))

(defun parse-count (n parser)
  "Parse N occurrences of PARSER and return a list of the results."
  (if (<= n 0)
      (ok '())
      (lambda (pstream)
        (let ((items '())
              (consumed +eok+))
          (declare (type status consumed))
          (dotimes (i n (values (nreverse items) consumed nil))
            (with-parse (value status trace) (parser pstream)
              (unless (succeededp status)
                (return (values value (logior status consumed) trace)))
              (push value items)
              (setf consumed (logior consumed status))))))))


(defun many-till (parser end)
  "Return a parser that applies `parser` zero or more times until `end` succeeds.
Returns a list of the results from `parser`."
  (let ((end (try! end)))
    (lambda (pstream)
      (let ((items '())
            (consumed +eok+))
        (declare (type status consumed))
        (loop
          (with-parse (end-value end-status) (end pstream)
            (when (succeededp end-status)
              (return (values (nreverse items) (logior consumed end-status) nil)))
            (with-parse (value status trace) (parser pstream)
              (cond ((succeededp status)
                     (push value items)
                     (setf consumed (logior consumed status)))
                    ((= status +efail+)
                     (return (values (list end-value value) (logior status consumed) nil)))
                    (t (return (values value status trace)))))))))))


(defun reduce! (function parser &key initial-parser)
  "Return a parser that keeps running until failure, and reduces its results into one value.
If INITIAL-PARSER is supplied, the parser may succeed without calling FUNCTION by returning INITIAL-PARSER's response."
  (let ((initial (or initial-parser parser)))
    (lambda (pstream)
      (block run
      (with-parse (result consumed trace) (initial pstream)
        (unless (succeededp consumed)
          (return-from run (values result consumed trace)))
        (loop
          (with-parse (value status trace) (parser pstream)
            (cond ((succeededp status)
                   (setf result (funcall function result value)
                         consumed (logior consumed status)))
                  ((= status +efail+)
                   (return (values result consumed nil)))
                  (t (return (values value status trace)))))))))))


(defun skip (parser)
  "Parse and pretend no input was consumed."
  (lambda (pstream)
    (with-parse (value status trace) (parser pstream)
      (values value (logand status 2) trace))))


(defun skip-many (parser)
  "Keep parsing until failure and pretend no input was consumed."
  (lambda (pstream)
    (loop
      (with-parse (value status) (parser pstream)
        (unless (succeededp status)
          (return (values nil +eok+ nil)))))))


(defun optional (parser)
  "Return a parser that tries the given parser, and returns its result on success, or NIL on an empty failure.
Uses TRY! to ensure backtracking on partial matches."
  (or! (try! parser) (ok nil)))

(defun lookahead (parser)
  "Return a parser that runs the given parser without consuming any input.
Requires a seekable stream."
  (lambda (pstream)
    (let ((snapshot (save pstream)))
      (with-parse (value status trace) (parser pstream)
        (cond ((succeededp status)
               (rewind pstream snapshot)
               (values value +eok+ nil))
              ((= status +efail+)
               (values value status trace))
              (t (rewind pstream snapshot)
                 (values value +efail+ trace)))))))


(defun not-followed-by (parser)
  "Return a parser that succeeds if the given parser fails, and fails if it succeeds.
This parser never consumes input. Requires a seekable stream."
  (lambda (pstream)
    (let ((snapshot (save pstream)))
      (with-parse (value status) (parser pstream)
        (rewind pstream snapshot)
        (if (succeededp status)
            (values "something else" +efail+ nil)
            (values nil +eok+ nil))))))


(defun chainl (p op default)
  "Like chainl1, but returns DEFAULT if p does not parse at all."
  (or! (chainl1 p op) (ok default)))

(defun chainl1 (p op)
  "Parse one or more occurrences of `p`, separated by `op`.
Returns a value obtained by a left-associative application of all functions
returned by `op` to the values returned by `p`."
  (let! ((x p) ; parse initial value
         (f-y-pairs (collect (let! ((f op) ; parse operator (returns a function)
                                    (y p))  ; parse next operand (returns a value)
                               (ok (list f y)))))) ; return a list (function function value)
    (ok (reduce (lambda (acc pair)
                  (funcall (first pair) acc (second pair)))
                f-y-pairs
                :initial-value x))))

(defun chainr (p op default)
  "Like chainr1, but returns DEFAULT if p does not parse at all."
  (or! (chainr1 p op) (ok default)))

(defun chainr1 (p op)
  "Parse one or more occurrences of `p`, separated by `op`.
Returns a value obtained by a right-associative application of all functions
returned by `op` to the values returned by `p`."
  (labels ((chainr1-p-recursive ()
             (let! ((x p)
                    (f-y-parser (optional (let! ((f op)
                                                  (y (chainr1-p-recursive)))
                                            (ok (funcall f x y))))))
               (ok (if f-y-parser f-y-parser x)))))
    (chainr1-p-recursive)))


;; Toplevel parsers

(defun digit (&optional (radix 10))
  "Consume and return the number value of a digit."
  (check-type radix (integer 2 36))
  (let! ((d (char-if (rcurry #'digit-char-p radix))))
    (ok (digit-char-p d radix))))

(defun natural (&optional (radix 10))
  "Consume and return a natural number."
  (check-type radix (integer 2 36))
  (reduce! (lambda (number d)
             (+ (* number radix) d))
           (digit radix)))

(defun any-char ()
  "Parses any single character."
  (char-if (constantly t) "any character"))

(defun a-space ()
  "Parses a single whitespace character."
  (char-if #'whitespacep "space"))

(defun spaces ()
  "Parses zero or more whitespace characters, discarding them."
  (skip-many (a-space)))

(defun newline ()
  "Parses a newline character."
  (char-of #\Newline "newline"))

(defun tab ()
  "Parses a tab character."
  (char-of #\Tab "tab"))

(defun upper ()
  "Parses an uppercase letter."
  (char-if #'upper-case-p "uppercase letter"))

(defun lower ()
  "Parses a lowercase letter."
  (char-if #'lower-case-p "lowercase letter"))

(defun alpha-num ()
  "Parses an alphanumeric character."
  (char-if #'alphanumericp "letter or digit"))

(defun letter ()
  "Parses an alphabetic character."
  (char-if #'alpha-char-p "letter"))

(defun hex-digit ()
  "Parses a hexadecimal digit."
  (digit 16))

(defun oct-digit ()
  "Parses an octal digit."
  (digit 8))

(defun crlf ()
  "Parses a carriage return followed by a newline."
  (string-of (format nil "~C~C" #\Return #\Newline) "crlf"))

(defun end-of-line ()
  "Parses a newline or a carriage return-newline sequence."
  (or! (newline) (crlf)))

(defun sign ()
  "Parses a '+' or '-' character."
  (or! (char-of #\+) (char-of #\-)))

(defun an-integer ()
  "Parses a signed integer."
  (let! ((s (optional (sign)))
         (n (natural)))
    (ok (if (and s (char= s #\-))
            (- n)
            n))))

(defun a-digit-char ()
  "Parses a digit character (0-9) and returns the character."
  (char-if #'digit-char-p "digit"))

(defun digits1 ()
  "Parse one or more digits and return as a string."
  (let! ((chars (many1 (a-digit-char))))
    (ok (coerce chars 'string))))

(defun a-float ()
  "Parses a floating-point number."
  (let! ((s (optional (sign)))
         (n (digits1)))
    (let! ((f (optional (let! ((_dot (char-of #\.))
                               (frac (digits1)))
                          _dot  ; suppress unused warning
                          (ok frac))))
           (e (optional (let! ((_e-char (char-in "eE"))
                               (e-sign (optional (sign)))
                               (e-val (digits1)))
                          _e-char  ; suppress unused warning
                          (ok (concatenate 'string "e" (if e-sign (string e-sign) "") e-val))))))
      (if (and (not f) (not e))
          (fail "a-float")
          (let ((str (concatenate 'string (if s (string s) "") n (if f (concatenate 'string "." f) "") (or e ""))))
            (ok (read-from-string str)))))))

;; Misc. helpers

(defun whitespacep (char)
  "Return T if CHAR is a whitespace character."
  (member char '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)
          :test #'char=))

;;; ============================================================
;;; New Parsec-compatible combinators
;;; ============================================================

;; Error labeling

(defun label (parser message)
  "Return a parser that, on failure without consuming input, replaces the expected message with MESSAGE.
This is the equivalent of Parsec's <?> operator."
  (check-type message string)
  (lambda (pstream)
    (with-parse (value status trace) (parser pstream)
      (if (= status +efail+)
          (values message +efail+ trace)
          (values value status trace)))))


(defun unexpected (message)
  "Return a parser that always fails with an 'unexpected' message.
Use this to report what was found rather than what was expected."
  (check-type message string)
  (lambda (pstream)
    (declare (ignore pstream))
    (values (format nil "unexpected ~A" message) +efail+ nil)))


;; Option combinator

(defun option (default parser)
  "Return a parser that tries PARSER and returns its result on success, or DEFAULT on empty failure.
Unlike OPTIONAL which returns NIL, this returns a user-specified default value."
  (or! parser (ok default)))

;; Separator combinators

(defun sep-end-by (value-parser sep-parser)
  "Parse zero or more occurrences of VALUE-PARSER separated by SEP-PARSER, with optional trailing separator.
Handles both 'a,b,c' and 'a,b,c,' equally."
  (or! (sep-end-by1 value-parser sep-parser)
       (ok '())))

(defun sep-end-by1 (value-parser sep-parser)
  "Parse one or more occurrences of VALUE-PARSER separated by SEP-PARSER, with optional trailing separator."
  (let! ((first value-parser)
         (rest (collect (try! (progn! sep-parser value-parser))))
         (_ (optional sep-parser)))
    (ok (cons first rest))))

;; Skip combinator

(defun skip-many1 (parser)
  "Parse one or more occurrences of PARSER, discarding results. Pretend no input was consumed."
  (progn! (skip parser)
          (skip-many parser)))

;;; ============================================================
;;; Parser state access
;;; ============================================================

(defun get-position ()
  "Return a parser that returns the current stream position as a list (position line column)."
  (lambda (pstream)
    (values (save pstream) +eok+ nil)))


(defun get-line ()
  "Return a parser that returns the current line number (1-based)."
  (lambda (pstream)
    (values (pstream-line pstream) +eok+ nil)))


(defun get-column ()
  "Return a parser that returns the current column number (0-based)."
  (lambda (pstream)
    (values (pstream-column pstream) +eok+ nil)))


(defun get-input ()
  "Return a parser that returns the underlying stream."
  (lambda (pstream)
    (values (pstream-input-stream pstream) +eok+ nil)))


;;; ============================================================
;;; Expression parser
;;; ============================================================

;; Associativity specifiers
(defconstant +assoc-left+ :left
  "Left associativity for operators.")
(defconstant +assoc-right+ :right
  "Right associativity for operators.")
(defconstant +assoc-none+ :none
  "No associativity for operators.")

;; For convenience in defpackage exports
(defun assoc-left () +assoc-left+)
(defun assoc-right () +assoc-right+)
(defun assoc-none () +assoc-none+)

(defstruct (operator (:constructor nil)
                     (:copier nil)
                     (:predicate nil))
  "Base structure for expression operators.")

(defstruct (infix-op (:include operator)
                     (:constructor make-infix (parser assoc))
                     (:copier nil)
                     (:predicate infix-op-p))
  "An infix binary operator with associativity."
  parser
  assoc)

(defstruct (prefix-op (:include operator)
                      (:constructor make-prefix (parser))
                      (:copier nil)
                      (:predicate prefix-op-p))
  "A prefix unary operator."
  parser)

(defstruct (postfix-op (:include operator)
                       (:constructor make-postfix (parser))
                       (:copier nil)
                       (:predicate postfix-op-p))
  "A postfix unary operator."
  parser)

;; Convenience constructors matching Parsec's API
(defun infix (parser assoc)
  "Create an infix operator. PARSER should return a binary function.
ASSOC should be +assoc-left+, +assoc-right+, or +assoc-none+."
  (make-infix parser assoc))

(defun prefix (parser)
  "Create a prefix operator. PARSER should return a unary function."
  (make-prefix parser))

(defun postfix (parser)
  "Create a postfix operator. PARSER should return a unary function."
  (make-postfix parser))

(defun build-expression-parser (operators term)
  "Build an expression parser from an operator table and a term parser.

OPERATORS is a list of operator lists, ordered from highest to lowest precedence.
Each operator list contains operators at the same precedence level.
Operators are created with INFIX, PREFIX, or POSTFIX.

TERM is a parser for the atomic terms of the expression.

Example:
  (build-expression-parser
    (list
      (list (prefix (progn! (char-of #\\-) (ok #'negate))))
      (list (infix (progn! (char-of #\\*) (ok #'*)) +assoc-left+)
            (infix (progn! (char-of #\\/) (ok #'/)) +assoc-left+))
      (list (infix (progn! (char-of #\\+) (ok #'+)) +assoc-left+)
            (infix (progn! (char-of #\\-) (ok #'-)) +assoc-left+)))
    number)"
  ;; Build from highest precedence to lowest - each level uses the previous
  ;; level as its term parser, so higher precedence binds tighter
  (reduce (lambda (term ops) (make-level-parser ops term))
          operators
          :initial-value term))

(defun make-level-parser (ops term)
  "Create a parser for one precedence level with operators OPS and sub-expression parser TERM."
  (let ((prefix-ops (remove-if-not #'prefix-op-p ops))
        (postfix-ops (remove-if-not #'postfix-op-p ops))
        (infix-ops (remove-if-not #'infix-op-p ops)))
    (let ((prefix-p (if prefix-ops
                        (option #'identity (choice (mapcar #'prefix-op-parser prefix-ops)))
                        (ok #'identity)))
          (postfix-p (if postfix-ops
                         (option #'identity (choice (mapcar #'postfix-op-parser postfix-ops)))
                         (ok #'identity))))
      (if infix-ops
          (make-infix-level-parser infix-ops prefix-p postfix-p term)
          ;; No infix operators, just apply prefix and postfix
          (let! ((pre prefix-p)
                 (x term)
                 (post postfix-p))
            (ok (funcall post (funcall pre x))))))))

(defun make-infix-level-parser (infix-ops prefix-p postfix-p term)
  "Create a parser for a precedence level with infix operators."
  (let* ((left-ops (remove-if-not (lambda (op) (eq (infix-op-assoc op) +assoc-left+)) infix-ops))
         (right-ops (remove-if-not (lambda (op) (eq (infix-op-assoc op) +assoc-right+)) infix-ops))
         (none-ops (remove-if-not (lambda (op) (eq (infix-op-assoc op) +assoc-none+)) infix-ops))
         ;; Parser for a single term with prefix/postfix
         (term-with-fix (let! ((pre prefix-p)
                               (x term)
                               (post postfix-p))
                          (ok (funcall post (funcall pre x))))))
    (cond
      ;; Only left-associative operators
      ((and left-ops (null right-ops) (null none-ops))
       (let ((op-parser (choice (mapcar #'infix-op-parser left-ops))))
         (chainl1 term-with-fix op-parser)))
      ;; Only right-associative operators
      ((and right-ops (null left-ops) (null none-ops))
       (let ((op-parser (choice (mapcar #'infix-op-parser right-ops))))
         (chainr1 term-with-fix op-parser)))
      ;; Only non-associative operators
      ((and none-ops (null left-ops) (null right-ops))
       (let ((op-parser (choice (mapcar #'infix-op-parser none-ops))))
         (let! ((x term-with-fix)
                (rest (optional (let! ((op op-parser)
                                       (y term-with-fix))
                                  (ok (list op y))))))
           (if rest
               (ok (funcall (first rest) x (second rest)))
               (ok x)))))
      ;; Mixed associativity - handle them all
      (t
       (let ((all-op-parsers (mapcar #'infix-op-parser infix-ops)))
         ;; Fall back to left-associative behavior for mixed
         (chainl1 term-with-fix (choice all-op-parsers)))))))

;;; ============================================================
;;; Token/Lexer support
;;; ============================================================

(defstruct (language-def (:constructor make-language-def)
                         (:copier nil))
  "Definition of a language for token parsing."
  (comment-start "" :type string)
  (comment-end "" :type string)
  (comment-line "" :type string)
  (nested-comments nil :type boolean)
  (ident-start nil)           ; parser for identifier start char
  (ident-letter nil)          ; parser for identifier continuation
  (op-start nil)              ; parser for operator start char
  (op-letter nil)             ; parser for operator continuation
  (reserved-names nil :type list)
  (reserved-op-names nil :type list)
  (case-sensitive t :type boolean))

(defstruct (token-parser (:constructor %make-token-parser)
                         (:copier nil))
  "A collection of token parsers generated from a language definition."
  identifier
  reserved
  operator
  reserved-op
  char-literal
  string-literal
  natural
  integer
  float
  natural-or-float
  decimal
  hexadecimal
  octal
  symbol
  lexeme
  white-space
  parens
  braces
  angles
  brackets
  semi
  comma
  colon
  dot
  semi-sep
  semi-sep1
  comma-sep
  comma-sep1)

(defun make-token-parser (lang-def)
  "Create a token parser from a language definition.
Returns a TOKEN-PARSER structure with parser functions for common token types."
  (let* ((white-space (make-white-space-parser lang-def))
         (lexeme-fn (lambda (p)
                      (prog1! p white-space)))
         (symbol-fn (lambda (s)
                      (funcall lexeme-fn (string-of s)))))
    ;; Build individual parsers
    (let ((semi (funcall symbol-fn ";"))
          (comma (funcall symbol-fn ","))
          (colon (funcall symbol-fn ":"))
          (dot (funcall symbol-fn ".")))
      (%make-token-parser
       :identifier (make-identifier-parser lang-def lexeme-fn)
       :reserved (lambda (name) (make-reserved-parser lang-def name lexeme-fn))
       :operator (make-operator-parser lang-def lexeme-fn)
       :reserved-op (lambda (name) (make-reserved-op-parser lang-def name lexeme-fn))
       :char-literal (funcall lexeme-fn (make-char-literal-parser))
       :string-literal (funcall lexeme-fn (make-string-literal-parser))
       :natural (funcall lexeme-fn (natural))
       :integer (funcall lexeme-fn (an-integer))
       :float (funcall lexeme-fn (a-float))
       :natural-or-float (funcall lexeme-fn (or! (try! (a-float)) (an-integer)))
       :decimal (funcall lexeme-fn (natural 10))
       :hexadecimal (funcall lexeme-fn (progn! (string-of "0x") (natural 16)))
       :octal (funcall lexeme-fn (progn! (string-of "0o") (natural 8)))
       :symbol symbol-fn
       :lexeme lexeme-fn
       :white-space white-space
       :parens (lambda (p) (between (funcall symbol-fn "(") p (funcall symbol-fn ")")))
       :braces (lambda (p) (between (funcall symbol-fn "{") p (funcall symbol-fn "}")))
       :angles (lambda (p) (between (funcall symbol-fn "<") p (funcall symbol-fn ">")))
       :brackets (lambda (p) (between (funcall symbol-fn "[") p (funcall symbol-fn "]")))
       :semi semi
       :comma comma
       :colon colon
       :dot dot
       :semi-sep (lambda (p) (sep-by p semi))
       :semi-sep1 (lambda (p) (sep p semi))
       :comma-sep (lambda (p) (sep-by p comma))
       :comma-sep1 (lambda (p) (sep p comma))))))

(defun make-white-space-parser (lang-def)
  "Create a parser that skips whitespace and comments."
  (let ((line-comment (language-def-comment-line lang-def))
        (block-start (language-def-comment-start lang-def))
        (block-end (language-def-comment-end lang-def)))
    (skip-many
     (or! (a-space)
          (if (and line-comment (plusp (length line-comment)))
              (progn! (string-of line-comment)
                      (skip-many (char-if (lambda (c) (char/= c #\Newline))))
                      (or! (newline) (eof)))
              (fail ""))
          (if (and block-start (plusp (length block-start)))
              (make-block-comment-parser block-start block-end
                                         (language-def-nested-comments lang-def))
              (fail ""))))))

(defun make-block-comment-parser (start end nested)
  "Create a parser for block comments."
  (declare (ignore nested)) ; Simplified: not handling nested comments yet
  (progn! (string-of start)
          (many-till (any-char) (string-of end))))

(defun make-identifier-parser (lang-def lexeme-fn)
  "Create an identifier parser."
  (let ((ident-start (or (language-def-ident-start lang-def) (letter)))
        (ident-letter (or (language-def-ident-letter lang-def) (or! (alpha-num) (char-of #\_)))))
    (funcall lexeme-fn
             (let! ((c ident-start)
                    (cs (collect-into-string (collect ident-letter))))
               (let ((name (concatenate 'string (string c) cs)))
                 (if (member name (language-def-reserved-names lang-def)
                             :test (if (language-def-case-sensitive lang-def)
                                       #'string=
                                       #'string-equal))
                     (fail (format nil "reserved word ~S used as identifier" name))
                     (ok name)))))))

(defun make-reserved-parser (lang-def name lexeme-fn)
  "Create a parser for a specific reserved word."
  (let ((ident-letter (or (language-def-ident-letter lang-def) (or! (alpha-num) (char-of #\_)))))
    (funcall lexeme-fn
             (try! (progn! (if (language-def-case-sensitive lang-def)
                               (string-of name)
                               ;; Case insensitive matching would need more work
                               (string-of name))
                           (not-followed-by ident-letter))))))

(defun make-operator-parser (lang-def lexeme-fn)
  "Create an operator parser."
  (let ((op-start (or (language-def-op-start lang-def)
                      (char-in "!#$%&*+./<=>?@\\^|-~")))
        (op-letter (or (language-def-op-letter lang-def)
                       (char-in "!#$%&*+./<=>?@\\^|-~"))))
    (funcall lexeme-fn
             (let! ((c op-start)
                    (cs (collect-into-string (collect op-letter))))
               (let ((name (concatenate 'string (string c) cs)))
                 (if (member name (language-def-reserved-op-names lang-def) :test #'string=)
                     (fail (format nil "reserved operator ~S used as operator" name))
                     (ok name)))))))

(defun make-reserved-op-parser (lang-def name lexeme-fn)
  "Create a parser for a specific reserved operator."
  (let ((op-letter (or (language-def-op-letter lang-def)
                       (char-in "!#$%&*+./<=>?@\\^|-~"))))
    (funcall lexeme-fn
             (try! (progn! (string-of name)
                           (not-followed-by op-letter))))))

(defun make-char-literal-parser ()
  "Create a character literal parser."
  (between (char-of #\')
           (or! (progn! (char-of #\\) (escape-char))
                (char-if (lambda (c) (and (char/= c #\') (char/= c #\\)))))
           (char-of #\')))

(defun escape-char ()
  "Parse an escape character."
  (or! (progn! (char-of #\n) (ok #\Newline))
       (progn! (char-of #\t) (ok #\Tab))
       (progn! (char-of #\r) (ok #\Return))
       (progn! (char-of #\\) (ok #\\))
       (progn! (char-of #\') (ok #\'))
       (progn! (char-of #\") (ok #\"))
       (progn! (char-of #\0) (ok #\Null))))

(defun make-string-literal-parser ()
  "Create a string literal parser."
  (between (char-of #\")
           (let! ((chars (many (or! (progn! (char-of #\\) (escape-char))
                                   (char-if (lambda (c) (and (char/= c #\") (char/= c #\\))))))))
             (ok (coerce chars 'string)))
           (char-of #\")))

(defmacro deftoken (name lang-def accessor)
  "Define a function NAME that returns the ACCESSOR parser from a token-parser."
  `(defun ,name ()
     (,accessor ,lang-def)))

;;; ============================================================
;;; Permutation parsing
;;; ============================================================

(defstruct (perm-parser (:constructor %make-perm-parser)
                        (:copier nil))
  "A permutation parser that can parse elements in any order."
  ;; List of (parser . required-p) pairs
  parsers
  ;; Function to combine results
  combiner)

(defun perm-req (parser)
  "Create a required element for a permutation parser."
  (cons parser t))

(defun perm-opt (default parser)
  "Create an optional element for a permutation parser with a default value."
  (cons (cons default parser) nil))

(defun permute (&rest elements)
  "Create a parser that parses all ELEMENTS in any order.
Each element is created with PERM-REQ (required) or PERM-OPT (optional with default).
Returns a list of results in the order the elements were specified.

Example:
  (permute (perm-req name-parser)
           (perm-opt 0 age-parser)
           (perm-req id-parser))
  ;; Parses name, age (optional), and id in any order
  ;; Returns (name-value age-value id-value)"
  (if (null elements)
      (ok '())
      (let ((n (length elements)))
        (labels ((get-parser (elem)
                   (if (cdr elem) (car elem) (cdar elem)))
                 (get-default (elem)
                   (if (cdr elem) nil (caar elem)))
                 (is-required (elem)
                   (cdr elem))
                 (try-elements (remaining-indices results)
                   (if (null remaining-indices)
                       ;; All done, return results in original order
                       (ok (loop for i from 0 below n
                                 collect (cdr (assoc i results))))
                       ;; Try to parse one of the remaining elements
                       (let ((parsers
                               (loop for idx in remaining-indices
                                     for elem = (nth idx elements)
                                     collect
                                     (let ((i idx)
                                           (e elem))
                                       (let! ((val (try! (get-parser e))))
                                         (try-elements
                                          (remove i remaining-indices)
                                          (acons i val results)))))))
                         ;; Check if all remaining are optional
                         (let ((all-optional (every (lambda (idx)
                                                      (not (is-required (nth idx elements))))
                                                    remaining-indices)))
                           (if all-optional
                               ;; Can succeed with defaults for remaining
                               (apply #'or!
                                      (append parsers
                                              (list (ok (loop for i from 0 below n
                                                              collect (or (cdr (assoc i results))
                                                                          (get-default (nth i elements))))))))
                               ;; Must parse at least one
                               (if parsers
                                   (apply #'or! parsers)
                                   (fail "permutation element"))))))))
          (try-elements (loop for i from 0 below n collect i) '())))))

;;; ============================================================
;;; Debugging combinators
;;; ============================================================

(defun parser-trace (label)
  "Return a parser that prints the current parse position and remaining input.
Useful for debugging. This parser always succeeds and consumes no input."
  (lambda (pstream)
    (format *trace-output* "~&[~A] line ~D, column ~D: next char = ~S~%"
            label
            (pstream-line pstream)
            (pstream-column pstream)
            (peek pstream))
    (values nil +eok+ nil)))


(defun parser-traced (label parser)
  "Return a parser that traces PARSER's execution.
Prints when the parser starts and whether it succeeds or fails."
  (lambda (pstream)
    (format *trace-output* "~&[~A] entering at line ~D, column ~D~%"
            label (pstream-line pstream) (pstream-column pstream))
    (with-parse (value status trace) (parser pstream)
      (format *trace-output*
              (cond ((= status +eok+) "~&[~A] succeeded (no consume) with ~S~%")
                    ((= status +cok+) "~&[~A] succeeded (consumed) with ~S~%")
                    ((= status +efail+) "~&[~A] failed (no consume), expected ~S~%")
                    (t "~&[~A] failed (consumed), expected ~S~%"))
              label value)
      (values value status trace))))


;;; ============================================================
;;; Macro for defining named parsers with tracing
;;; ============================================================

(defmacro defparser (name () &body (form))
  "Define a parser as a function. It can then be referenced as a function designator."
  `(progn
     (declaim (ftype (function (parse-stream) (values t status list &optional)) ,name))
     (let ((parser ,form))
       (defun ,name (pstream)
       (let ((line (pstream-line pstream))
             (column (pstream-column pstream)))
         (with-parse (value status trace) (parser pstream)
           (if (succeededp status)
               (values value status trace)
               (values value status (cons (list ',name line column) trace)))))))))


;; Continuation-passing parsers

(defun cps-parser (function)
  "Return a parser that runs FUNCTION, a parser written in parsector's earlier
continuation-passing style. FUNCTION is called with the parse stream and four
continuations: EOK and COK take the stream and a value (success without and
with consuming input), and EFAIL and CFAIL take the stream, what was expected,
and a return trace (failure without and with consuming input). FUNCTION must
return what the continuation it calls returns."
  (check-type function function-designator)
  (flet ((success (status)
           (lambda (pstream value)
             (declare (ignore pstream))
             (values value status nil)))
         (failure (status)
           (lambda (pstream expected trace)
             (declare (ignore pstream))
             (values expected status trace))))
    (let ((eok (success +eok+))
          (cok (success +cok+))
          (efail (failure +efail+))
          (cfail (failure +cfail+)))
      (lambda (pstream)
        (funcall function pstream eok cok efail cfail)))))

(defun call-with-continuations (parser pstream eok cok efail cfail)
  "Run PARSER on PSTREAM and return what the continuation for its outcome
returns. EOK and COK are called with the stream and the value; EFAIL and CFAIL
with the stream, what was expected, and the return trace. This lets code
written in the earlier continuation-passing style run any parser."
  (with-parse (value status trace) (parser pstream)
    (cond ((= status +eok+) (funcall eok pstream value))
          ((= status +cok+) (funcall cok pstream value))
          ((= status +efail+) (funcall efail pstream value trace))
          (t (funcall cfail pstream value trace)))))


;;; ============================================================
;;; Top-level evaluation and error handling
;;; ============================================================

(define-condition parser-error (stream-error)
  ((line :initarg :line :reader parser-error-line :type integer
         :documentation "The (1-based) line number at which the parser failed")
   (column :initarg :column :reader parser-error-column :type integer
           :documentation "The (0-based) column number at which the parser failed")
   (position :initarg :position :reader parser-error-position
             :documentation "The position at which the parser failed: the string index on a string parse, the file-position on a stream parse")
   (expected :initarg :expected :reader parser-error-expected
             :documentation "An object describing what the parser expected to read")
   (return-trace :initarg :return-trace :reader parser-error-return-trace
                 :documentation "A list of (name line column) objects detailing the state of the parser when it failed"))
  (:report (lambda (condition stream)
             (with-accessors ((err-stream stream-error-stream)
                              (line parser-error-line)
                              (column parser-error-column)
                              (expected parser-error-expected)) condition
               (format stream "~A:~D:~D: Expected ~A on ~S"
                       (ignore-errors (pathname err-stream))
                       line
                       column
                       expected
                       err-stream))))
  (:documentation
    "If a parser fails to read text, it signals a parser-error, containing a stream,
its expected value, and a return trace of parsers."))

(defun pstream-position (pstream)
  "The parse's position: the string index on a string parse, the
file-position on a stream parse. The same position get-position
answers, filled from the parse's own cursor."
  (if (pstream-string pstream)
      (pstream-index pstream)
      (ignore-errors (file-position (pstream-stream pstream)))))

(defun pstream-input-stream (pstream)
  "Return PSTREAM's stream. On a string parse, at most one stream
is created per parse, on first request, positioned at the parse's
current index and spanning to END; it is kept on the pstream so
reading from it and advancing the parse share the same cursor."
  (or (pstream-input-stream-slot pstream)
      (pstream-stream pstream)
      (let ((stream (make-string-input-stream (pstream-string pstream)
                                              (pstream-index pstream)
                                              (pstream-end pstream))))
        (setf (pstream-input-stream-slot pstream) stream)
        stream)))

(defun signal-failure (pstream expected return-trace)
  "Signal an error depending on the given fail."
  (with-accessors ((line pstream-line)
                   (column pstream-column)) pstream
    (error 'parser-error
           :stream (pstream-input-stream pstream)
           :line line
           :column column
           :expected expected
           :return-trace return-trace
           :position (pstream-position pstream))))

(defun parse (parser stream &key (start 0) end)
  "Run a parser through a given stream and raise any failures as a PARSER-ERROR.
STREAM may also be a string, which is read directly from START to END and
is faster than a string stream; the index where parsing stopped is then
returned as a second value."
  (check-type parser function-designator)
  (check-type stream (or stream string))
  (if (streamp stream)
      (progn
        (when (or (/= start 0) end)
          (error "~S does not accept :start or :end with a stream" 'parse))
        (let ((pstream (parse-stream stream)))
          (with-parse (value status trace) (parser pstream)
            (if (succeededp status)
                value
                (signal-failure pstream value trace)))))
      (let* ((string (coerce stream 'simple-string))
             (end (or end (length string))))
        (unless (and (integerp start) (>= start 0) (<= start (length string)))
          (error ":START ~S is not within the string (0..~D)" start (length string)))
        (unless (and (integerp end) (>= end start) (<= end (length string)))
          (error ":END ~S is not a valid end for a string of length ~D (START ~D)" end (length string) start))
        (let ((pstream (string-parse-stream string start end)))
          (with-parse (value status trace) (parser pstream)
            (if (succeededp status)
                (values value (pstream-index pstream))
                (signal-failure pstream value trace)))))))
