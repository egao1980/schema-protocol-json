(in-package #:schema-protocol-json)

;;; ECMA-262 (u flag) patterns on cl-ppcre.
;;;
;;; JSON Schema patterns are ECMA-262 regular expressions. cl-ppcre is
;;; Perl-flavoured, so the pattern is rewritten first:
;;;   \d \w \s \b and their negations  → ASCII / ECMA sets
;;;   .                                → any char but line terminators
;;;   $                                → end of input (Perl $ also matches before a final newline)
;;;   \uXXXX, \u{X…}, surrogate pairs  → the code point
;;;   \cX, \0, \v                      → the control character
;;;   \p{…} / \P{…}                    → a Unicode property predicate (see *REGEX-PROPERTY-RESOLVER*)
;;; Not translated: lookbehind with backreferences, ECMA-only quantifier edge cases.

(defparameter +ecma-space-chars+
  (coerce (mapcar #'code-char
                  '(#x9 #xA #xB #xC #xD #x20 #xA0 #x1680 #x2000 #x2001 #x2002 #x2003
                    #x2004 #x2005 #x2006 #x2007 #x2008 #x2009 #x200A #x2028 #x2029
                    #x202F #x205F #x3000 #xFEFF))
          'string))

(defun %hex-char (code stream)
  "Write code point CODE as a literal for cl-ppcre (escaped when special)."
  (let ((c (code-char code)))
    (when (find c "\\^$.|?*+()[]{}-/")
      (write-char #\\ stream))
    (write-char c stream)))

(defun %class-items (kind stream)
  "Write the members (no brackets) of ECMA class KIND (#\\d #\\w #\\s)."
  (ecase kind
    (#\d (write-string "0-9" stream))
    (#\w (write-string "a-zA-Z0-9_" stream))
    (#\s (loop for c across +ecma-space-chars+ do (%hex-char (char-code c) stream)))))

(defparameter +general-categories+
  '(("L" :lu :ll :lt :lm :lo) ("Letter" :lu :ll :lt :lm :lo)
    ("LC" :lu :ll :lt) ("Cased_Letter" :lu :ll :lt)
    ("Lu" :lu) ("Uppercase_Letter" :lu) ("Ll" :ll) ("Lowercase_Letter" :ll)
    ("Lt" :lt) ("Titlecase_Letter" :lt) ("Lm" :lm) ("Modifier_Letter" :lm)
    ("Lo" :lo) ("Other_Letter" :lo)
    ("M" :mn :mc :me) ("Mark" :mn :mc :me) ("Combining_Mark" :mn :mc :me)
    ("Mn" :mn) ("Nonspacing_Mark" :mn) ("Mc" :mc) ("Spacing_Mark" :mc)
    ("Me" :me) ("Enclosing_Mark" :me)
    ("N" :nd :nl :no) ("Number" :nd :nl :no)
    ("Nd" :nd) ("Decimal_Number" :nd) ("digit" :nd)
    ("Nl" :nl) ("Letter_Number" :nl) ("No" :no) ("Other_Number" :no)
    ("P" :pc :pd :ps :pe :pi :pf :po) ("Punctuation" :pc :pd :ps :pe :pi :pf :po)
    ("punct" :pc :pd :ps :pe :pi :pf :po)
    ("Pc" :pc) ("Connector_Punctuation" :pc) ("Pd" :pd) ("Dash_Punctuation" :pd)
    ("Ps" :ps) ("Open_Punctuation" :ps) ("Pe" :pe) ("Close_Punctuation" :pe)
    ("Pi" :pi) ("Initial_Punctuation" :pi) ("Pf" :pf) ("Final_Punctuation" :pf)
    ("Po" :po) ("Other_Punctuation" :po)
    ("S" :sm :sc :sk :so) ("Symbol" :sm :sc :sk :so)
    ("Sm" :sm) ("Math_Symbol" :sm) ("Sc" :sc) ("Currency_Symbol" :sc)
    ("Sk" :sk) ("Modifier_Symbol" :sk) ("So" :so) ("Other_Symbol" :so)
    ("Z" :zs :zl :zp) ("Separator" :zs :zl :zp)
    ("Zs" :zs) ("Space_Separator" :zs) ("Zl" :zl) ("Line_Separator" :zl)
    ("Zp" :zp) ("Paragraph_Separator" :zp)
    ("C" :cc :cf :cs :co :cn) ("Other" :cc :cf :cs :co :cn)
    ("Cc" :cc) ("Control" :cc) ("cntrl" :cc) ("Cf" :cf) ("Format" :cf)
    ("Cs" :cs) ("Surrogate" :cs) ("Co" :co) ("Private_Use" :co)
    ("Cn" :cn) ("Unassigned" :cn))
  "ECMA-262 General_Category names (long, short, aliases) → categories.")

(defun %unicode-backend-p ()
  (or unicode-protocol:*unicode-backend* (unicode-protocol:default-unicode-backend)))

(defun %unicode-unavailable (feature)
  "Signal that FEATURE needs a Unicode backend. Returns what USE-VALUE supplies."
  (restart-case (error 'json-schema-unicode-unavailable :feature feature)
    (use-value (value)
      :report "Supply the answer (for \\p{…}, a predicate of a character)."
      :interactive (lambda ()
                     (format *query-io* "Value (evaluated): ")
                     (finish-output *query-io*)
                     (list (eval (read *query-io*))))
      value)))

(defun %split-property (name)
  "\\p{KEY=VALUE} or \\p{VALUE} → (values key-or-NIL value)."
  (let ((eq (position #\= name)))
    (values (and eq (subseq name 0 eq))
            (if eq (subseq name (1+ eq)) name))))

(defun %property-categories (name)
  "The General_Category keywords \\p{NAME} stands for, or NIL. Needs no backend."
  (multiple-value-bind (key value) (%split-property name)
    (when (or (null key) (member key '("General_Category" "gc") :test #'string=))
      (cdr (assoc value +general-categories+ :test #'string=)))))

(defun %property-predicate (name)
  "\\p{NAME} → predicate through unicode-protocol (General_Category, Script).
Without a Unicode backend signals JSON-SCHEMA-UNICODE-UNAVAILABLE."
  (multiple-value-bind (key value) (%split-property name)
    (let ((cats (%property-categories name))
          (script-p (member key '("Script" "sc" "Script_Extensions" "scx") :test #'equal)))
      (cond
        ((not (or cats script-p)) nil)
        ((not (%unicode-backend-p))
         (%unicode-unavailable (format nil "\\p{~A}" name)))
        (cats
         (lambda (ch)
           (member (unicode-protocol:general-category ch) cats)))
        (t
         (let ((script (find-symbol (string-upcase (substitute #\- #\_ value)) :keyword)))
           ;; never intern a name from a schema (#33); unknown → NIL → pattern error
           (when script
             (lambda (ch)
               (eq (unicode-protocol:int-property ch :script) script)))))))))

(defvar *regex-property-resolver* #'%property-predicate
  "Function NAME → predicate (character → boolean) for \\p{NAME}, or NIL.
   Bound as cl-ppcre's *PROPERTY-RESOLVER* while scanners are created.
   The default asks unicode-protocol (General_Category and Script), so it needs
   a Unicode backend, which the application loads.")

(defun %read-hex (pattern start count)
  (when (<= (+ start count) (length pattern))
    (let ((s (subseq pattern start (+ start count))))
      (when (every (lambda (c) (digit-char-p c 16)) s)
        (parse-integer s :radix 16)))))

(defun %negated-class-property (kind)
  (ecase kind (#\d "ecma-not-d") (#\w "ecma-not-w") (#\s "ecma-not-s")))

(defun %ecma-class-member-p (kind ch)
  (ecase kind
    (#\d (char<= #\0 ch #\9))
    (#\w (or (char<= #\a ch #\z) (char<= #\A ch #\Z) (char<= #\0 ch #\9) (char= ch #\_)))
    (#\s (find ch +ecma-space-chars+))))

(defun %internal-property (name)
  "Predicate for the property names ECMA-REGEX->PPCRE writes itself, or NIL."
  (let ((kind (cond ((string= name "ecma-not-d") #\d)
                    ((string= name "ecma-not-w") #\w)
                    ((string= name "ecma-not-s") #\s))))
    (and kind (lambda (ch) (not (%ecma-class-member-p kind ch))))))

(defun ecma-regex->ppcre (pattern)
  "Translate ECMA-262 PATTERN to cl-ppcre syntax (a string)."
  (let ((n (length pattern))
        (i 0)
        (in-class nil)
        (class-start nil))
    (with-output-to-string (out)
      (labels ((peek (&optional (k 0))
                 (let ((j (+ i k))) (and (< j n) (char pattern j))))
               (unicode-escape ()
                 ;; at "\u": i points to #\u
                 (cond
                   ((eql (peek 1) #\{)
                    (let ((close (position #\} pattern :start i)))
                      (unless close
                        (error 'json-schema-regex-error :pattern pattern
                                                        :cause "unterminated \\u{"))
                      (let ((code (parse-integer pattern :start (+ i 2) :end close :radix 16)))
                        (setf i (1+ close))
                        code)))
                   (t
                    (let ((code (%read-hex pattern (1+ i) 4)))
                      (cond
                        ((null code) (incf i) (char-code #\u))
                        (t
                         (incf i 5)
                         (when (and (<= #xD800 code #xDBFF)
                                    (eql (peek) #\\) (eql (peek 1) #\u))
                           (let ((lo (%read-hex pattern (+ i 2) 4)))
                             (when (and lo (<= #xDC00 lo #xDFFF))
                               (setf code (+ #x10000 (ash (- code #xD800) 10) (- lo #xDC00)))
                               (incf i 6))))
                         code))))))
               (escape ()
                 ;; i points at the char after the backslash
                 (let ((c (peek)))
                   (case c
                     ((#\d #\w #\s)
                      (incf i)
                      (if in-class
                          (%class-items c out)
                          (progn (write-char #\[ out) (%class-items c out) (write-char #\] out))))
                     ((#\D #\W #\S)
                      (incf i)
                      (let ((k (char-downcase c)))
                        (if in-class
                            ;; ECMA complement inside a class (#28): an internal
                            ;; property COMPILE-ECMA-REGEX resolves
                            (format out "\\p{~A}" (%negated-class-property k))
                            (progn (write-string "[^" out) (%class-items k out) (write-char #\] out)))))
                     (#\b (incf i)
                      (if in-class
                          (%hex-char 8 out)
                          (write-string "(?:(?<=[a-zA-Z0-9_])(?![a-zA-Z0-9_])|(?<![a-zA-Z0-9_])(?=[a-zA-Z0-9_]))" out)))
                     (#\B (incf i)
                      (write-string "(?:(?<=[a-zA-Z0-9_])(?=[a-zA-Z0-9_])|(?<![a-zA-Z0-9_])(?![a-zA-Z0-9_]))" out))
                     (#\u (%hex-char (unicode-escape) out))
                     (#\x (let ((code (%read-hex pattern (1+ i) 2)))
                            (if code
                                (progn (incf i 3) (%hex-char code out))
                                (progn (incf i) (write-char #\x out)))))
                     (#\c (let ((l (peek 1)))
                            (if (and l (alpha-char-p l) (< (char-code l) 128))
                                (progn (incf i 2) (%hex-char (mod (char-code l) 32) out))
                                (progn (incf i) (write-string "\\\\c" out)))))
                     (#\0 (incf i) (%hex-char 0 out))
                     (#\t (incf i) (%hex-char 9 out))
                     (#\n (incf i) (%hex-char 10 out))
                     (#\v (incf i) (%hex-char 11 out))
                     (#\f (incf i) (%hex-char 12 out))
                     (#\r (incf i) (%hex-char 13 out))
                     ((#\p #\P)
                      (incf i)
                      (cond
                        ((eql (peek) #\{)
                         (let ((close (position #\} pattern :start i)))
                           (unless close
                             (error 'json-schema-regex-error :pattern pattern
                                                             :cause "unterminated \\p{"))
                           (format out "\\~C{~A}" c (subseq pattern (1+ i) close))
                           (setf i (1+ close))))
                        (t (write-char c out))))
                     (#\k (incf i) (write-string "\\k" out))
                     ((nil) (error 'json-schema-regex-error :pattern pattern
                                                            :cause "trailing backslash"))
                     (t
                      (incf i)
                      (cond
                        ((digit-char-p c)
                         ;; backreference \1 … \9…
                         (write-char #\\ out) (write-char c out))
                        ((alphanumericp c)
                         ;; ECMA (u flag) rejects unknown identity escapes
                         (error 'json-schema-regex-error
                                :pattern pattern
                                :cause (format nil "invalid escape \\~C" c)))
                        (t (%hex-char (char-code c) out))))))))
        (loop while (< i n)
              do (let ((c (peek)))
                   (cond
                     ((char= c #\\)
                      (incf i)
                      (escape))
                     (in-class
                      (cond
                        ((and (char= c #\]) (not (eql i class-start)))
                         (setf in-class nil)
                         (incf i)
                         (write-char #\] out))
                        ((char= c #\[) (incf i) (write-string "\\[" out))
                        (t (incf i) (write-char c out))))
                     ((char= c #\[)
                      (cond
                        ((and (eql (peek 1) #\^) (eql (peek 2) #\]))
                         (incf i 3) (write-string "[\\x{0}-\\x{10FFFF}]" out))
                        ((eql (peek 1) #\])
                         (incf i 2) (write-string "(?!)" out))
                        (t
                         (setf in-class t)
                         (incf i)
                         (write-char #\[ out)
                         (when (eql (peek) #\^)
                           (incf i) (write-char #\^ out))
                         (setf class-start i))))
                     ((char= c #\.)
                      (incf i)
                      (write-string "[^\\x{A}\\x{D}\\x{2028}\\x{2029}]" out))
                     ((char= c #\$)
                      (incf i)
                      (write-string "\\z" out))
                     (t (incf i) (write-char c out)))))
        (when in-class
          (error 'json-schema-regex-error :pattern pattern :cause "unterminated ["))))))

(defvar *max-regex-steps* 1000000
  "Backtracking budget of one pattern match: steps through repeated groups
   that can backtrack, plus 64 per character of the string. Past it the
   match signals JSON-SCHEMA-LIMIT-ERROR (limit :REGEX-STEPS). NIL: no limit.")

(defvar *regex-budget* nil
  "Steps left in the current REGEX-MATCH-P call, NIL outside one.")

(defun %regex-step (pos)
  (when (and *regex-budget* (minusp (decf *regex-budget*)))
    (error 'json-schema-limit-error
           :limit :regex-steps :value *max-regex-steps*
           :message "pattern backtracks too much on this string"))
  pos)

(defun %backtracking-p (tree)
  "TREE (cl-ppcre parse tree) has a repetition, alternation or back-reference."
  (and (consp tree)
       (or (member (first tree) '(:greedy-repetition :non-greedy-repetition
                                  :alternation :back-reference))
           (some #'%backtracking-p (rest tree)))))

(defun %count-steps (tree)
  "Put a step counter into every repetition whose body can backtrack, so
   nested quantifiers cannot run unbounded (#33)."
  (cond
    ((atom tree) tree)
    ((member (first tree) '(:char-class :inverted-char-class :property :inverted-property
                            :filter))
     tree)
    ((and (member (first tree) '(:greedy-repetition :non-greedy-repetition))
          (%backtracking-p (fourth tree)))
     (list (first tree) (second tree) (third tree)
           (list :sequence (list :filter #'%regex-step 0) (%count-steps (fourth tree)))))
    (t (cons (first tree) (mapcar #'%count-steps (rest tree))))))

(defun compile-ecma-regex (pattern)
  "ECMA-262 PATTERN → cl-ppcre scanner. Signals JSON-SCHEMA-REGEX-ERROR, or
   JSON-SCHEMA-UNICODE-UNAVAILABLE for a \\p{…} with no Unicode backend.
   Callers cache scanners per compiled validator."
  ;; HANDLER-BIND: the USE-VALUE restart of the second one must stay alive
  (handler-bind
      ((error (lambda (e)
                (unless (typep e '(or json-schema-regex-error
                                   json-schema-unicode-unavailable))
                  (error 'json-schema-regex-error :pattern pattern :cause e)))))
    (let* ((user (or *regex-property-resolver* cl-ppcre:*property-resolver*))
           (cl-ppcre:*allow-named-registers* t)
           (cl-ppcre:*property-resolver*
             (lambda (name)
               (or (%internal-property name)
                   (and user (funcall user name))
                   (error 'json-schema-regex-error
                          :pattern pattern
                          :cause (format nil "unknown property \\p{~A}" name))))))
      (cl-ppcre:create-scanner
       (%count-steps (cl-ppcre:parse-string (ecma-regex->ppcre pattern)))))))

(defun regex-match-p (scanner string)
  ;; cl-ppcre recurses once per iteration of a repeated group whose body is
  ;; not a single character: a long string runs the stack out (#35). The
  ;; storage condition is caught here, where the stack is unwound, and
  ;; becomes a limit error the caller can handle.
  (let ((*regex-budget* (and *max-regex-steps*
                             (+ *max-regex-steps* (* 64 (length string))))))
    (handler-case (and (cl-ppcre:scan scanner string) t)
      (storage-condition ()
        (error 'json-schema-limit-error
               :limit :regex-stack :value (length string)
               :message "pattern recursion ran out of stack on this string")))))
