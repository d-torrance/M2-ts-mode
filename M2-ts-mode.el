;;; M2-ts-mode.el --- Tree-sitter support for editing Macaulay2 code -*- lexical-binding: t -*-

;; Copyright (C) 2026 Doug Torrance

;; Author: Doug Torrance <dtorrance9@gatech.edu>
;; Version: 0.2.0
;; Keywords: languages
;; URL: https://github.com/d-torrance/M2-ts-mode
;; Package-Requires: ((emacs "29.1") (M2 "1.26.11"))

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; This file provides `M2-ts-mode', a major mode for editing Macaulay2
;; source files that uses tree-sitter for syntax highlighting,
;; indentation, Imenu, and defun navigation.  It needs the Macaulay2
;; grammar from https://github.com/AlexanderGolys/tree-sitter-macaulay2,
;; which `M-x treesit-install-language-grammar RET macaulay2' installs.
;; Without it, `M2-ts-mode' falls back to the font lock and indentation
;; of `M2-mode'.
;;
;; `M2-ts-mode' is derived from `M2-mode', so the commands for sending
;; code to a Macaulay2 session, completion, and `M2-mode-hook' all carry
;; over.  To use it in place of `M2-mode', add this to your configuration:
;;
;;   (add-to-list 'major-mode-remap-alist '(M2-mode . M2-ts-mode))

;;; Code:

(require 'treesit)
(require 'M2)
(eval-when-compile (require 'rx))

(declare-function treesit-ensure-installed "treesit" (lang))

(add-to-list 'treesit-language-source-alist
             '(macaulay2 "https://github.com/AlexanderGolys/tree-sitter-macaulay2"
                         "v6.4.1")
             t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; regexps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defconst M2-ts-mode--comment-regexp
  (rx bos (or "line_comment" "block_comment") eos)
  "Regexp matching the types of comment nodes.")

(defconst M2-ts-mode--string-regexp
  (rx bos (or "string_literal" "raw_string_literal") eos)
  "Regexp matching the types of string nodes.")

(defconst M2-ts-mode--list-regexp
  (rx bos (or "parenthesized_expression" "sequence" "list" "array"
              "angle_bar_list")
      eos)
  "Regexp matching the types of bracketed nodes.")

(defconst M2-ts-mode--assignment-regexp
  (rx bos (or "assignment" "local_assignment") eos)
  "Regexp matching the types of nodes assigning to a symbol.")

(defconst M2-ts-mode--installation-regexp
  (rx bos (or "binary_installation" "prefix_installation"
              "postfix_installation")
      eos)
  "Regexp matching the types of method installation nodes.")

(defconst M2-ts-mode--type-regexp
  (rx bos (regexp M2-symbols-type-regexp) eos)
  "Regexp matching the names of Macaulay2 types.")

(defconst M2-ts-mode--function-regexp
  (rx bos (regexp M2-symbols-function-regexp) eos)
  "Regexp matching the names of Macaulay2 functions.")

(defconst M2-ts-mode--constant-regexp
  (rx bos (regexp M2-symbols-constant-regexp) eos)
  "Regexp matching the names of Macaulay2 constants.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; font lock
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Based on parts of the grammar's queries/highlights.scm.

(defconst M2-ts-mode--keywords
  '("if" "then" "else" "for" "while" "do" "list" "from" "to" "in" "when"
    "new" "of" "try" "except" "catch" "throw" "trap" "shield"
    "return" "break" "continue"
    "global" "local" "symbol" "threadVariable" "threadLocal"
    "time" "timing" "elapsedTime" "elapsedTiming" "profile"
    "TEST" "breakpoint" "finish" "step"
    "and" "or" "not" "xor")
  "Macaulay2 keywords, as named by the tree-sitter grammar.")

(defconst M2-ts-mode--brackets '("(" ")" "[" "]" "{" "}" "<|" "|>")
  "Macaulay2 brackets, as named by the tree-sitter grammar.")

(defun M2-ts-mode--node-match-p (regexp node)
  "Return non-nil if REGEXP matches the text of NODE, respecting case."
  (let ((case-fold-search nil))
    (string-match-p regexp (treesit-node-text node t))))

(defun M2-ts-mode--type-p (node)
  "Return non-nil if NODE is the name of a Macaulay2 type."
  (M2-ts-mode--node-match-p M2-ts-mode--type-regexp node))

(defun M2-ts-mode--function-p (node)
  "Return non-nil if NODE is the name of a Macaulay2 function."
  (M2-ts-mode--node-match-p M2-ts-mode--function-regexp node))

(defun M2-ts-mode--constant-p (node)
  "Return non-nil if NODE is the name of a Macaulay2 constant."
  (M2-ts-mode--node-match-p M2-ts-mode--constant-regexp node))

(defun M2-ts-mode--installed-operator-p (node)
  "Return non-nil if NODE, the operator of an installation, is installed.
Adjacency and member access install no operator."
  (not (member (treesit-node-type node) '("SPACE" "." "#" ".?" "#?"))))

;; Like `M2-mode', we don't highlight raw strings (///...///) as strings,
;; since they mostly hold code (TEST) or documentation (doc).  The grammar
;; doesn't parse their contents, so we highlight the names in them with
;; the M2-symbols regexps, as `M2-mode' does.

(defun M2-ts-mode--fontify-raw-string-names (node override start end
                                                  regexp face)
  "Apply FACE to the matches of REGEXP in the raw string content NODE.
For OVERRIDE, START, and END, see `treesit-font-lock-rules'."
  (let ((case-fold-search nil)
        (node-end (treesit-node-end node)))
    (save-excursion
      (goto-char (treesit-node-start node))
      (while (re-search-forward regexp node-end t)
        (treesit-fontify-with-override (match-beginning 0) (match-end 0)
                                       face override start end)))))

(defun M2-ts-mode--fontify-raw-string-keywords (node override start end
                                                     &rest _)
  "Highlight the keywords in the raw string content NODE.
For OVERRIDE, START, and END, see `treesit-font-lock-rules'."
  (M2-ts-mode--fontify-raw-string-names node override start end
                                        M2-symbols-keyword-regexp
                                        'font-lock-keyword-face))

(defun M2-ts-mode--fontify-raw-string-types (node override start end &rest _)
  "Highlight the names of types in the raw string content NODE.
For OVERRIDE, START, and END, see `treesit-font-lock-rules'."
  (M2-ts-mode--fontify-raw-string-names node override start end
                                        M2-symbols-type-regexp
                                        'font-lock-type-face))

(defun M2-ts-mode--fontify-raw-string-functions (node override start end
                                                      &rest _)
  "Highlight the names of functions in the raw string content NODE.
For OVERRIDE, START, and END, see `treesit-font-lock-rules'."
  (M2-ts-mode--fontify-raw-string-names node override start end
                                        M2-symbols-function-regexp
                                        'font-lock-builtin-face))

(defun M2-ts-mode--fontify-raw-string-constants (node override start end
                                                      &rest _)
  "Highlight the names of constants in the raw string content NODE.
For OVERRIDE, START, and END, see `treesit-font-lock-rules'."
  (M2-ts-mode--fontify-raw-string-names node override start end
                                        M2-symbols-constant-regexp
                                        'font-lock-constant-face))

(defvar M2-ts-mode--font-lock-settings
  (append
   (treesit-font-lock-rules
    :language 'macaulay2
    :feature 'comment
    '([(line_comment) (block_comment)] @font-lock-comment-face)

    :language 'macaulay2
    :feature 'string
    '((string_literal) @font-lock-string-face)

    :language 'macaulay2
    :feature 'escape-sequence
    :override t
    '((escape_sequence) @font-lock-escape-face)

    :language 'macaulay2
    :feature 'definition
    `(;; f = (x, y) -> ... and f = {Verbose => false} >> o -> x -> ...
      ([(assignment left: (symbol) @font-lock-function-name-face
                    right: [(lambda_expression)
                            (binary_expression right: (lambda_expression))])
        (local_assignment left: (symbol) @font-lock-function-name-face
                          right: [(lambda_expression)
                                  (binary_expression
                                   right: (lambda_expression))])])
      ;; f ZZ := ... and f(ZZ, QQ) := ..., but not Matrix Vector := ...
      ((binary_installation
        left: (binary_expression
               left_operand: (symbol) @font-lock-function-name-face
               operator: "SPACE"))
       (:match ,(rx bos (in "a-z") (* nonl) eos)
               @font-lock-function-name-face))
      (lambda_expression
       parameters: [(symbol) @font-lock-variable-name-face
                    (_ (symbol) @font-lock-variable-name-face)]))

    :language 'macaulay2
    :feature 'keyword
    `([,@M2-ts-mode--keywords] @font-lock-keyword-face)

    ;; With :override, like the raised priority in highlights.scm.
    :language 'macaulay2
    :feature 'keyword
    :override t
    `(((symbol) @font-lock-keyword-face
       (:match ,(rx bos (or "exit" "end" "quit" "restart") eos)
               @font-lock-keyword-face)))

    :language 'macaulay2
    :feature 'type
    '((new_statement class: (symbol) @font-lock-type-face)
      (new_statement parent: (symbol) @font-lock-type-face))

    ;; The domain types and typical values of method installations.
    :language 'macaulay2
    :feature 'type
    `(;; Matrix Vector := ..., but not f ZZ := ...
      ((binary_installation
        left: (binary_expression
               left_operand: (symbol) @font-lock-type-face
               operator: "SPACE"))
       (:match ,(rx bos (not (in "a-z"))) @font-lock-type-face))
      ;; f ZZ := ... and f(ZZ, QQ) := ...
      (binary_installation
       left: (binary_expression
              operator: "SPACE"
              right: [(symbol) @font-lock-type-face
                      (sequence (_) @font-lock-type-face)
                      (parenthesized_expression (_) @font-lock-type-face)]))
      ;; ZZ + QQ := ...
      ((binary_installation
        left: (binary_expression
               left_operand: (_) @font-lock-type-face
               operator: _ @operator
               right: (_) @font-lock-type-face))
       (:pred M2-ts-mode--installed-operator-p @operator))
      ;; - ZZ := ... and ZZ ! := ...
      (prefix_installation
       left: (prefix_expression operand: (_) @font-lock-type-face))
      (postfix_installation
       left: (postfix_expression operand: (_) @font-lock-type-face))
      ;; f ZZ := String => ...
      [(binary_installation right: (option left: (_) @font-lock-type-face))
       (prefix_installation right: (option left: (_) @font-lock-type-face))
       (postfix_installation right: (option left: (_) @font-lock-type-face))]
      ;; installAssignmentMethod(symbol _, Type, ZZ, f)
      ((binary_expression
        left_operand: (symbol) @function
        operator: "SPACE"
        right: (sequence
                :anchor (quote_expression)
                :anchor (_) @font-lock-type-face
                :anchor (_) @font-lock-type-face
                :anchor (_) :anchor))
       (:equal "installAssignmentMethod" @function)))

    ;; With :override, like the raised priority in highlights.scm.
    :language 'macaulay2
    :feature 'builtin
    :override t
    `(((symbol) @font-lock-warning-face
       (:match ,(rx bos (or "error" "stderr" "Error") eos)
               @font-lock-warning-face)))

    ;; Output history and interpreter settings.
    :language 'macaulay2
    :feature 'builtin
    `(((symbol) @font-lock-builtin-face
       (:match ,(rx bos (or (seq "o" (in "1-9") (* digit))
                            "oo" "ooo" "oooo"
                            "allowableThreads" "debugLevel"
                            "defaultPrecision" "engineDebugLevel"
                            "errorDepth" "gbTrace" "interpreterDepth"
                            "lineNumber" "loadDepth" "maxAllowableThreads"
                            "maxExponent" "minExponent" "numTBBThreads"
                            "printingAccuracy" "printingLeadLimit"
                            "printingPrecision" "printingTimeLimit"
                            "printingTrailLimit" "version" "printWidth"
                            "recursionLimit")
                    eos)
               @font-lock-builtin-face)))

    :language 'macaulay2
    :feature 'number
    '([(integer_literal) (float_literal)] @font-lock-number-face)

    ;; Before the operator rule, so that it wins.
    :language 'macaulay2
    :feature 'delimiter
    '((binary_expression operator: ["." "#"] @font-lock-delimiter-face))

    :language 'macaulay2
    :feature 'operator
    '((_ operator: _ @font-lock-operator-face)
      ;; symbol +.  Quoted words, such as symbol if, are symbols.
      (quote_expression token: (keyword) @font-lock-operator-face))

    :language 'macaulay2
    :feature 'bracket
    `([,@M2-ts-mode--brackets] @font-lock-bracket-face)

    :language 'macaulay2
    :feature 'delimiter
    '(["," ";"] @font-lock-delimiter-face))

   ;; Not from highlights.scm.  The grammar sees every name as a plain
   ;; symbol, so highlights.scm can only recognize the few types and
   ;; constants it lists by name.  M2-symbols.el is generated by running
   ;; Macaulay2 itself, so it knows every type, function, and constant
   ;; that Macaulay2 exports, and `M2-mode' highlights the same ones.
   ;; highlights.scm also highlights every symbol as a variable, where
   ;; Emacs modes conventionally highlight only the names assigned to.
   (treesit-font-lock-rules
    :language 'macaulay2
    :feature 'assignment
    '([(assignment left: (symbol) @font-lock-variable-name-face)
       (local_assignment left: (symbol) @font-lock-variable-name-face)])

    :language 'macaulay2
    :feature 'keyword
    '(((raw_string_content) @M2-ts-mode--fontify-raw-string-keywords))

    ;; These use `:pred' rather than `:match' to work around bug#81730.
    ;; In Emacs 31, `:match' searches the buffer, where the \< and \> in
    ;; the M2-symbols regexps can run `syntax-propertize', which reparses
    ;; the buffer in the middle of the query and crashes Emacs.
    :language 'macaulay2
    :feature 'type
    '(((symbol) @font-lock-type-face
       (:pred M2-ts-mode--type-p @font-lock-type-face))
      ((raw_string_content) @M2-ts-mode--fontify-raw-string-types))

    :language 'macaulay2
    :feature 'builtin
    '(((symbol) @font-lock-builtin-face
       (:pred M2-ts-mode--function-p @font-lock-builtin-face))
      ((raw_string_content) @M2-ts-mode--fontify-raw-string-functions))

    :language 'macaulay2
    :feature 'constant
    '(((symbol) @font-lock-constant-face
       (:pred M2-ts-mode--constant-p @font-lock-constant-face))
      ((raw_string_content) @M2-ts-mode--fontify-raw-string-constants)))

   ;; From highlights.scm, but last, so that types, builtins, and
   ;; constants keep their faces when called.
   (treesit-font-lock-rules
    :language 'macaulay2
    :feature 'function
    '((binary_expression
       left_operand: (symbol) @font-lock-function-call-face
       operator: "SPACE")))

   ;; Not from highlights.scm, but as in other tree-sitter modes.
   (treesit-font-lock-rules
    :language 'macaulay2
    :feature 'error
    :override t
    '((ERROR) @font-lock-warning-face)))
  "Tree-sitter font-lock settings for `M2-ts-mode'.")

;; Not ported from highlights.scm:
;; - Core$-qualified names (Core$pi), which Macaulay2 code doesn't use.
;; - Raw strings as strings (see above).
;; - Every symbol as a variable (see above).
;; - URL strings: goto-address-prog-mode handles those.
;; - Package names as modules: Emacs has no module face, and M2-symbols
;;   covers the distributed packages.
;; - File names in load as namespaces: they're strings.
;; - Non-symbol classes in new (new class x of ...) as types: they're
;;   expressions.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; syntax
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; `M2-mode''s syntax table doesn't know raw strings, so `syntax-ppss'
;; would see the brackets, quotes, and comment starters in them, which
;; are common in doc prose.  We mark their delimiters as string fences.
;; As in Macaulay2, a raw string ends with the first run of an odd
;; number of slashes, at least three, after the opening ///.  Since
;; `syntax-propertize' works on whole lines, no run is split.

(defun M2-ts-mode--syntax-propertize-raw-string-end (end)
  "Mark the end of the raw string at point as a string fence.
Do nothing if the raw string doesn't end before END."
  (let (done)
    (while (and (not done) (re-search-forward "/+" end t))
      (let ((length (- (match-end 0) (match-beginning 0))))
        (when (and (>= length 3) (= (% length 2) 1))
          (put-text-property (1- (match-end 0)) (match-end 0)
                             'syntax-table (string-to-syntax "|"))
          (setq done t))))))

(defun M2-ts-mode--syntax-propertize (start end)
  "Mark the delimiters of the raw strings between START and END.
Also apply `M2-syntax-propertize-function'."
  (funcall M2-syntax-propertize-function start end)
  (goto-char start)
  (when (eq (nth 3 (syntax-ppss)) t)
    (M2-ts-mode--syntax-propertize-raw-string-end end))
  (while (search-forward "///" end t)
    (unless (nth 8 (save-excursion (syntax-ppss (match-beginning 0))))
      (put-text-property (match-beginning 0) (1+ (match-beginning 0))
                         'syntax-table (string-to-syntax "|"))
      (M2-ts-mode--syntax-propertize-raw-string-end end))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; indentation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Port of the grammar's queries/indents.scm.  As there, a line is
;; indented one step past the line where the innermost @indent.begin
;; node around it starts, if that is an earlier line, and a closing
;; bracket (@indent.branch) takes that step back.  Nodes that start on
;; the same line therefore add one step between them, not one each.

(defconst M2-ts-mode--indent-begin-regexp
  (rx (or (regexp M2-ts-mode--list-regexp)
          (seq bos (or "lambda_expression" "if_statement" "for_loop"
                       "while_loop" "try_statement" "new_statement")
               eos)))
  "Regexp matching the types of nodes whose later lines are indented.")

;; Code being typed is often incomplete.  The parser may then leave
;; unclosed brackets in an ERROR node or close them with MISSING
;; tokens, and either way the bracketed nodes around the line are lost.
;; So we also take the innermost unclosed bracket from `syntax-ppss',
;; which doesn't depend on the parse.  It doesn't know <| and |>, but
;; angle bar lists rarely span lines.  It knows raw strings, whose
;; delimiters `M2-ts-mode--syntax-propertize' marks.

(defun M2-ts-mode--indent-begin (parent bol)
  "Return the start of the innermost indenting construct before BOL.
This is the innermost node at or above PARENT that matches
`M2-ts-mode--indent-begin-regexp' or the innermost unclosed bracket,
whichever is later, among those that start on a line before the one
containing BOL, or nil if there are none."
  (let* ((line-start (save-excursion (goto-char bol) (line-beginning-position)))
         (node (treesit-parent-until
                parent
                (lambda (node)
                  (and (string-match-p M2-ts-mode--indent-begin-regexp
                                       (treesit-node-type node))
                       (< (treesit-node-start node) line-start)))
                t))
         (bracket (save-excursion (nth 1 (syntax-ppss line-start))))
         (starts (delq nil (list (and node (treesit-node-start node))
                                 bracket))))
    (and starts (apply #'max starts))))

(defun M2-ts-mode--indent-begin-p (_node parent bol)
  "Return non-nil if an indenting construct precedes BOL.
See `M2-ts-mode--indent-begin' for PARENT and BOL."
  (M2-ts-mode--indent-begin parent bol))

(defun M2-ts-mode--indent-begin-anchor (_node parent bol)
  "Return the indentation of the first line of an indenting construct.
The construct is the one `M2-ts-mode--indent-begin' finds from
PARENT and BOL."
  (save-excursion
    (goto-char (M2-ts-mode--indent-begin parent bol))
    (back-to-indentation)
    (point)))

(defvar M2-ts-mode--indent-rules
  `((macaulay2
     ;; Not from indents.scm, which doesn't mark comments or strings
     ;; with @indent.ignore.  We leave them alone: reindenting a string
     ;; changes its value, and the layout of a documentation string or
     ;; a commented-out block is the author's.
     ((parent-is ,(rx bos (or "block_comment" "string_literal"
                              "string_content" "raw_string_literal"
                              "raw_string_content")
                      eos))
      no-indent 0)
     ((node-is ,(rx bos (or "block_comment" "string_content"
                            "raw_string_content")
                    eos))
      no-indent 0)

     ;; From indents.scm.
     ((not M2-ts-mode--indent-begin-p) column-0 0)
     ((node-is ,(rx bos (or ")" "]" "}" "|>") eos))
      M2-ts-mode--indent-begin-anchor 0)

     ;; Not from indents.scm.  Align "then" and "else" with "if".
     ((node-is ,(rx bos (or "then_clause" "else_clause") eos))
      M2-ts-mode--indent-begin-anchor 0)

     (catch-all M2-ts-mode--indent-begin-anchor M2-indent-level)))
  "Tree-sitter indentation rules for `M2-ts-mode'.")

;; The rules leave raw strings alone, so that indenting a region keeps
;; the layout of TEST and doc blocks.  For typing in them, TAB and RET
;; indent as in `M2-mode'.

(defun M2-ts-mode--in-raw-string-p ()
  "Return non-nil if the start of the current line is in a raw string."
  (save-excursion
    (back-to-indentation)
    (let ((bol (line-beginning-position)))
      (treesit-parent-until
       (treesit-node-at (point))
       (lambda (node)
         (and (equal (treesit-node-type node) "raw_string_literal")
              (< (treesit-node-start node) bol)))
       t))))

(defun M2-ts-mode--indent-line ()
  "Indent the current line, as `M2-mode' does inside raw strings."
  (if (M2-ts-mode--in-raw-string-p)
      ;; `M2-mode' counts the brackets after the opening ///.
      (let ((parse-sexp-lookup-properties nil))
        (M2-electric-tab))
    (treesit-indent)))

(defun M2-ts-mode--electric-indent (char)
  "Don't reindent a raw string line after typing a closing bracket CHAR.
`M2-mode' doesn't reindent after closing brackets."
  (and (memq char '(?\) ?\] ?\}))
       (M2-ts-mode--in-raw-string-p)
       'no-indent))

;; Filling leaves raw strings alone too.  Since they're strings to
;; `syntax-ppss', M-q would otherwise fill them in Emacs 30 and later,
;; running a whole doc block, which has no blank lines, into one line.

(defun M2-ts-mode--fill-paragraph (&optional _justify)
  "Don't fill the paragraph at point if it's in a raw string.
For `fill-paragraph-function'."
  ;; Raw strings are the only strings delimited by string fences.
  (eq (nth 3 (syntax-ppss)) t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; definitions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Function definitions and method installations, used for Imenu and
;; defun navigation, follow the @definition.function captures of the
;; grammar's queries/tags.scm, simplified.

(defun M2-ts-mode--function-definition-p (node)
  "Return non-nil if NODE assigns a function to a symbol.
This includes functions with options, such as
f = {Verbose => false} >> o -> x -> ..."
  (and (string-match-p M2-ts-mode--assignment-regexp (treesit-node-type node))
       (let ((right (treesit-node-child-by-field-name node "right")))
         (when (equal (treesit-node-type right) "binary_expression")
           (setq right (treesit-node-child-by-field-name right "right")))
         (equal (treesit-node-type right) "lambda_expression"))))

(defun M2-ts-mode--method-installation-p (node)
  "Return non-nil if NODE is a method installation."
  (string-match-p M2-ts-mode--installation-regexp (treesit-node-type node)))

(defun M2-ts-mode--defun-p (node)
  "Return non-nil if NODE is a function definition or method installation."
  (or (M2-ts-mode--function-definition-p node)
      (M2-ts-mode--method-installation-p node)))

(defun M2-ts-mode--defun-name (node)
  "Return the name of the function defined or method installed by NODE.
For a method, this is its signature, such as \"f(ZZ, QQ)\"."
  (when (M2-ts-mode--defun-p node)
    ;; The left side of a method installation includes the space
    ;; before the operator.
    (string-trim-right
     (treesit-node-text (treesit-node-child-by-field-name node "left") t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; M2-ts-mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;###autoload
(define-derived-mode M2-ts-mode M2-mode "Macaulay2"
  "Major mode for editing Macaulay2 source code, using tree-sitter.

\\{M2-ts-mode-map}"
  (when (and (or (not (fboundp 'treesit-ensure-installed)) ; Emacs 31.1
                 (treesit-ensure-installed 'macaulay2))
             (treesit-ready-p 'macaulay2))
    (treesit-parser-create 'macaulay2)
    (setq-local treesit-font-lock-settings M2-ts-mode--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type)
                  (assignment builtin constant escape-sequence number)
                  (bracket delimiter error function operator)))
    (setq-local syntax-propertize-function #'M2-ts-mode--syntax-propertize)
    (setq-local treesit-simple-indent-rules M2-ts-mode--indent-rules)
    (setq-local electric-indent-chars (append ")]}" electric-indent-chars))
    (setq-local treesit-defun-type-regexp
                (cons (concat M2-ts-mode--assignment-regexp "\\|"
                              M2-ts-mode--installation-regexp)
                      #'M2-ts-mode--defun-p))
    (setq-local treesit-defun-name-function #'M2-ts-mode--defun-name)
    (setq-local treesit-thing-settings
                `((macaulay2
                   (list ,M2-ts-mode--list-regexp)
                   ;; Top-level expressions and those ended by semicolons.
                   (sentence ,(rx bos (or "cell" "muted") eos))
                   (comment ,M2-ts-mode--comment-regexp)
                   (text (or comment ,M2-ts-mode--string-regexp)))))
    (setq-local treesit-simple-imenu-settings
                `(("Function" ,M2-ts-mode--assignment-regexp
                   M2-ts-mode--function-definition-p nil)
                  ("Method" ,M2-ts-mode--installation-regexp nil nil)))
    (treesit-major-mode-setup)
    (setq-local indent-line-function #'M2-ts-mode--indent-line)
    (setq-local fill-paragraph-function #'M2-ts-mode--fill-paragraph)
    (add-hook 'electric-indent-functions #'M2-ts-mode--electric-indent nil t)))

;;;###autoload
(when (boundp 'treesit-major-mode-remap-alist) ; Emacs 31.1
  (add-to-list 'treesit-major-mode-remap-alist
               '(M2-mode . M2-ts-mode)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; language server
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Eglot matches derived modes, so `M2-register-eglot' covers
;; `M2-ts-mode' too, but lsp-mode matches major modes exactly.

(defvar lsp-language-id-configuration)

;;;###autoload
(defun M2-ts-mode-register-lsp ()
  "Register Macaulay2 with lsp-mode, for `M2-mode' and `M2-ts-mode'.
Call this from your configuration after loading lsp-mode, instead of
`M2-register-lsp'."
  (M2-register-lsp)
  (add-to-list 'lsp-language-id-configuration '(M2-ts-mode . "M2")))

(provide 'M2-ts-mode)

;;; M2-ts-mode.el ends here
