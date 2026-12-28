;;; M2-ts-mode-tests.el --- Tests for M2-ts-mode -*- lexical-binding: t -*-

;; Copyright (C) 2026 Doug Torrance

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
;; ERT tests for `M2-ts-mode'.  Run them with "make check".  They are
;; skipped if the Macaulay2 tree-sitter grammar isn't installed.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'imenu)
(require 'M2-ts-mode)

(unless (treesit-ready-p 'macaulay2 t)
  (message "Macaulay2 tree-sitter grammar not available; skipping tests"))

(defmacro M2-ts-mode-tests--with-buffer (text level &rest body)
  "Evaluate BODY in a `M2-ts-mode' buffer containing TEXT.
LEVEL is the value of `treesit-font-lock-level'.  Point is at the
beginning of the buffer.  Skip the test if the grammar isn't
available, and fail it if TEXT doesn't parse cleanly."
  (declare (indent 2) (debug t))
  `(progn
     (unless (treesit-ready-p 'macaulay2 t)
       (ert-skip "Macaulay2 tree-sitter grammar not available"))
     (with-temp-buffer
       (insert ,text)
       (let ((treesit-font-lock-level ,level))
         (M2-ts-mode))
       (should-not (treesit-node-check (treesit-buffer-root-node) 'has-error))
       (font-lock-ensure)
       (goto-char (point-min))
       ,@body)))

(defun M2-ts-mode-tests--face (string &optional n)
  "Return the face of the first character of the Nth match of STRING.
N defaults to 1.  STRING must match as a whole symbol, unless it
doesn't start with a word or symbol character."
  (save-excursion
    (goto-char (point-min))
    (let ((regexp (if (string-match-p "\\`\\(?:\\sw\\|\\s_\\)" string)
                      (concat "\\_<" (regexp-quote string))
                    (regexp-quote string))))
      (re-search-forward regexp nil nil (or n 1)))
    (get-text-property (match-beginning 0) 'face)))

(defmacro M2-ts-mode-tests--should-faces (text level &rest specs)
  "Check the faces in a `M2-ts-mode' buffer containing TEXT.
LEVEL is the value of `treesit-font-lock-level'.  Each of SPECS is
\(STRING FACE) or (STRING FACE N), checking that the Nth match of
STRING, as in `M2-ts-mode-tests--face', has FACE."
  (declare (indent 2))
  `(M2-ts-mode-tests--with-buffer ,text ,level
     ,@(mapcar (lambda (spec)
                 `(should (equal (list ,(car spec)
                                       (M2-ts-mode-tests--face
                                        ,(car spec) ,(nth 2 spec)))
                                 (list ,(car spec) ',(nth 1 spec)))))
               specs)))

(defun M2-ts-mode-tests--should-indent (text)
  "Check that TEXT is indented as `M2-ts-mode' would indent it.
Indent a copy of TEXT with the indentation removed from every line
except those starting with a block comment or inside a string or
comment, which `M2-ts-mode' leaves alone."
  (M2-ts-mode-tests--with-buffer text 3
    (while (not (eobp))
      (let ((bol (point)))
        (unless (treesit-parent-until
                 (treesit-node-at bol)
                 (lambda (node)
                   (let ((type (treesit-node-type node)))
                     (or (equal type "block_comment")
                         (and (string-match-p "string\\|comment" type)
                              (< (treesit-node-start node) bol)))))
                 t)
          (indent-line-to 0)))
      (forward-line))
    (indent-region (point-min) (point-max))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   text))))

(defun M2-ts-mode-tests--should-indent-typing (text)
  "Check that typing TEXT indents it as `M2-ts-mode' would indent it.
Type TEXT with its indentation removed, one character at a time,
with `electric-indent-mode' on and RET at the end of each line, so
that each line is indented while the code after it is missing."
  (M2-ts-mode-tests--with-buffer "" 3
    (let ((electric-indent-mode t))
      (dolist (line (split-string text "\n" t))
        (dolist (char (string-to-list (string-trim-left line)))
          (let ((last-command-event char))
            (call-interactively #'self-insert-command)))
        (newline-and-indent)))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   text))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; font lock
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(ert-deftest M2-ts-mode-tests-font-lock-definitions ()
  (M2-ts-mode-tests--should-faces
      "f = (x, y) -> x + y
h := z -> z
g ZZ := n -> n
g(ZZ, QQ) := (m, n) -> m
Matrix Vector := (A, v) -> v
k = {Verbose => false} >> o -> w -> w
" 3
    ("f" font-lock-function-name-face)
    ("x" font-lock-variable-name-face)
    ("y" font-lock-variable-name-face)
    ("h" font-lock-function-name-face)
    ("z" font-lock-variable-name-face)
    ("g" font-lock-function-name-face)
    ("g" font-lock-function-name-face 2)
    ("Matrix" font-lock-type-face)
    ("k" font-lock-function-name-face)
    ("o" font-lock-variable-name-face)))

(ert-deftest M2-ts-mode-tests-font-lock-installed-operators ()
  (M2-ts-mode-tests--should-faces
      "ZZ + QQ := (m, n) -> m
- ZZ := n -> n
ZZ ! := n -> n
Sequence_* := s -> s
installAssignmentMethod(symbol _, ZZ, QQ, f)
" 3
    ("+" nil)
    ("- ZZ" nil)
    ("!" nil)
    ("_*" nil)
    ("_," nil))
  (M2-ts-mode-tests--should-faces
      "ZZ + QQ := (m, n) -> m
- ZZ := n -> n
ZZ ! := n -> n
Sequence_* := s -> s
installAssignmentMethod(symbol _, ZZ, QQ, f)
" 4
    ("+" font-lock-operator-face)
    ("- ZZ" font-lock-operator-face)
    ("!" font-lock-operator-face)
    ("_*" font-lock-operator-face)
    ("_," font-lock-operator-face)))

(ert-deftest M2-ts-mode-tests-font-lock-level-3 ()
  (M2-ts-mode-tests--should-faces
      "-- comment
-* block
   comment *-
a = if b then 12 else 3.5
s = \"tab\\t\"
ideal x
J = Ideal
R = QQ[x]
t = true
" 3
    ("--" font-lock-comment-face)
    ("-*" font-lock-comment-face)
    ("comment" font-lock-comment-face 2)
    ("if" font-lock-keyword-face)
    ("then" font-lock-keyword-face)
    ("else" font-lock-keyword-face)
    ("12" font-lock-number-face)
    ("3.5" font-lock-number-face)
    ("\"tab" font-lock-string-face)
    ("\\t" font-lock-escape-face)
    ("ideal" font-lock-builtin-face)
    ("Ideal" font-lock-type-face)
    ("QQ" font-lock-type-face)
    ("true" font-lock-constant-face)
    ("a" font-lock-variable-name-face)))

(ert-deftest M2-ts-mode-tests-font-lock-builtin-variables ()
  (M2-ts-mode-tests--should-faces
      "{o1, o23, oo, ooo, oooo, o, o0, ooooo, foo}
printWidth = 100
gbTrace
" 3
    ("o1" font-lock-builtin-face)
    ("o23" font-lock-builtin-face)
    ("oo" font-lock-builtin-face)
    ("ooo" font-lock-builtin-face)
    ("oooo" font-lock-builtin-face)
    ("o," nil)
    ("o0" nil)
    ("ooooo" nil)
    ("foo" nil)
    ("printWidth" font-lock-builtin-face)
    ("gbTrace" font-lock-builtin-face)))

(ert-deftest M2-ts-mode-tests-font-lock-errors ()
  (M2-ts-mode-tests--should-faces
      "error \"oops\"
stderr << \"oops\"
E = Error
errorDepth
" 3
    ("error" font-lock-warning-face)
    ("stderr" font-lock-warning-face)
    ("Error" font-lock-warning-face)
    ("errorDepth" font-lock-builtin-face)))

(ert-deftest M2-ts-mode-tests-font-lock-session-commands ()
  (M2-ts-mode-tests--should-faces
      "if x then exit 1
quit
restart
ending = 2
end
" 2
    ("exit" font-lock-keyword-face)
    ("quit" font-lock-keyword-face)
    ("restart" font-lock-keyword-face)
    ("ending" nil)
    ("end" font-lock-keyword-face 2)))

(ert-deftest M2-ts-mode-tests-font-lock-new ()
  (M2-ts-mode-tests--should-faces
      "X = new MyType of MyParent
Y = new MyType from {}
" 2
    ("MyType" font-lock-type-face)
    ("MyParent" font-lock-type-face)
    ("MyType" font-lock-type-face 2)))

(ert-deftest M2-ts-mode-tests-font-lock-level-4 ()
  (M2-ts-mode-tests--should-faces
      "h 3
ideal x
print i
QQ[x]
y = {1, 2}; z = 1 + 2
" 4
    ("h" font-lock-function-call-face)
    ("ideal" font-lock-builtin-face)
    ("print" font-lock-builtin-face)
    ("QQ" font-lock-type-face)
    ("[" font-lock-bracket-face)
    ("{" font-lock-bracket-face)
    ("," font-lock-delimiter-face)
    (";" font-lock-delimiter-face)
    ("+" font-lock-operator-face)))

(ert-deftest M2-ts-mode-tests-font-lock-quoted-symbols ()
  (M2-ts-mode-tests--should-faces
      "symbol x; symbol +; symbol ||; symbol _*
" 4
    ("x" nil)
    ("+" font-lock-operator-face)
    ("||" font-lock-operator-face)
    ("_*" font-lock-operator-face)))

(ert-deftest M2-ts-mode-tests-font-lock-parse-error ()
  ;; Not `M2-ts-mode-tests--should-faces', which needs a clean parse.
  (unless (treesit-ready-p 'macaulay2 t)
    (ert-skip "Macaulay2 tree-sitter grammar not available"))
  (dolist (level '(3 4))
    (with-temp-buffer
      (insert "x = 1)\n")
      (let ((treesit-font-lock-level level))
        (M2-ts-mode))
      (font-lock-ensure)
      (should (equal (list level (M2-ts-mode-tests--face ")"))
                     (list level (and (= level 4)
                                      'font-lock-warning-face)))))))

(ert-deftest M2-ts-mode-tests-font-lock-installation-types ()
  (M2-ts-mode-tests--should-faces
      "f MyType := x -> x
f(MyType, MyOther) := (a, b) -> a
MyType MyOther := (a, b) -> a
MyType + MyOther := (a, b) -> a
- MyType := x -> x
MyType ! := x -> x
f MyType := MyOther => x -> x
installAssignmentMethod(symbol _, MyType, MyOther, f)
installAssignmentMethod(symbol -, MyType, g)
" 2
    ("f" font-lock-function-name-face)
    ("MyType" font-lock-type-face)
    ("f" font-lock-function-name-face 2)
    ("MyType" font-lock-type-face 2)
    ("MyOther" font-lock-type-face)
    ("MyType" font-lock-type-face 3)
    ("MyOther" font-lock-type-face 2)
    ("MyType" font-lock-type-face 4)
    ("MyOther" font-lock-type-face 3)
    ("MyType" font-lock-type-face 5)
    ("MyType" font-lock-type-face 6)
    ("MyType" font-lock-type-face 7)
    ("MyOther" font-lock-type-face 4)
    ("(" nil)
    ("_" nil)
    ("MyType" font-lock-type-face 8)
    ("MyOther" font-lock-type-face 5)
    ("f" nil 4)
    ("-," nil)
    ("g" nil)))

(ert-deftest M2-ts-mode-tests-font-lock-member-access ()
  (M2-ts-mode-tests--should-faces
      "y = x.name + H#key + #L
z = x.?name or H#?key
" 4
    ("." font-lock-delimiter-face)
    ("#" font-lock-delimiter-face)
    ("#" font-lock-operator-face 2)
    (".?" font-lock-operator-face)
    ("#?" font-lock-operator-face)))

(ert-deftest M2-ts-mode-tests-font-lock-raw-string ()
  (M2-ts-mode-tests--should-faces
      "TEST ///
R = QQ[x]
if true then ideal x
///
" 3
    ("///" nil)
    ("R" nil)
    ("QQ" font-lock-type-face)
    ("if" font-lock-keyword-face)
    ("true" font-lock-constant-face)
    ("ideal" font-lock-builtin-face))
  (M2-ts-mode-tests--should-faces "TEST ///\nif true then ideal x\n///\n" 2
    ("if" font-lock-keyword-face)
    ("true" nil)
    ("ideal" nil)))

(ert-deftest M2-ts-mode-tests-font-lock-level-3-no-calls ()
  (M2-ts-mode-tests--should-faces "h 3\n" 3
    ("h" nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; indentation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(ert-deftest M2-ts-mode-tests-indent-brackets ()
  (M2-ts-mode-tests--should-indent
   "f = x -> (
    y := {
        x,
        x + 1};
    z := [y, {
        x}];
    apply(y, i -> (
        i + z))
)
"))

(ert-deftest M2-ts-mode-tests-indent-closing-brackets ()
  (M2-ts-mode-tests--should-indent
   "L = {
    1,
    2
}
M = matrix {
    {1, 2},
    {3, 4}
}
"))

(ert-deftest M2-ts-mode-tests-indent-continuation ()
  (M2-ts-mode-tests--should-indent
   "f = x ->
    x + 1
g = y -> (
    if y > 0
    then
        y
    else
        -y)
"))

(ert-deftest M2-ts-mode-tests-indent-other-nodes ()
  (M2-ts-mode-tests--should-indent
   "for i from 1 to 3 do
    print i
while x > 0 do
    x = x - 1
y = try
    f x
z = new HashTable from
    {a => 1}
"))

(ert-deftest M2-ts-mode-tests-indent-then-else ()
  (M2-ts-mode-tests--should-indent
   "f = x -> (
    if x > 0
    then 1
    else 2)
g = y -> (
    z := if y > 0
    then 1
    else 2;
    z)
"))

(ert-deftest M2-ts-mode-tests-indent-strings-and-comments ()
  (M2-ts-mode-tests--should-indent
   "f = x -> (
    s := \"first line
        second line\";
    t := ///
first
      second
///;
    -* a
         block comment *-
    x)
"))

(ert-deftest M2-ts-mode-tests-indent-blank-line ()
  (M2-ts-mode-tests--with-buffer "f = x -> (\n\n    x)\n" 3
    (forward-line)
    (indent-for-tab-command)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "f = x -> (\n    \n    x)\n")))
  (M2-ts-mode-tests--with-buffer "f = x -> (\n    x)\n" 3
    (end-of-line)
    (newline-and-indent)
    (should (equal (buffer-substring (line-beginning-position) (point))
                   "    "))))

(ert-deftest M2-ts-mode-tests-indent-electric ()
  (M2-ts-mode-tests--with-buffer "f = x -> (\n    x\n    )" 3
    (goto-char (point-max))
    (delete-char -1)
    (let ((electric-indent-mode t)
          (last-command-event ?\)))
      (self-insert-command 1))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "f = x -> (\n    x\n)"))))

(ert-deftest M2-ts-mode-tests-indent-typing ()
  ;; Unclosed brackets leave their tokens in an ERROR node.
  (M2-ts-mode-tests--should-indent-typing
   "(
    (
        (
        )
    )
)
")
  (M2-ts-mode-tests--should-indent-typing
   "{(
    [
        x
    ]
)}
")
  ;; An unclosed bracket is closed by a MISSING token.
  (M2-ts-mode-tests--should-indent-typing
   "f = x -> (
    y := {1};
    for i from 1 to 3 do (
        print(
            i)
    )
)
g = 3
"))

(ert-deftest M2-ts-mode-tests-indent-raw-string-brackets ()
  ;; Brackets in raw strings aren't unclosed brackets.
  (M2-ts-mode-tests--should-indent
   "doc ///
Headline
 the case n < 0 (see below
///
f = x -> (
    x + 1
)
y = 2
")
  ;; Nor do they close brackets.
  (M2-ts-mode-tests--should-indent
   "L = {
    ///(///,
    1
}
y = 2
")
  (M2-ts-mode-tests--should-indent-typing
   "doc ///
the case n < 0 (see below
///
f = x -> (
    x + 1
)
y = 2
")
  (M2-ts-mode-tests--should-indent-typing
   "L = {
    ///(///,
    1
}
y = 2
"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; definitions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defconst M2-ts-mode-tests--definitions
  "f = x -> x
y = 3
h = {Verbose => false} >> o -> x -> x
g ZZ := n -> n
g(ZZ, QQ) := (m, n) -> m
"
  "Macaulay2 code with function definitions and method installations.")

(ert-deftest M2-ts-mode-tests-imenu ()
  (M2-ts-mode-tests--with-buffer M2-ts-mode-tests--definitions 3
    (let ((index (funcall imenu-create-index-function)))
      (should (equal (mapcar #'car (cdr (assoc "Function" index)))
                     '("f" "h")))
      (should (equal (mapcar #'car (cdr (assoc "Method" index)))
                     '("g ZZ" "g(ZZ, QQ)"))))))

(ert-deftest M2-ts-mode-tests-imenu-operators ()
  (M2-ts-mode-tests--with-buffer "ZZ + QQ := (m, n) -> m
- ZZ := n -> n
ZZ ! := n -> n
" 3
    (let ((index (funcall imenu-create-index-function)))
      (should (equal (mapcar #'car (cdr (assoc "Method" index)))
                     '("ZZ + QQ" "- ZZ" "ZZ !"))))))

(ert-deftest M2-ts-mode-tests-defun ()
  (M2-ts-mode-tests--with-buffer M2-ts-mode-tests--definitions 3
    (goto-char (point-max))
    (beginning-of-defun)
    (should (looking-at-p (regexp-quote "g(ZZ, QQ)")))
    (should (equal (treesit-defun-name (treesit-defun-at-point))
                   "g(ZZ, QQ)"))
    (beginning-of-defun)
    (should (looking-at-p (regexp-quote "g ZZ")))
    (should (equal (treesit-defun-name (treesit-defun-at-point)) "g ZZ"))
    (beginning-of-defun)
    (should (looking-at-p (regexp-quote "h =")))
    (should (equal (treesit-defun-name (treesit-defun-at-point)) "h"))
    (beginning-of-defun)
    (should (looking-at-p (regexp-quote "f =")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; lists
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(ert-deftest M2-ts-mode-tests-forward-list ()
  (skip-unless (fboundp 'treesit-forward-list))
  (M2-ts-mode-tests--with-buffer "R = QQ<|x, (y, z)|>\n" 3
    (search-forward "<|")
    (goto-char (match-beginning 0))
    (forward-list)
    (should (looking-back (regexp-quote "|>") (line-beginning-position)))))

(ert-deftest M2-ts-mode-tests-show-paren ()
  (skip-unless (fboundp 'treesit-show-paren-data))
  (M2-ts-mode-tests--with-buffer "R = QQ<|x, y|>\n" 3
    (let ((open (search-forward "<|"))
          (close (search-forward "|>")))
      (goto-char (- open 2))
      (should (equal (funcall show-paren-data-function)
                     (list (- open 2) open (- close 2) close))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; language server
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar lsp-language-id-configuration)

(ert-deftest M2-ts-mode-tests-register-lsp ()
  (let ((lsp-language-id-configuration nil)
        (clients nil))
    (cl-letf (((symbol-value 'features) (cons 'lsp-mode features))
              ((symbol-function 'lsp-register-client)
               (lambda (client) (push client clients)))
              ((symbol-function 'make-lsp-client) #'list)
              ((symbol-function 'lsp-stdio-connection) #'ignore)
              ((symbol-function 'lsp-activate-on) #'ignore))
      (M2-ts-mode-register-lsp))
    (should (= (length clients) 1))
    (should (equal (alist-get 'M2-mode lsp-language-id-configuration) "M2"))
    (should (equal (alist-get 'M2-ts-mode lsp-language-id-configuration)
                   "M2"))))

(ert-deftest M2-ts-mode-tests-indent-raw-string ()
  ;; TAB at the start of a line indents like the previous line.
  (M2-ts-mode-tests--with-buffer "doc ///\n    Key\nfoo\n///\n" 3
    (forward-line 2)
    (let ((this-command 'indent-for-tab-command))
      (indent-for-tab-command))
    (should (equal (buffer-substring-no-properties (line-beginning-position)
                                                   (line-end-position))
                   "    foo")))
  ;; TAB on a blank line adds a level.
  (M2-ts-mode-tests--with-buffer "doc ///\n    Key\n    \n///\n" 3
    (forward-line 2)
    (end-of-line)
    (let ((this-command 'indent-for-tab-command))
      (indent-for-tab-command))
    (should (equal (buffer-substring-no-properties (line-beginning-position)
                                                   (line-end-position))
                   "        ")))
  ;; As in `M2-mode', brackets after the opening /// count.
  (M2-ts-mode-tests--with-buffer "TEST ///(\nfoo\n///\n" 3
    (forward-line 1)
    (let ((this-command 'indent-for-tab-command))
      (indent-for-tab-command))
    (should (equal (buffer-substring-no-properties (line-beginning-position)
                                                   (line-end-position))
                   "    foo")))
  ;; RET keeps the level.
  (M2-ts-mode-tests--with-buffer "doc ///\n    Key\n///\n" 3
    (forward-line 1)
    (end-of-line)
    (newline-and-indent)
    (should (equal (buffer-substring-no-properties (line-beginning-position)
                                                   (point))
                   "    ")))
  ;; A closing bracket doesn't reindent.
  (M2-ts-mode-tests--with-buffer "doc ///\n        Key\nf(x\n///\n" 3
    (forward-line 2)
    (end-of-line)
    (let ((electric-indent-mode t)
          (last-command-event ?\)))
      (self-insert-command 1))
    (should (equal (buffer-substring-no-properties (line-beginning-position)
                                                   (line-end-position))
                   "f(x)")))
  ;; Indenting the region leaves raw strings alone.
  (M2-ts-mode-tests--with-buffer "doc ///\n  Key\n      foo\n///\n" 3
    (indent-region (point-min) (point-max))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "doc ///\n  Key\n      foo\n///\n"))))

(ert-deftest M2-ts-mode-tests-syntax-raw-string ()
  ;; Raw strings are strings to `syntax-ppss', so the quotes, comment
  ;; starters, and brackets in them don't count.  An even number of
  ;; slashes doesn't end one, and /// in a string or comment doesn't
  ;; start one.
  (M2-ts-mode-tests--with-buffer "x = ///\"-*(///
y = (
    1)
z = ///a////b///
s = \"///\" -- ///
w = (
    2)
" 3
    (search-forward "-*")
    (should (eq (nth 3 (syntax-ppss)) t))
    (search-forward "1")
    (should-not (nth 8 (syntax-ppss)))
    (should (= (car (syntax-ppss)) 1))
    (search-forward "b")
    (should (eq (nth 3 (syntax-ppss)) t))
    (search-forward "2")
    (should-not (nth 8 (syntax-ppss)))
    (should (= (car (syntax-ppss)) 1))))

(ert-deftest M2-ts-mode-tests-fill-raw-string ()
  ;; Filling leaves raw strings alone, but not "..." strings.
  (let ((text "doc ///\nKey\n    foo\nDescription\n  Text\n    bar\n///\n"))
    (M2-ts-mode-tests--with-buffer text 3
      (search-forward "foo")
      (fill-paragraph)
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     text))))
  (M2-ts-mode-tests--with-buffer "s = \"foo\n    bar\"\n" 3
    (search-forward "foo")
    (fill-paragraph)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "s = \"foo bar\"\n"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; things
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declare-function treesit-thing-at "treesit" (pos thing &optional strict))

(ert-deftest M2-ts-mode-tests-things ()
  (skip-unless (fboundp 'treesit-thing-at))
  (M2-ts-mode-tests--with-buffer "x = 1 -- note\ns = \"str\"\n" 3
    (let ((note (progn (search-forward "note") (match-beginning 0)))
          (str (progn (search-forward "str") (match-beginning 0))))
      (should (equal (treesit-node-type (treesit-thing-at note 'comment))
                     "line_comment"))
      (should (equal (treesit-node-type (treesit-thing-at note 'text))
                     "line_comment"))
      (should (equal (treesit-node-type (treesit-thing-at str 'text))
                     "string_literal"))
      (should-not (treesit-thing-at str 'comment)))))

(ert-deftest M2-ts-mode-tests-forward-sentence ()
  (skip-unless (fboundp 'treesit-forward-sentence))
  (M2-ts-mode-tests--with-buffer "x = 1; y = 2
f = x -> (
    a := 1;
    b := a + 1;
    b)
" 3
    (forward-sentence)
    (should (looking-back (regexp-quote "x = 1;") (line-beginning-position)))
    (forward-sentence)
    (should (looking-back (regexp-quote "y = 2") (line-beginning-position)))
    (forward-sentence)
    (should (looking-back (regexp-quote "    b)") (line-beginning-position)))
    (search-backward "a :=")
    (forward-sentence)
    (should (looking-back (regexp-quote "a := 1;") (line-beginning-position)))
    (forward-sentence)
    (should (looking-back (regexp-quote "a + 1;") (line-beginning-position)))
    (forward-sentence)
    (should (looking-back (regexp-quote "    b)") (line-beginning-position)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; setup
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar treesit-major-mode-remap-alist)

(ert-deftest M2-ts-mode-tests-remap ()
  (skip-unless (boundp 'treesit-major-mode-remap-alist))
  (should (eq (alist-get 'M2-mode treesit-major-mode-remap-alist)
              'M2-ts-mode)))

(ert-deftest M2-ts-mode-tests-fallback ()
  (let ((parent (with-temp-buffer
                  (M2-mode)
                  (list font-lock-defaults indent-line-function))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'treesit-ready-p) #'ignore)
                ((symbol-function 'treesit-ensure-installed) #'ignore))
        (M2-ts-mode))
      (should (eq major-mode 'M2-ts-mode))
      (should-not (treesit-parser-list))
      (should-not treesit-font-lock-settings)
      (should (equal (list font-lock-defaults indent-line-function)
                     parent)))))

(provide 'M2-ts-mode-tests)

;;; M2-ts-mode-tests.el ends here
