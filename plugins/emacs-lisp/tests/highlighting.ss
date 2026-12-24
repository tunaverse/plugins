#!tuna
(import (tuna) (test) (emacs-lisp) (treesit-install-test installed))

(test "Emacs Lisp is coloured by tree-sitter-elisp's queries once its grammar is built"
  (treesit-install-test/installed:runs-become emacs-lisp:mode
    ";; Greets.\n(defun greet (name &optional n)\n  \"Doc.\"\n  (message #'car ?a 42 :done nil))\n"
    '((";; Greets." comment) ("defun" keyword) ("greet" function) ("name" variable.parameter) ("&optional" keyword)
      ("n" variable.parameter) ("\"Doc.\"" string.documentation) ("car" function) ("?a" number) ("42" number)
      (":done" constant) ("nil" constant.builtin))))
