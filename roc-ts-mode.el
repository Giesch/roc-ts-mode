;;; roc-ts-mode.el --- Roc programming language mode -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2023 Tad Lispy
;;
;; Author: Tad Lispy <tadeusz@lazurski.pl>
;;         Ajai Khatri Nelson <emacs@ajai.dev>
;; Maintainer: Tad Lispy <tadeusz@lazurski.pl>
;;             Ajai Khatri Nelson <emacs@ajai.dev>
;; Created: November 30, 2023
;; Version: 0.1-pre
;; Keywords: languages
;; Homepage: https://gitlab.com/tad-lispy/roc-ts-mode
;; Package-Requires: ((emacs "29.1"))
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;
;;; Commentary:
;;
;;  Roc is a strongly typed functional programming language inspired by Elm, but
;;  for variety of platforms. See https://www.roc-lang.org/.
;;
;;; Code:


(require 'treesit)
(require 'hideshow)
(require 'newcomment)
(require 'roc-ts-queries)
(require 'roc-ts-cli)

;;;; Custom variables

(defgroup roc-ts nil
  "Major mode for the Roc programming language."
  :group 'languages)

(defface roc-ts-crash-face
  '((t :inherit font-lock-warning-face :weight bold))
  "Face for the `crash' keyword."
  :group 'roc-ts)

(defface roc-ts-question-mark-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the early-return question mark operator."
  :group 'roc-ts)

(defcustom roc-ts-indent-offset nil
  "The basic indentation offset in `roc-ts-mode'.

If nil, use the value of `tab-width'."
  :type '(choice (integer :tag "Number of spaces" :value 4)
                 (const :tag "Use value of tab-width" nil))
  :safe (lambda (x) (or (natnump x) (null x)))
  :group 'roc-ts)

(defcustom roc-ts-indent-tabs-mode t
  "Whether to use tabs for indentation."
  :type 'boolean
  :safe #'booleanp
  :group 'roc-ts)

;;;; Commands

(defvar-keymap roc-ts-mode-map
  "C-c C-f" #'roc-ts-format
  "C-c C-b" #'roc-ts-build
  "C-c C-t" #'roc-ts-test
  "C-c C-r" #'roc-ts-run
  "C-c C-d" #'roc-ts-dev
  "C-c C-c" #'roc-ts-check
  "C-c C-e" #'roc-ts-repl
  "C-c C-s C-a" #'roc-ts-start-app
  "C-c C-s C-p" #'roc-ts-start-pkg
  "C-c C-s C-u" #'roc-ts-start-update)

(defvar roc-ts-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; comments "# ...\n"
    (modify-syntax-entry ?\# "<" table)
    (modify-syntax-entry ?\n ">" table)

    ;; spaces
    (modify-syntax-entry ?\s " " table)
    (modify-syntax-entry ?\t " " table)

    ;; strings
    (modify-syntax-entry ?\" "\"" table)
    ;; characters (can be treated as strings)
    (modify-syntax-entry ?\' "\"" table)

    ;; parens
    (modify-syntax-entry ?\( "()" table)
    (modify-syntax-entry ?\) ")(" table)
    (modify-syntax-entry ?\{ "(}" table)
    (modify-syntax-entry ?\} "){" table)
    (modify-syntax-entry ?\[ "(]" table)
    (modify-syntax-entry ?\] ")[" table)

    ;; part of symbol
    (modify-syntax-entry ?\_ "_" table)
    (modify-syntax-entry ?\! "_" table) ; can also be NOT
    (modify-syntax-entry ?\$ "_" table) ; can also be string interpolation

    ;; unused
    (modify-syntax-entry ?\` "@" table)
    (modify-syntax-entry ?\; "@" table)
    (modify-syntax-entry ?\~ "@" table)

    ;; escape character
    (modify-syntax-entry ?\\ "\\" table)

    ;; punctuation
    (mapc (lambda (x)
            (modify-syntax-entry x "." table))
          "^%&|*+,-./:<=>?@")

    table))

;;;###autoload
(define-derived-mode roc-ts-mode prog-mode "Roc"
  "Major mode for the Roc programming language."
  :group 'roc-ts
  (setq-local indent-tabs-mode roc-ts-indent-tabs-mode)
  (when roc-ts-indent-offset
    (setq-local tab-width roc-ts-indent-offset))
  (setq-local comment-start "#"
              comment-start-skip (rx (one-or-more "#") (zero-or-more blank))
              comment-column 0)
  (when (treesit-ready-p 'roc)
    (treesit-parser-create 'roc)
    (roc-ts--ts-setup)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.roc\\'" . roc-ts-mode))
;;;###autoload
(add-to-list 'interpreter-mode-alist '("roc" . roc-ts-mode))

(add-to-list 'treesit-language-source-alist
             '(roc . ("https://github.com/Giesch/tree-sitter-roc/"
                       "2026-11-02.01")))

;;;###autoload
(defun roc-ts-install-treesit-grammar ()
  "Install the tree-sitter grammar for Roc.

Uses `treesit-install-language-grammar'."
  (interactive)
  (treesit-install-language-grammar 'roc))

;;;; Private

(defun roc-ts--fontify-inferred-associated-annotation (node override start end &rest _)
  "Fontify an inferred name as a derive unless its definition follows.
NODE is the inferred annotation or its identifier.  OVERRIDE, START, and
END are passed to `treesit-fontify-with-override'."
  (let* ((annotation (if (equal (treesit-node-type node) "identifier")
                         (treesit-node-parent (treesit-node-parent node))
                       node))
         (name (if (eq node annotation)
                   (treesit-node-child (treesit-node-child node 0 t) 0 t)
                 node))
         (text (treesit-node-text name t))
         (next (treesit-node-next-sibling annotation t)))
    (while (and next (member (treesit-node-type next)
                            '("line_comment" "doc_comment")))
      (setq next (treesit-node-next-sibling next t)))
    (let* ((definition (and next
                            (equal (treesit-node-type next) "value_declaration")
                            (treesit-node-child
                             (treesit-node-child
                              (treesit-node-child next 0 t) 0 t) 0 t)))
           (explicit (and definition
                          (equal (treesit-node-type definition) "identifier")
                          (equal text (treesit-node-text definition t))))
           (face (if (and (member text '("is_eq" "to_hash" "parser_for"
                                        "encoder_for" "map" "map!"))
                          (not explicit))
                     'font-lock-function-name-face
                   'font-lock-variable-name-face)))
      (treesit-fontify-with-override
       (treesit-node-start name) (treesit-node-end name)
       face override start end))))

(defun roc-ts--indent-offset (&rest _)
  (or roc-ts-indent-offset
      tab-width))

(defvar roc-ts--ts-indent-rules
  `(;; The app header should be in the first column:
    ((node-is ,(rx bos (or "file" "app_header" "app") eos)) column-0 0)
    ;; Node types that should be at the same indentation level as their parents:
    ;; - closing brackets
    ((n-p-gp ,(rx (or "]" "}" ")")) nil nil) parent-bol 0)
    ;; - | in a pattern match
    ((n-p-gp ,(rx bos "|" eos) "disjunct_pattern" nil) parent-bol 0)
    ;; TODO: handle this case
    ((n-p-gp nil ,(rx bos "tag_type" eos) nil) no-indent 0)
    ;; - all top-level things
    ((parent-is "file") parent-bol 0)
    ;; - type annotations and the LHS of value declarations
    ((n-p-gp ,(rx bos "decl_left" eos) ,(rx bos "value_declaration" eos) nil) parent-bol 0)
    ;; - else, else if, then
    ((n-p-gp ,(rx bos (or "else" "else_if" "then") eos) "if_expr" nil) parent-bol 0)
    ;; - input types (and commas) in function types
    ((match nil ,(rx bos "function_type" eos) ,(rx bos "param" eos)) parent-bol 0)
    ((match ,(rx bos "," eos) ,(rx bos "function_type" eos)) parent-bol 0)
    ;; - multi-part identifiers (e.g., with "!" at the end)
    ((n-p-gp nil ,(rx bos "identifier" eos) nil) parent-bol 0)
    ;; Everything else should be indented one level further then its parent:
    (catch-all parent-bol ,#'roc-ts--indent-offset))
  "Rules for indenting Roc code based on tree-sitter.

This is assigned to an entry of `treesit-simple-indent-rules'.")

;; see `treesit-simple-indent-presets'
(defun roc-ts--first-sibling-bol (_n parent &rest _)
  (save-excursion
    (goto-char (treesit-node-start (treesit-node-child parent 0)))
    (back-to-indentation)
    (point)))

(defconst roc-ts--next-line-further-indent-regex
  (rx (group
       (or "=" "[" "{" "(" "->" "=>" "|" ":"
           (seq word-start
                (or "else" "expect" "where" "dbg" "app" "package" "platform" "module" "exposes" "import" "packages" "requires" "provides")
                word-end)))
      (*? (syntax whitespace))
      (? "#" (* not-newline))
      eol)
  "A regex matching lines where the next line should probably be indented further.")

(defun roc-ts--prev-line ()
  "Go to the previous line. Throw an error if we're already on the first line."
  (interactive)
  (let ((old-point (point)))
    (forward-line -1)
    (when (and (bobp)
               (eq (line-number-at-pos (point)) (line-number-at-pos old-point)))
      (goto-char old-point)
      (error "Already on first line"))))

(defun roc-ts--last-nonblank-line ()
  "Go to the previous line, and keep going until we get to a non-blank one."
  (roc-ts--prev-line)
  (while (string-match-p (rx bol (* blank)
                             (? "#" (* not-newline)) ;If there's just a comment, it's still a blank line
                             eol)
                         (buffer-substring (pos-bol) (pos-eol)))
    (roc-ts--prev-line)))

(defun roc-ts--line-string ()
  "Return the current line as a string."
  (buffer-substring (pos-bol) (pos-eol)))

(defun roc-ts--line-match (regex)
  "Does the current line match this REGEX? Save match data."
  (string-match regex (roc-ts--line-string)))

(defun roc-ts--line-match-p (regex)
  "Does the current line match this REGEX? Don't save match data."
  (string-match-p regex (roc-ts--line-string)))

(defun roc-ts--line-indent-level ()
  "Return column where the text of the current line begins."
  (progn (beginning-of-line-text)
         (current-column)))

(defun roc-ts--indent-line ()
  "Like `treesit-indent', but handle some cases it gets wrong for Roc."
  (if-let* ((target-indent-level
             (without-restriction
               (or
                ;; When the last line ends with things in `roc-ts--next-line-further-indent-regex'
                ;; (like "->" or "[when ...] is").
                (ignore-errors
                  (save-excursion
                    (unless (roc-ts--line-match-p (rx bol (* blank) (any ")]}")))
                      ;; Go back to last non-blank line
                      (roc-ts--last-nonblank-line)
                      (and (roc-ts--line-match roc-ts--next-line-further-indent-regex)
                           (progn
                             ;; Shouldn't be in a comment
                             (goto-char (+ (pos-bol) (match-beginning 0)))
                             (not (equal (treesit-node-type (treesit-node-at (point)))
                                         "line_comment")))
                           ;; 4 + indent level of this line
                           (+ (roc-ts--line-indent-level)
                              (roc-ts--indent-offset))))))
                ;; Right after an app/module declaration
                ;; (see after-app tests in roc-ts-mode-newline-and-indent.erts)
                (ignore-errors
                  (save-excursion
                    (roc-ts--last-nonblank-line)
                    (end-of-line)
                    (let* ((node (treesit-node-at (point)))
                           (parent (treesit-node-parent node)))
                      (and (or
                            ;; it's the root node itself
                            (null (treesit-node-parent node))
                            ;; it's a child of the root node
                            (null (treesit-node-parent parent))
                            ;; it's the closing curly in an app/module declaration
                            (and (or (equal (treesit-node-type node) "}")
                                     (equal (treesit-node-type node) "]"))
                                 (or (equal (treesit-node-type parent) "packages_list")
                                     (equal (treesit-node-type parent) "module_exposes"))))
                           0))))))))
      (let ((position-within-line-text (- (point) (save-excursion (beginning-of-line-text) (point)))))
        (indent-line-to target-indent-level)
        (forward-char position-within-line-text))
    (treesit-indent)))

(defvar roc-ts--ts-simple-imenu-settings
  `(("Definition" ,(rx bos "value_declaration" eos) nil nil)
    ("Variable" ,(rx bos "var_declaration" eos) nil nil)
    ("Type alias" ,(rx bos "alias_type_def" eos) nil nil)
    ("Opaque type" ,(rx bos "opaque_type_def" eos) nil nil)
    ("Nominal type" ,(rx bos "nominal_type_def" eos) nil nil))
  "Rules for finding `imenu' entries in Roc code based on tree-sitter.")

(defun roc-ts--ts-defun-p (node)
  "Return non-nil if NODE is a declaration or a top-level construct in Roc.

This is used as the `cdr' of `treesit-defun-type-regexp'."
  (or (member (treesit-node-type node) '("value_declaration" "var_declaration"))
      (string-match-p (rx "type_def") (treesit-node-type node))
      (equal (treesit-node-type (treesit-node-parent node)) "file")))

(defun roc-ts--ts-defun-name (node)
  "Return the name of the type or value being declared at NODE in Roc.

If NODE is not a defun or has no name, return nil.

This is assigned to `treesit-defun-name-function'."
  (pcase (treesit-node-type node)
    ("value_declaration"
     (let* ((pattern (treesit-node-child-by-field-name node "pattern"))
            (identifier (car (treesit-filter-child
                              pattern
                              (lambda (child)
                                (equal (treesit-node-type child)
                                       "identifier_pattern"))))))
       (treesit-node-text (or identifier pattern) t)))
    ("var_declaration"
     (treesit-node-text (treesit-node-child-by-field-name node "name") t))
    ((or "alias_type_def" "opaque_type_def" "nominal_type_def")
     (let ((name (treesit-node-child-by-field-name node "name")))
       (treesit-node-text
        (car (treesit-filter-child
              name (lambda (child)
                     (equal (treesit-node-type child) "concrete_type"))))
        t)))))

(defun roc-ts--ts-setup ()
  "Setup Tree Sitter for the Roc mode."

  (setq-local treesit-font-lock-settings
              (apply #'treesit-font-lock-rules
                     (append
                      (mapcan
                       (lambda (section)
                         (list :language 'roc :override t
                               :feature (car section) (cdr section)))
                       roc-ts--generated-font-lock-queries)
                      (list :language 'roc :override t
                            :feature 'modules
                            ;; Dependency aliases introduce package namespaces.
                            ;; Capture only the name, preserving the keyword,
                            ;; URL, and punctuation faces around it.
                            '((platform_ref (identifier) @font-lock-constant-face)
                              (package_ref (identifier) @font-lock-constant-face)
                              (import_ident (identifier) @font-lock-constant-face))
                            :language 'roc :override t
                            :feature 'definition-names
                            '((inferred_associated_annotation
                               name: (annotation_pre_colon
                                      (identifier) @roc-ts--fontify-inferred-associated-annotation)))
                            ;; The shared exposed-name capture treats every name
                            ;; as a variable use.  Restore type styling for
                            ;; uppercase names, keeping qualified prefixes as
                            ;; namespaces.  Lowercase functions and values have
                            ;; identical syntax here; distinguishing them needs
                            ;; semantic information.
                            :language 'roc :override t :feature 'types
                            '((import_expr
                               exposing: (exposes_list
                                          (ident (module) @font-lock-type-face)))
                              (module_header
                               (module_exposes
                                (ident (module) @font-lock-type-face)))
                              (qualified_exposed_name
                               (module) @font-lock-constant-face)
                              (qualified_exposed_name
                               segment: (module) @font-lock-type-face :anchor)
                              (renamed_exposed_item
                               name: (module) @font-lock-type-face)
                              (renamed_exposed_item
                               alias: (module) @font-lock-type-face)
                              (wildcard_exposed_item
                               name: (module) @font-lock-type-face))))))

  (setq-local treesit-font-lock-feature-list
              '((comments doc-comments definition-names)
                (keywords strings string-escapes types type-variables tag-types)
                (numbers errors early-return)
                (record-field-declaration record-field-access tags variable-use function-calls modules operators delimiters brackets arrows lambdas assignments)))

  (setq-local treesit-defun-type-regexp (cons "" #'roc-ts--ts-defun-p)
              treesit-defun-name-function #'roc-ts--ts-defun-name
              treesit-simple-imenu-settings roc-ts--ts-simple-imenu-settings)

  (setf (alist-get 'roc treesit-simple-indent-rules)
        roc-ts--ts-indent-rules)

  (treesit-major-mode-setup)

  (setq indent-line-function #'roc-ts--indent-line))

;;;; Hideshow
(setf (alist-get 'roc-ts-mode hs-special-modes-alist)
      `(,roc-ts--next-line-further-indent-regex ;START
        ""                                   ;END
        ,(rx "#")                            ;COMMENT-START
        roc-ts--hideshow-end-of-block))         ;FORWARD-SEXP-FUNC

(defun roc-ts--hideshow-end-of-block (_arg)
  "Go to the end of the current block that should be folded."
  (let ((started-with-bracket-p (looking-at-p (rx (any "[{("))))
        (node (treesit-node-at (point))))
    (goto-char (treesit-node-end (treesit-node-parent node)))
    (when (and started-with-bracket-p (memq (char-before) '(?\) ?\] ?\})))
      (backward-char))))

;;;; Footer

(provide 'roc-ts-mode)

;;; roc-ts-mode.el ends here
