;;; glyth-mode.el --- Major mode for editing Glyth files -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Laluxx

;; Author: Laluxx
;; Version: 1.0.0
;; Package-Requires: ((emacs "24.3"))
;; Keywords: languages
;; URL: https://github.com/laluxx/glyth-mode

;;; Commentary:

;; Major mode for editing Glyth files (.glth) with syntax highlighting,
;; indentation support, imenu integration, and proper comment handling.

;; TODO FIX Docstrings syntax highlighting and indentation after single line docstrings.

;;; Code:

(defgroup glyth nil
  "Major mode for editing Glyth files."
  :group 'languages
  :prefix "glyth-")

(defcustom glyth-indent-level 4
  "Number of spaces for each indentation level in `glyth-mode'."
  :type 'integer
  :group 'glyth
  :safe #'integerp)

;;; Syntax table

(defvar glyth-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; Lisp-style comments: semicolon
    (modify-syntax-entry ?\; "<" table)
    (modify-syntax-entry ?\n ">" table)
    
    ;; Strings
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    
    ;; Character literals
    (modify-syntax-entry ?' "\"" table)
    
    ;; Word constituents
    (modify-syntax-entry ?_ "_" table)
    
    ;; Operators as punctuation
    (modify-syntax-entry ?: "." table)
    (modify-syntax-entry ?= "." table)
    (modify-syntax-entry ?< "." table)
    (modify-syntax-entry ?> "." table)
    (modify-syntax-entry ?+ "." table)
    (modify-syntax-entry ?- "." table)
    (modify-syntax-entry ?% "." table)
    (modify-syntax-entry ?& "." table)
    (modify-syntax-entry ?| "." table)
    (modify-syntax-entry ?^ "." table)
    (modify-syntax-entry ?~ "." table)
    (modify-syntax-entry ?! "." table)
    table)
  "Syntax table for `glyth-mode'.")

;;; Font-lock

(defconst glyth-keywords
  '("defn" "return" "display" "if" "else" "while" "for" "break" "continue")
  "Glyth keywords.")

(defconst glyth-types
  '("void" "i32" "i64" "i8" "i16" "i128"
    "u32" "u64" "u8" "u16" "u128"
    "f32" "f64" "bool" "char" "str")
  "Glyth type names.")

(defvar glyth-font-lock-keywords
  `(;; Keywords
    (,(regexp-opt glyth-keywords 'symbols) . font-lock-keyword-face)
    
    ;; Types
    (,(regexp-opt glyth-types 'symbols) . font-lock-type-face)
    
    ;; Function definitions: defn name :: type
    ("\\<defn\\s-+\\(\\(?:\\sw\\|\\s_\\)+\\)\\s-*::"
     (1 font-lock-function-name-face))
    
    ;; Docstrings (first string literal after opening brace)
    (glyth--match-docstring (0 font-lock-doc-face t))
    
    ;; Regular string literals (non-docstrings)
    ("\"\\(?:[^\"\\]\\|\\\\.\\)*\"" . font-lock-string-face)
    
    ;; Character literals
    ("'\\(?:[^'\\]\\|\\\\.\\)'" . font-lock-string-face)
    
    ;; Operators
    ("::\\|->\\|=>\\|&&\\|||\\|[{}()\\[\\]]" . font-lock-builtin-face))
  "Font-lock keywords for `glyth-mode'.")

(defun glyth--match-docstring (limit)
  "Match docstrings for font-lock up to LIMIT.
A docstring is a string literal that appears as the first
non-whitespace/comment token after a function's opening brace."
  (catch 'found
    (while (re-search-forward "\\<defn\\>" limit t)
      (let ((defn-start (match-beginning 0)))
        ;; Find the opening brace
        (when (re-search-forward "{" limit t)
          (let ((brace-pos (match-beginning 0)))
            (save-excursion
              (goto-char (1+ brace-pos))
              (skip-chars-forward " \t\n")
              ;; Skip comments
              (while (looking-at ";.*$")
                (forward-line 1)
                (skip-chars-forward " \t\n"))
              ;; Check if we're at a string
              (when (looking-at "\"\\(?:[^\"\\]\\|\\\\.\\)*\"")
                (set-match-data (list (match-beginning 0) (match-end 0)))
                (goto-char (match-end 0))
                (throw 'found t)))))))))

;;; Indentation

(defun glyth-indent-line ()
  "Indent current line as Glyth code."
  (interactive)
  (let* ((pos (point))
         (indent (glyth--calculate-indentation)))
    (when indent
      (save-excursion
        (beginning-of-line)
        (skip-chars-forward " \t")
        (let ((shift (- indent (current-column))))
          (when (not (zerop shift))
            (indent-line-to indent)
            (setq pos (+ pos shift))))))
    (when (< (current-column) indent)
      (move-to-column indent))))

(defun glyth--calculate-indentation ()
  "Calculate the indentation for the current line."
  (save-excursion
    (beginning-of-line)
    (let ((ppss (syntax-ppss))
          (cur-indent (current-indentation)))
      (cond
       ;; Inside a string (docstring continuation)
       ((nth 3 ppss)
        (if (glyth--in-docstring-p)
            0  ; Docstring continuation lines start at column 0
          cur-indent))
       
       ;; Line starts with closing brace
       ((looking-at "^[ \t]*}")
        (glyth--closing-brace-indent))
       
       ;; First line in buffer
       ((bobp) 0)
       
       ;; Default: calculate based on previous line
       (t (glyth--default-indent))))))

(defun glyth--in-docstring-p ()
  "Return non-nil if point is in a docstring."
  (save-excursion
    (let ((ppss (syntax-ppss)))
      (when (nth 3 ppss)  ; In a string
        (goto-char (nth 8 ppss))  ; Go to string start
        ;; Check if this string is right after a {
        (skip-chars-backward " \t\n")
        ;; Also skip comments
        (while (and (not (bobp))
                    (save-excursion
                      (beginning-of-line)
                      (looking-at "^[ \t]*;")))
          (forward-line -1)
          (end-of-line)
          (skip-chars-backward " \t"))
        (and (eq (char-before) ?{)
             ;; And the { is part of a defn
             (save-excursion
               (backward-char)
               (skip-chars-backward " \t\n")
               (skip-chars-backward "^[:space:]")
               (looking-back "\\<defn\\s-+\\(?:\\sw\\|\\s_\\)+\\s-*::\\s-*\\(?:\\sw\\|\\s_\\)+\\s-*"
                             (line-beginning-position -5))))))))

(defun glyth--closing-brace-indent ()
  "Calculate indentation for a line starting with closing brace."
  (save-excursion
    (beginning-of-line)
    (forward-char)
    (backward-up-list)
    (current-indentation)))

(defun glyth--default-indent ()
  "Calculate default indentation based on previous lines."
  (save-excursion
    (forward-line -1)
    ;; Skip empty lines and comments
    (while (and (not (bobp))
                (looking-at "^[ \t]*$\\|^[ \t]*;"))
      (forward-line -1))
    (let ((prev-indent (current-indentation))
          (prev-ppss (syntax-ppss)))
      (cond
       ;; Previous line is in a docstring
       ((nth 3 prev-ppss)
        ;; After a docstring, use the indentation of the line with the opening brace
        (goto-char (nth 8 prev-ppss))
        (beginning-of-line)
        (skip-chars-backward " \t\n")
        (while (and (not (bobp))
                    (save-excursion
                      (beginning-of-line)
                      (looking-at "^[ \t]*;")))
          (forward-line -1)
          (end-of-line)
          (skip-chars-backward " \t"))
        (when (eq (char-before) ?{)
          (back-to-indentation)
          (+ (current-indentation) glyth-indent-level)))
       
       ;; Previous line ends with opening brace
       ((progn
          (end-of-line)
          (skip-chars-backward " \t")
          (eq (char-before) ?{))
        (back-to-indentation)
        ;; Check if next non-comment line is a docstring
        (save-excursion
          (forward-line)
          (beginning-of-line)
          ;; Skip comments
          (while (and (not (eobp))
                      (looking-at "^[ \t]*;"))
            (forward-line))
          (skip-chars-forward " \t")
          (if (looking-at "\"")
              2  ; Docstring indentation
            (+ prev-indent glyth-indent-level))))
       
       ;; Otherwise keep same indentation
       (t prev-indent)))))

(defun glyth--is-docstring-start-p ()
  "Return non-nil if point is at the start of a docstring."
  (save-excursion
    (skip-chars-backward " \t\n")
    ;; Skip comments
    (while (and (not (bobp))
                (save-excursion
                  (beginning-of-line)
                  (looking-at "^[ \t]*;")))
      (forward-line -1)
      (end-of-line)
      (skip-chars-backward " \t"))
    (and (eq (char-before) ?{)
         (save-excursion
           (backward-char)
           (skip-chars-backward " \t\n")
           (skip-chars-backward "^[:space:]")
           (looking-back "\\<defn\\s-+\\(?:\\sw\\|\\s_\\)+\\s-*::\\s-*\\(?:\\sw\\|\\s_\\)+"
                         (line-beginning-position -3))))))

;;; Imenu support

(defun glyth-imenu-create-index ()
  "Create an imenu index for Glyth functions."
  (let ((index nil))
    (goto-char (point-min))
    (while (re-search-forward "^[ \t]*defn[ \t]+\\(\\(?:\\sw\\|\\s_\\)+\\)[ \t]*::" nil t)
      (push (cons (match-string-no-properties 1)
                  (match-beginning 1))
            index))
    (nreverse index)))

;;; Xref support

(defun glyth-xref-backend ()
  "Return the xref backend for `glyth-mode'."
  'glyth)

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql glyth)))
  "Return the identifier at point."
  (let ((bounds (bounds-of-thing-at-point 'symbol)))
    (when bounds
      (buffer-substring-no-properties (car bounds) (cdr bounds)))))

(cl-defmethod xref-backend-definitions ((_backend (eql glyth)) identifier)
  "Find definitions of IDENTIFIER."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil)
          (locations nil))
      (while (re-search-forward
              (concat "^[ \t]*defn[ \t]+" (regexp-quote identifier) "[ \t]*::")
              nil t)
        (push (xref-make (format "defn %s" identifier)
                        (xref-make-buffer-location
                         (current-buffer)
                         (match-beginning 0)))
              locations))
      (nreverse locations))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql glyth)))
  "Return a completion table for identifiers."
  (let ((identifiers nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*defn[ \t]+\\(\\(?:\\sw\\|\\s_\\)+\\)[ \t]*::" nil t)
        (push (match-string-no-properties 1) identifiers)))
    identifiers))

;;; Mode definition

;;;###autoload
(define-derived-mode glyth-mode prog-mode "Glyth"
  "Major mode for editing Glyth files.

\\{glyth-mode-map}"
  :group 'glyth
  :syntax-table glyth-mode-syntax-table
  
  ;; Font-lock
  (setq-local font-lock-defaults
              '(glyth-font-lock-keywords
                nil nil nil nil
                (font-lock-syntactic-face-function . glyth--syntactic-face)))
  
  ;; Indentation
  (setq-local indent-line-function #'glyth-indent-line)
  (setq-local tab-width glyth-indent-level)
  (setq-local electric-indent-chars
              (append '(?{ ?} ?\n) electric-indent-chars))
  
  ;; Comments
  (setq-local comment-start "; ")
  (setq-local comment-end "")
  (setq-local comment-start-skip ";+ *")
  (setq-local comment-use-syntax t)
  
  ;; Imenu - directly return function list
  (setq-local imenu-create-index-function #'glyth-imenu-create-index)
  
  ;; Xref
  (add-hook 'xref-backend-functions #'glyth-xref-backend nil t)
  
  ;; Beginning/end of defun
  (setq-local beginning-of-defun-function #'glyth-beginning-of-defun)
  (setq-local end-of-defun-function #'glyth-end-of-defun))

(defun glyth--syntactic-face (ppss)
  "Return syntactic face for position with parse state PPSS."
  (cond
   ((nth 3 ppss)  ; In string
    (if (save-excursion
          (goto-char (nth 8 ppss))
          (glyth--is-docstring-start-p))
        font-lock-doc-face
      font-lock-string-face))
   ((nth 4 ppss) font-lock-comment-face)
   (t nil)))

;;; Navigation

(defun glyth-beginning-of-defun (&optional arg)
  "Move backward to the beginning of a function definition.
With ARG, do it that many times."
  (interactive "^p")
  (unless arg (setq arg 1))
  (let ((case-fold-search nil))
    (if (< arg 0)
        (glyth-end-of-defun (- arg))
      (dotimes (_ arg)
        (when (re-search-backward "^[ \t]*defn[ \t]+" nil t)
          (beginning-of-line))))))

(defun glyth-end-of-defun (&optional arg)
  "Move forward to the end of a function definition.
With ARG, do it that many times."
  (interactive "^p")
  (unless arg (setq arg 1))
  (let ((case-fold-search nil))
    (if (< arg 0)
        (glyth-beginning-of-defun (- arg))
      (dotimes (_ arg)
        (when (re-search-forward "^[ \t]*defn[ \t]+" nil t)
          (when (re-search-forward "{" nil t)
            (backward-char)
            (forward-sexp)
            (forward-line)))))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.glth\\'" . glyth-mode))

(provide 'glyth-mode)

;;; glyth-mode.el ends here
