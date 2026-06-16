;;; pollen-mode.el --- Major mode for editing Pollen source files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: pollen-mode contributors
;; URL: https://github.com/otherjoel/pollen-mode
;; Keywords: languages, pollen, racket, polymode
;; License: LGPL-3.0-only
;; Version: 3.2
;; Package-Requires: ((emacs "28.1") (racket-mode "1"))

;;; Commentary:
;; Major mode for Pollen source files (.pm, .pmd, .pp, .ptml, .p).
;; Derived from racket-mode.  Adds PEG-based syntax highlighting
;; for ◊ command characters, tags, content blocks, data blocks,
;; inline Racket expressions, comments, and malformed constructs.
;;
;; Fontification uses PEG grammars for accurate highlighting of
;; Pollen's ◊-based syntax, layered on top of racket-mode's
;; existing font-lock for embedded Racket code.
;;
;; Polymode support:
;; - poly-pollen-hostmode for use as a Polymode host.
;; - poly-racket-pollen-innermode for embedded Racket sexps.
;; Custom innermodes (e.g. for JS/CSS in ◊script/◊style tags)
;; may be added by the user following the same pattern.
;;
;; Features:
;; - PEG-based syntax highlighting for all Pollen constructs
;; - Pollen function keyword highlighting inside Racket code
;; - Command character insertion (bound to @)
;; - Tag navigation (C-c C-[, C-c C-])
;; - Polymode integration for multi-language files

;;; Code:

(require 'peg)
(require 'cl-lib)
(declare-function racket-mode "racket-mode")
(defvar poly-pollen-hostmode)


;; --- Constants

(defconst pollen-command-char-code ?\u25CA)
(defconst pollen-command-char (char-to-string pollen-command-char-code))
(defconst pollen-command-char-target "@")


;; --- PEG rules for Pollen syntax

(define-peg-rule pollen/cmd-char ()
  (or "◊" "@"))

(define-peg-rule pollen/not-delim ()
  (and (not [" \t\n" ?\( ?\) ?\[ ?\] ?\{ ?\} ?\" ?\' ?\, ?\; ?\# ?\| ?\\ ?\`])
       (any)))

(define-peg-rule pollen/racket-id ()
  (+ pollen/not-delim))

(define-peg-rule pollen/prefix ()
  (or "#'" "#`" "#," "'" "`" ","))

(define-peg-rule pollen/tag ()
  (and pollen/cmd-char (opt pollen/prefix) pollen/racket-id))

(define-peg-rule pollen/expr-block ()
  (and pollen/cmd-char "{" (* (and (not "}") (any))) "}"))

(define-peg-rule pollen/datum-block ()
  (and pollen/cmd-char "[" (* (and (not "]") (any))) "]"))

(define-peg-rule pollen/verbatim-block ()
  (and pollen/cmd-char "|" (* (and (not "|") (any))) "|"))

(define-peg-rule pollen/comment-block ()
  (and pollen/cmd-char ";" "{" (* (and (not "}") (any))) "}"))

(define-peg-rule pollen/comment-line ()
  (and pollen/cmd-char ";" (* (and (not "\n") (any))) (or "\n" eob)))

(define-peg-rule pollen/comment ()
  (or pollen/comment-block pollen/comment-line))

(define-peg-rule pollen/malformed ()
  (and pollen/cmd-char (+ [" \t"])))

(define-peg-rule pollen/lang-line ()
  (and bol "#lang " (* (and (not "\n") (any))) (or "\n" eob)))


;; --- Tag structure

(cl-defstruct (pollen-tag
               (:constructor pollen--make-tag)
               (:copier nil))
  name lb rb)

(defun pollen--matched-right-brace-pos (pos)
  (save-excursion
    (goto-char pos)
    (when (looking-at "|") (forward-char))
    (when (= (char-after) ?{)
      (ignore-errors (forward-sexp 1) (1- (point))))))


;; --- Thing at point for tags

(put 'pollen--tag 'bounds-of-thing-at-point 'pollen--bounds-of-tag-at-point)

(defconst pollen--skip-chars "^[:space:]()[]{}\"'`;#|\\\n")

(defun pollen--bounds-of-tag-at-point ()
  (let ((beg (save-excursion
               (skip-chars-backward pollen--skip-chars)
               (when (looking-at (regexp-quote pollen-command-char))
                 (point)))))
    (when beg
      (let ((end (save-excursion
                   (goto-char beg)
                   (skip-chars-forward pollen--skip-chars)
                   (if (and (= (point) (1+ beg)) (looking-at ";"))
                       (1+ (point))
                     (point)))))
        (when (> end beg)
          (cons beg end))))))

(defun pollen-tag-at-point (&optional no-properties)
  (thing-at-point 'pollen--tag no-properties))

(defun pollen--get-current-tagobj ()
  (let ((parse-sexp-lookup-properties nil))
    (cl-labels ((make-tag ()
                  (when-let* ((tag (pollen-tag-at-point t))
                              (bounds (bounds-of-thing-at-point 'pollen--tag))
                              (name (substring tag 1))
                              ((not (string-empty-p name)))
                              (lb-pos (if (= (char-after (cdr bounds)) ?|)
                                          (1+ (cdr bounds))
                                        (cdr bounds)))
                              (rb-pos (pollen--matched-right-brace-pos lb-pos)))
                    (pollen--make-tag :name name :lb lb-pos :rb rb-pos))))
      (or (make-tag)
          (save-excursion
            (let (result)
              (while (and (null result)
                          (progn (skip-chars-backward "^{}") (not (bobp))))
                (cond ((= ?} (char-before))
                       (backward-sexp 1))
                      ((= ?{ (char-before))
                       (backward-char 2)
                       (setq result (make-tag)))))
              result))))))

(defun pollen--goto-enclosing-left-brace ()
  (interactive)
  (when-let* ((tag (pollen--get-current-tagobj))
              (pos (pollen-tag-lb tag)))
    (goto-char pos)))

(defun pollen--goto-enclosing-right-brace ()
  (interactive)
  (when-let* ((tag (pollen--get-current-tagobj))
              (pos (pollen-tag-rb tag)))
    (goto-char pos)))


;; --- Insert command character

(defun pollen-insert-target ()
  (interactive)
  (cond ((use-region-p)
         (let ((text (buffer-substring-no-properties (region-beginning) (region-end))))
           (delete-region (region-beginning) (region-end))
           (insert pollen-command-char "{" text "}")
           (backward-char (1+ (length text)))))
        ((string= (char-to-string (preceding-char)) pollen-command-char)
         (delete-char -1)
         (insert pollen-command-char-target))
        (t (insert pollen-command-char))))


;; --- Pollen function keywords

(defconst pollen-function-names
  '("define-meta" "when/splice" "get-doc" "get-metas"
    "select" "select*" "select-from-doc" "select-from-metas"
    "cached-doc" "cached-metas" "reset-cache"
    "decode" "decode-elements" "block-txexpr?"
    "merge-newlines" "decode-linebreaks" "decode-paragraphs"
    "preproc-source?" "markup-source?" "markdown-source?"
    "null-source?" "scribble-source?" "pagetree-source?"
    "->preproc-source-path" "->markup-source-path"
    "->markdown-source-path" "->null-source-path"
    "->scribble-source-path" "get-source" "get-markup-source"
    "get-markdown-source" "get-preproc-source" "get-null-source"
    "get-scribble-source" "->output-path"
    "pagetree?" "validate-pagetree" "pagenode?" "pagenodeish?"
    "->pagenode" "current-pagetree" "parent" "children" "siblings"
    "other-siblings" "previous" "previous*" "next" "next*"
    "get-pagetree" "pagetree->list" "in-pagetree?" "path-pagenode"
    "render" "render-to-file" "render-to-file-if-needed"
    "render-batch" "render-pagenodes" "get-template-for"
    "setup:project-server-port" "default-project-server-port"
    "setup:main-export" "default-main-export"
    "setup:meta-export" "default-meta-export"
    "setup:extension-escape-char" "default-extension-escape-char"
    "setup:preproc-source-ext" "default-preproc-source-ext"
    "setup:markup-source-ext" "default-markup-source-ext"
    "setup:markdown-source-ext" "default-markdown-source-ext"
    "setup:null-source-ext" "default-null-source-ext"
    "setup:pagetree-source-ext" "default-pagetree-source-ext"
    "setup:template-source-ext" "default-template-source-ext"
    "setup:scribble-source-ext" "default-scribble-source-ext"
    "setup:main-pagetree" "default-main-pagetree"
    "setup:main-root-node" "default-main-root-node"
    "setup:block-tags" "default-block-tags"
    "setup:command-char" "default-command-char"
    "setup:template-prefix" "default-template-prefix"
    "setup:newline" "default-newline"
    "setup:linebreak-separator" "default-linebreak-separator"
    "setup:paragraph-separator" "default-paragraph-separator"
    "setup:render-cache-active" "default-render-cache-active"
    "setup:compile-cache-active" "default-compile-cache-active"
    "setup:compile-cache-max-size" "default-compile-cache-max-size"
    "setup:publish-directory" "default-publish-directory"
    "setup:unpublished-path?" "default-unpublished-path?"
    "setup:omitted-path?" "default-omitted-path?"
    "setup:extra-published-path?" "default-extra-published-path?"
    "setup:extra-path?" "default-extra-path?"
    "setup:splicing-tag" "default-splicing-tag"
    "setup:poly-source-ext" "default-poly-source-ext"
    "setup:poly-targets" "default-poly-targets"
    "setup:index-pages" "default-index-pages"
    "current-server-port" "current-project-root"
    "current-server-extras-path" "current-poly-target"
    "default-tag-function" "define-tag-function"
    "->html")
  "Pollen function names to highlight in Racket code.
Matches the keyword list from pollen.vim (PollenFunc).")

(defvar pollen-function-regexp
  (regexp-opt pollen-function-names 'symbols)
  "Regexp matching any Pollen function name.")

(defun pollen--fontify-functions (limit)
  (let (found)
    (while (and (re-search-forward pollen-function-regexp limit t)
                (not found))
      (let ((ppss (syntax-ppss)))
        (unless (or (nth 3 ppss) (nth 4 ppss)
                    (zerop (nth 1 ppss)))
          (setq found t))))
    found))

;; --- PEG-based fontification

(defun pollen--fontify-next (limit)
  (let (found)
    (while (and (not found) (< (point) limit))
      (cond
       ((looking-at "^#lang ")
        (let ((eol (line-end-position)))
          (setq found `(,(point) ,(min eol limit) font-lock-comment-face))
          (forward-line)))
       ((re-search-forward "◊\\|@" limit 'move)
        (backward-char)
        (let ((start (point)))
          (cond
           ((peg-run (peg pollen/comment)
                     #'ignore (lambda (thunk) (funcall thunk) t))
             (setq found `(,start ,(point) font-lock-comment-face)))
           ((peg-run (peg pollen/tag)
                      #'ignore (lambda (thunk) (funcall thunk) t))
              (setq found `(,start ,(point) font-lock-function-name-face)))
           ((peg-run (peg pollen/expr-block)
                      #'ignore (lambda (thunk) (funcall thunk) t))
              (setq found `(,start ,(point) font-lock-builtin-face)))
           ((peg-run (peg pollen/datum-block)
                      #'ignore (lambda (thunk) (funcall thunk) t))
              (setq found `(,start ,(point) font-lock-builtin-face)))
           ((peg-run (peg pollen/verbatim-block)
                      #'ignore (lambda (thunk) (funcall thunk) t))
              (setq found `(,start ,(point) font-lock-string-face)))
           ((peg-run (peg pollen/malformed)
                       #'ignore (lambda (thunk) (funcall thunk) t))
              (setq found `(,start ,(point) font-lock-warning-face)))
           (t
            (setq found `(,start ,(min (1+ start) limit) font-lock-builtin-face))
            (forward-char)))))))
    (when found
      (put-text-property (nth 0 found) (nth 1 found)
                         'font-lock-face (nth 2 found))
      (set-match-data (list (nth 0 found) (nth 1 found)))
      (nth 1 found))))


;; --- Key map

(defvar pollen-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd pollen-command-char-target) 'pollen-insert-target)
    (define-key map (kbd "C-c C-[") 'pollen--goto-enclosing-left-brace)
    (define-key map (kbd "C-c C-]") 'pollen--goto-enclosing-right-brace)
    map))


;; --- Major mode

;;;###autoload
(define-derived-mode pollen-mode racket-mode "Pollen"
  "Major mode for editing Pollen source files.

Derived from racket-mode.  Adds PEG-based syntax highlighting
for ◊ tags, content blocks, comments, and malformed constructs.

\\{pollen-mode-map}"
  (font-lock-add-keywords
   nil `((pollen--fontify-next)
         (pollen--fontify-functions
          . font-lock-function-name-face))
   t))


;; --- Polymode support

(with-no-warnings
  (when (require 'polymode nil t)
    (define-hostmode poly-pollen-hostmode
      :mode 'pollen-mode
      :keep-in-mode t)

    ;; Racket innermode for ◊(expr) inline expressions.
    ;; Since ◊(...) contains pure Racket, switching to racket-mode
    ;; provides correct sexp navigation and indentation within the
    ;; parentheses.  Avoids the "one giant string" problem where
    ;; racket-mode treats ◊(...) as a single string/comment span.
    (define-innermode poly-racket-pollen-innermode
      :mode 'racket-mode
      :head-matcher "◊("
      :tail-matcher ")"
      :head-mode 'host
      :tail-mode 'host)))

(provide 'pollen-mode)
;;; pollen-mode.el ends here
