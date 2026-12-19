;;; jinx.el --- Enchanted Spell Checker -*- lexical-binding: t -*-

;; Copyright (C) 2023-2026 Free Software Foundation, Inc.

;; Author: Daniel Mendler <mail@daniel-mendler.de>
;; Maintainer: Daniel Mendler <mail@daniel-mendler.de>
;; Created: 2023
;; Version: 2.11
;; Package-Requires: ((emacs "29.1") (compat "31"))
;; URL: https://github.com/minad/jinx
;; Keywords: convenience, text

;; This file is part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Jinx is a fast just-in-time spell-checker for Emacs.  Jinx highlights
;; misspelled words in the text of the visible portion of the buffer.  For
;; efficiency, Jinx highlights misspelled words lazily, recognizes window
;; boundaries and text folding, if any.  For example, when unfolding or
;; scrolling, only the newly visible part of the text is checked if it has
;; not been checked before.  Each misspelling can be corrected from a list
;; of dictionary words presented as a completion menu.

;; Installing Jinx is straight-forward and configuring should not need much
;; intervention.  Jinx can be used completely on its own, but can also
;; safely co-exist with Emacs's built-in spell-checker Ispell.

;; Jinx's high performance and low resource usage comes from directly
;; calling the API of the Enchant library, see
;; https://rrthomas.github.io/enchant/.  Jinx automatically compiles
;; jinx-mod.c and loads the dynamic module at startup.  By binding directly
;; to the native Enchant API, Jinx avoids slower inter-process
;; communication.

;; See the manual for further information.

;;; Code:

(require 'compat)
(eval-when-compile
  (require 'cl-lib)
  (require 'rx)
  (require 'subr-x))

;;;; Customization

(defgroup jinx nil
  "Enchanted Spell Checker."
  :link '(info-link :tag "Info Manual" "(jinx)")
  :link '(url-link :tag "Website" "https://github.com/minad/jinx")
  :link '(url-link :tag "Wiki" "https://github.com/minad/jinx/wiki")
  :link '(emacs-library-link :tag "Library Source" "jinx.el")
  :group 'text
  :prefix "jinx-")

(defcustom jinx-delay 0.2
  "Idle timer delay."
  :type 'float)

;; TODO Replace with a universal variable in Emacs bug#80071
(defcustom jinx-languages
  (replace-regexp-in-string
   "\\..*\\'" ""
   (or (bound-and-true-p current-locale-environment)
       (pcase (getenv "LANG")
         ((or "C" "POSIX") nil)
         (lang lang))
       "en_US"))
  "Dictionary language codes, as a string separated by whitespace."
  :type 'string)

(defcustom jinx-save-prop-line nil
  "Save file-local variables in the prop line.
By default use the \"Local Variables\" comment block."
  :type 'boolean)

(defcustom jinx-save-languages 'ask
  "Save the variable `jinx-languages' as file-local variable?"
  :type '(choice (const :tag "Never"  nil)
                 (const :tag "Always" t)
                 (const :tag "Ask"    ask)))

(defcustom jinx-include-faces
  '((prog-mode font-lock-comment-face
               font-lock-doc-face
               font-lock-string-face)
    (conf-mode font-lock-comment-face
               font-lock-string-face)
    ;; `yaml-mode' and `yaml-ts-mode' are text-modes,
    ;; while they should better be conf- or prog-modes.
    (yaml-mode . conf-mode)
    (yaml-ts-mode . conf-mode))
  "Alist of faces per mode (major or minor).
These faces mark regions which should be included in spell
checking."
  :type '(alist :key-type symbol :value-type (choice symbol (repeat face))))

(defcustom jinx-camel-modes
  '( java-mode java-ts-mode js-mode js-ts-mode ruby-mode ruby-ts-mode rust-mode
     rust-ts-mode haskell-mode kotlin-mode swift-mode csharp-mode csharp-ts-mode
     objc-mode typescript-ts-mode typescript-mode tsx-ts-mode python-mode
     python-ts-mode dart-mode go-mode go-ts-mode scala-mode groovy-mode)
  "Modes where camelCase or PascalCase words should be accepted.
Set to t to enable camelCase everywhere."
  :type '(choice (const t) (repeat symbol)))

(defcustom jinx-exclude-faces
  '((markdown-mode
     markdown-code-face markdown-html-attr-name-face
     markdown-html-attr-value-face markdown-html-tag-name-face
     markdown-inline-code-face markdown-link-face markdown-markup-face
     markdown-plain-url-face markdown-reference-face markdown-url-face)
    (org-mode
     org-block org-block-begin-line org-block-end-line org-code org-cite
     org-cite-key org-date org-document-info-keyword org-done org-drawer
     org-footnote org-formula org-latex-and-related org-link org-macro
     org-meta-line org-property-value org-special-keyword org-tag org-todo
     org-verbatim org-warning
     ;; org-modern
     org-modern-tag org-modern-date-active org-modern-date-inactive)
    (tex-mode
     tex-math font-latex-math-face font-latex-sedate-face
     font-latex-verbatim-face font-lock-function-name-face
     font-lock-keyword-face font-lock-variable-name-face)
    (texinfo-mode
     font-lock-function-name-face font-lock-keyword-face
     font-lock-variable-name-face)
    (rst-mode
     rst-literal rst-external rst-directive rst-definition rst-reference)
    (sgml-mode
     font-lock-function-name-face font-lock-variable-name-face)
    (lisp-data-mode
     font-lock-constant-face font-lock-warning-face)
    (message-mode
     message-separator message-header-cc message-header-name
     message-header-newsgroups message-header-other message-header-to
     message-header-xheader message-cited-text-1 message-cited-text-2
     message-cited-text-3 message-cited-text-4 gnus-cite-1 gnus-cite-2
     gnus-cite-3 gnus-cite-4 gnus-cite-5 gnus-cite-6 gnus-cite-7 gnus-cite-8
     gnus-cite-9 gnus-cite-10 gnus-cite-11)
    (git-commit-mode
     git-commit-keyword
     git-commit-comment-branch-local git-commit-comment-branch-remote
     git-commit-comment-button git-commit-comment-file
     git-commit-comment-action))
  "Alist of faces per mode (major or minor).
These faces mark regions which should be excluded in spell
checking."
  :type '(alist :key-type symbol :value-type (choice symbol (repeat face))))

(defcustom jinx-exclude-properties
  '((t read-only)
    (git-commit-mode invisible))
  "Alist of properties per mode (major or minor).
These properties mark regions which should be excluded in spell
checking."
  :type '(alist :key-type symbol :value-type (choice symbol (repeat symbol))))

(defcustom jinx-exclude-regexps
  '((emacs-lisp-mode "Package-Requires:.*$")
    (t "[A-Z]+\\>"         ;; Uppercase words
       "-+\\>"             ;; Hyphens used as lines or bullet points
       "\\w*?[0-9]\\w*\\>" ;; Words with numbers, hex codes
       "[a-z]+://\\S-+"    ;; URI
       "<?[-+_.~a-zA-Z][-+_.~:a-zA-Z0-9]*@[-.a-zA-Z0-9]+>?" ;; Email
       "\\(?:Local Variables\\|End\\):\\s-*$" ;; Local variable indicator
       "jinx-\\(?:languages\\|local-words\\):\\s-+.*$")) ;; Local variables
  "List of excluded regexps per mode (major or minor).
The regexp must match at the beginning of the spell-checked word.
Therefore `jinx-exclude-regexps' cannot be used to exclude larger parts
of a buffer.  Write a custom predicate instead, see `jinx--predicates'."
  :type '(alist :key-type symbol :value-type (choice symbol (repeat regexp))))

(defcustom jinx-suggestion-distance 3
  "Maximal edit distance for session words to be included in suggestions."
  :type 'natnum)

(defcustom jinx-menu-suggestions 10
  "Maximal number of suggestions shown in the context menu."
  :type 'natnum)

;; TODO Replace with a universal variable in Emacs bug#80071
(defvar-local jinx-local-words ""
  "File-local words, as a string separated by whitespace.")

;; TODO Replace with a universal variable in Emacs bug#80071
(defvar-local jinx-dir-local-words ""
  "Directory-local words, as a string separated by whitespace.")

;;;###autoload
(progn
  (put 'jinx-languages 'safe-local-variable #'stringp)
  (put 'jinx-local-words 'safe-local-variable #'stringp)
  (put 'jinx-dir-local-words 'safe-local-variable #'stringp)
  (put 'jinx-mode 'safe-local-variable #'not))

;;;; Faces

(defgroup jinx-faces nil
  "Faces used by Jinx."
  :group 'jinx
  :group 'faces)

(defface jinx-misspelled
  '((((class color) (min-colors 88) (background dark)
      (supports :underline (:style wave)))
     :underline (:style wave :color "#d2b580"))
    (((class color) (min-colors 88) (background light)
      (supports :underline (:style wave)))
     :underline (:style wave :color "#5f4400"))
    (t :underline t :inherit error))
  "Face used for misspelled words.")

(defface jinx-highlight
  '((t :inherit isearch))
  "Face used to highlight current misspelled word during correction.")

(defface jinx-save
  '((t :inherit warning))
  "Face used for the save actions during correction.")

(defface jinx-key
  '((t :inherit completions-annotations))
  "Face used for the select key during correction.")

(defface jinx-annotation
  '((t :inherit completions-annotations))
  "Face used for the annotation during correction.")

;;;; Keymaps

(defvar-keymap jinx-overlay-map
  :doc "Keymap attached to misspelled words."
  "<down-mouse-3>" `(menu-item "" (keymap) :filter ,#'jinx--correct-menu)
  "M-n" #'jinx-next
  "M-p" #'jinx-previous
  "M-$" #'jinx-correct)

(fset 'jinx-overlay-map jinx-overlay-map)

(defvar-keymap jinx-repeat-map
  :doc "Repeat keymap for navigation commands."
  :repeat (:exit (jinx-correct))
  "M-n" #'jinx-next
  "M-p" #'jinx-previous
  "n" #'jinx-next
  "p" #'jinx-previous
  "$" #'jinx-correct)

(defvar-keymap jinx-correct-map
  :doc "Keymap active in the correction minibuffer."
  "SPC" #'self-insert-command
  "M-n" #'jinx-next
  "M-p" #'jinx-previous
  "M-$" #'jinx-previous
  "0 <t>" #'jinx-correct-select)
(dotimes (i 9)
  (define-key jinx-correct-map (vector (+ ?1 i)) #'jinx-correct-select))

(defvar-keymap jinx-mode-map
  :doc "Keymap used when Jinx is active.")

(easy-menu-define jinx-mode-menu jinx-mode-map
  "Menu used when Jinx is active."
  '("Jinx"
    ["Correct nearest" jinx-correct]
    ["Correct all" jinx-correct-all
     :keys "\\[universal-argument] \\[jinx-correct]"]
    ["Correct word" jinx-correct-word
     :keys "\\[universal-argument] \\[universal-argument] \\[jinx-correct]"]
    ["Occur" jinx-occur]
    ["Change languages" jinx-languages]
    ["Remove word" jinx-remove-word]
    "----"
    ["Manual" (info "(jinx)")]
    ["Customize" (customize-group 'jinx)]
    ["Turn off" (jinx-mode -1)]))

;;;; Internal variables

(defvar jinx--compile-flags
  '("-I." "-O2" "-Wall" "-Wextra" "-fPIC" "-shared")
  "List of compile flags passed to the C compiler.")

(defvar jinx--reschedule-hooks
  '( window-selection-change-functions window-scroll-functions
     window-state-change-hook post-command-hook)
  "Hooks which reschedule the spell checking timer, see `jinx--reschedule'.")

(defvar jinx--predicates
  (list #'jinx--face-excluded-p
        #'jinx--regexp-excluded-p
        #'jinx--property-excluded-p
        #'jinx--word-valid-p
        #'jinx--affixed-valid-p)
  "Predicate functions called at point with argument START.
Predicate should return t if the word before point is valid.
Predicate may return a position to skip forward.")

(defvar jinx--timer (timer-create)
  "Global timer to check pending regions.")

(defvar jinx--syntax-table
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?' "w" st)
    (modify-syntax-entry ?’ "w" st)
    (modify-syntax-entry ?$ "_" st)
    (modify-syntax-entry ?% "_" st)
    (modify-syntax-entry '(#xe000 . #xf8ff) "_" st)    ;; Priv. use area
    (modify-syntax-entry '(#xf0000 . #xffffd) "_" st)  ;; Supp. priv. use area A
    (modify-syntax-entry '(#x100000 . #x10fffd) "_" st);; Supp. priv. use area B
    (modify-syntax-entry '(#x80 . #x9f) "_" st)        ;; Control characters
    (modify-syntax-entry '(#x2150 . #x2bff) "_" st)    ;; Number Forms - Misc. Arrows
    (modify-syntax-entry '(#xfe00 . #xfe0f) "_" st)    ;; Variation Selectors
    (modify-syntax-entry '(#x1cf00 . #x1d7ff) "_" st)  ;; Znamenny Musical - Math. Alpha.
    (modify-syntax-entry '(#x1ee00 . #x1fbff) "_" st)  ;; Arabic Math. - Legacy Computing
    st)
  "Syntax table used during checking.")

(defconst jinx--apostrophes '(?' ?’)
  "Apostrophes, which can also be single quotes around words.")

(defconst jinx--hyphens '(?- ?‐ ?‑)
  "Hyphen-minus, hyphen and non-breaking hyphen.")

(defconst jinx--inner-punctuation (cons ?. jinx--hyphens)
  "Characters which join parts of a word such as \"Ph.D.\" or \"well-known\".")

(defconst jinx--inner-punctuation-chars
  ;; Quote the characters to prevent the special meaning of the basic
  ;; hyphen.  Escaping other characters has no effect.
  (mapconcat (lambda (c) (string ?\\ c)) jinx--inner-punctuation "")
  "`jinx--inner-punctuation' as a set for `skip-chars-forward'.")

(defconst jinx--outer-punctuation
  (append jinx--apostrophes jinx--inner-punctuation)
  "Punctuation marks to strip from the beginning and end of words.")

(defconst jinx--word-regexp
  (rx-to-string `(seq bow (+ word) (* (any ,@jinx--inner-punctuation) (+ word))) t)
  "Regexp matching words, which may contain inner punctuation.")

(defconst jinx--camel-regexp
  (rx-let ((apostrophe (regexp (rx-to-string `(any ,@jinx--apostrophes) t)))
           (suffix (* apostrophe (+ lower))))
    (rx (or
         ;; Acronyms like ID, HTML's or HTML in HTMLParser
         (seq (group-n 1 (>= 2 upper)) suffix)
         ;; Capitalized words like Word's or Case in camelCase
         (seq upper (* lower) suffix)
         ;; camel in camelCase, also words of scripts without letter case
         (+ (not upper)))))
  "Regexp matching the next part of a camelCase word.
If the first group matches, it captures an acronym in a CamelCase word
including the first letter of the next part.")

(defvar jinx--select-keys
  "123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
  "Quick select keys used by `jinx-correct'.")

(defvar jinx--save-keys
  `((?@ . ,#'jinx--save-personal)
    (?* . ,#'jinx--save-file)
    (?/ . ,#'jinx--save-dir)
    (?+ . ,#'jinx--save-session))
  "Keys for save actions used by `jinx-correct'.")

(defvar-local jinx--exclude-faces nil
  "List of excluded faces.")

(defvar-local jinx--exclude-properties nil
  "List of excluded properties.")

(defvar-local jinx--include-faces nil
  "List of included faces.")

(defvar-local jinx--exclude-regexp nil
  "Ignore regexp.")

(defvar-local jinx--camel nil
  "Accept camel case.")

(defvar-local jinx--dicts nil
  "List of dictionaries.")

(defvar jinx--dicts-hash (make-hash-table :test #'equal :weakness 'value)
  "Weak hash table of all loaded dictionaries.")

(defvar-local jinx--session-words nil
  "List of words accepted in this session.")

;;;; Declarations for the bytecode compiler

(defvar repeat-mode)
(defvar jinx-mode)
(declare-function jinx--mod-check "ext:jinx-mod.c")
(declare-function jinx--mod-add "ext:jinx-mod.c")
(declare-function jinx--mod-remove "ext:jinx-mod.c")
(declare-function jinx--mod-has "ext:jinx-mod.c")
(declare-function jinx--mod-suggest "ext:jinx-mod.c")
(declare-function jinx--mod-dict "ext:jinx-mod.c")
(declare-function jinx--mod-describe "ext:jinx-mod.c")
(declare-function jinx--mod-langs "ext:jinx-mod.c")

;;;; Overlay properties

(put 'jinx-overlay 'evaporate             t)
(put 'jinx-overlay 'face                  'jinx-misspelled)
(put 'jinx-overlay 'mouse-face            '(jinx-misspelled jinx-highlight))
(put 'jinx-overlay 'modification-hooks    (list #'jinx--overlay-modified))
(put 'jinx-overlay 'insert-in-front-hooks (list #'jinx--overlay-modified))
(put 'jinx-overlay 'insert-behind-hooks   (list #'jinx--overlay-modified))
(put 'jinx-overlay 'keymap                'jinx-overlay-map)
(put 'jinx-overlay 'help-echo             "Jinx: \\`mouse-3' menu, \\[jinx-correct] correct, \\`M-p' previous, \\`M-n' next")

;;;; Predicates

(defun jinx--regexp-excluded-p (pos)
  "Return non-nil if word at POS matches a regexp from `jinx-exclude-regexps'."
  (save-excursion
    (goto-char pos)
    (when (and jinx--exclude-regexp (looking-at-p jinx--exclude-regexp))
      (save-match-data
        (looking-at jinx--exclude-regexp)
        (match-end 0)))))

(defun jinx--face-excluded-p (start)
  "Return non-nil if the word at START is excluded via `jinx-exclude-faces'.
Check the first and last character, since the a word with multiple parts
can have faces on only some of its parts and then we would not want to
exclude it."
  (cl-loop
   for pos in (list start (1- (point)))
   for face = (get-text-property pos 'face)
   always
   (or
    (and jinx--include-faces
         (if (listp face)
             (cl-loop for f in face never (memq f jinx--include-faces))
           (not (memq face jinx--include-faces))))
    (and jinx--exclude-faces
         (if (listp face)
             (cl-loop for f in face thereis (memq f jinx--exclude-faces))
           (memq face jinx--exclude-faces))))))

(defun jinx--property-excluded-p (start)
  "Return non-nil if the word at START is excluded via `jinx-exclude-properties'.
Check the first and last character, since the a word with multiple parts
can have faces on only some of its parts and then we would not want to
exclude it."
  (cl-loop for prop in jinx--exclude-properties
           thereis (and (get-char-property start prop)
                        (get-char-property (1- (point)) prop))))

(defun jinx--read-only-p (pos)
  "Return non-nil if POS is read-only."
  (get-text-property pos 'read-only))

(defun jinx--word-valid-p (word)
  "Return non-nil if WORD is valid.
WORD can also be a position."
  (unless (stringp word)
    (setq word (buffer-substring-no-properties word (point))))
  (or (member word jinx--session-words)
      ;; Allow capitalized words
      (let (case-fold-search)
        (and (string-match-p "\\`[[:upper:]][[:lower:]]+\\'" word)
             (cl-loop for w in jinx--session-words
                      ;; Return a true boolean, since predicates
                      ;; return integers as skip positions
                      thereis (and (string-match-p "\\`[[:lower:]]+\\'" w)
                                   (string-equal-ignore-case word w)))))
      (cl-loop for dict in jinx--dicts
               thereis (jinx--mod-check dict word))))

(defun jinx--affixed-valid-p (start)
  "Return non-nil if the word before point is valid with adjacent punctuation.
The word starts at START and the punctuation is a period or a hyphen.
Dictionaries contain abbreviations like \"etc.\" and parts of elided
compound words like the German \"Übungs-\" in \"Übungs- und
Prüfungsaufgaben\"."
  (let ((word (buffer-substring-no-properties start (point)))
        (after (char-after)))
    (or (and (eq after ?.) (jinx--word-valid-p (concat word ".")))
        ;; Runs of hyphens are dashes
        (and (memq after jinx--hyphens)
             (not (memq (char-after (1+ (point))) jinx--hyphens))
             (jinx--word-valid-p (concat word "-")))
        (and (memq (char-before start) jinx--hyphens)
             (not (memq (char-before (1- start)) jinx--hyphens))
             (jinx--word-valid-p (concat "-" word))))))

;;;; Internal functions

(defun jinx--in-base-buffer (&rest app)
  "Apply APP in `buffer-base-buffer', as required by `jit-lock' functions."
  (with-current-buffer (or (buffer-base-buffer) (current-buffer))
    (apply app)))

(defun jinx--overlay-modified (overlay &rest _)
  "Delete modified OVERLAY.
This function is a modification hook for the overlay."
  (delete-overlay overlay))

(defun jinx--find-visible (start end visible)
  "Find (in)visible region between START and END.
VISIBLE must be nil or t."
  (while (and (< start end) (eq (not visible) (not (invisible-p start))))
    (setq start (next-single-char-property-change start 'invisible nil end)))
  start)

(defun jinx--check-pending (start end)
  "Check pending visible region between START and END."
  ;; START and END can be outside the accessible portion of the buffer, if the
  ;; buffer has changed or has been narrowed since the last redisplay.  See
  ;; gh:minad/jinx#156.
  (let ((start (max start (point-min)))
        (end (min end (point-max)))
        (retry (and (eq (window-buffer) (current-buffer))
                    (symbolp real-last-command)
                    (string-match-p "self-insert-command\\'"
                                    (symbol-name real-last-command))
                    (window-point))))
    (while (< start end)
      (let* ((vfrom (jinx--find-visible start end t))
             (vto (jinx--find-visible vfrom end nil)))
        (while (< vfrom vto)
          (let* ((pfrom (or (text-property-any vfrom vto 'jinx--pending t) vto))
                 (pto (or (text-property-not-all pfrom vto 'jinx--pending t) vto)))
            (when (< pfrom pto)
              (jinx--check-region pfrom pto retry))
            (setq vfrom pto)))
        (setq start vto)))))

(defun jinx--skip-word-chars (dir)
  "Skip word constituents and inner punctuation in direction DIR (1 or -1)."
  (if (> dir 0)
      (while (or (> (skip-syntax-forward "w") 0)
                 (> (skip-chars-forward jinx--inner-punctuation-chars) 0)))
    (while (or (< (skip-syntax-backward "w") 0)
               (< (skip-chars-backward jinx--inner-punctuation-chars) 0)))))

(defun jinx--trim-region (start end)
  "Trim punctuation marks from the ends of the region from START to END.
Return the trimmed region bounds or nil if the trimmed region is empty."
  (while (and (< start end) (memq (char-after start) jinx--outer-punctuation))
    (incf start))
  (while (and (< start end) (memq (char-before end) jinx--outer-punctuation))
    (decf end))
  (when (< start end)
    (cons start end)))

(defun jinx--next-word (limit)
  "Search forward for the next word before LIMIT and return its bounds."
  (let (word)
    ;; Search for the next word (that is not just punctuation)
    (while (and (not word) (re-search-forward jinx--word-regexp limit t))
      (when-let* ((bounds (jinx--trim-region (match-beginning 0) (match-end 0))))
        ;; Heuristically, if the word contains a period, a following
        ;; period is most likely part of the word, for example in
        ;; "i.e." and "Ph.D."
        (when (and (eq (char-after (cdr bounds)) ?.)
                   (string-search "." (buffer-substring-no-properties
                                       (car bounds) (cdr bounds))))
          (incf (cdr bounds)))
        (setq word bounds)))
    word))

(defun jinx--valid-p (start end limit)
  "Return non-nil if the word between START and END is valid.
Call `jinx--predicates' with point at END.  Return the position where
checking should continue, at least END and at most LIMIT."
  (goto-char end)
  (when-let* ((res (run-hook-wrapped
                    'jinx--predicates
                    (lambda (pred)
                      (let ((res (funcall pred start)))
                        ;; If the predicate skips only a prefix of the
                        ;; word, skip the predicate instead, because
                        ;; word parts are handled outside of this
                        ;; function
                        (and (not (and (integerp res) (< res end)))
                             res))))))
    (if (integerp res) (max end (min limit res)) end)))

(defun jinx--word-parts (start end)
  "Return bounds of the parts of the word between START and END.
Split the word at inner punctuation and, if enabled, at camelCase."
  (let (parts)
    (goto-char start)
    (while (re-search-forward "\\w+" end t)
      (when-let* ((part (jinx--trim-region (match-beginning 0) (point))))
        (if jinx--camel
            ;; Add each camel-cased word as a separate part
            (save-excursion
              (pcase-let ((`(,part-start . ,part-end) part))
                (goto-char part-start)
                (while (re-search-forward jinx--camel-regexp part-end t)
                  ;; If the first case matched and a lower case letter
                  ;; follows, release the first letter of the next
                  ;; word, but keep "HTML" whole
                  (when (and (match-beginning 1)
                             (looking-at-p "[[:lower:]]"))
                    (backward-char))
                  (push (cons (match-beginning 0) (point)) parts))))
          (push part parts))))
    (nreverse parts)))

(defun jinx--misspelled-parts (start end limit)
  "Return bounds of the misspelled parts of the word between START and END.
A word is valid if it is valid as a whole, e.g., \"Ph.D.\", or if all
its parts are valid, e.g., \"os.path\" or \"camelCase\".  A misspelled
word with inner punctuation is returned as a whole.  Otherwise return
its misspelled parts separately, e.g., for camel-case words.  Move point
to the position where checking should continue, at most LIMIT."
  (let* ((parts (jinx--word-parts start end))
         ;; Check the word as a whole if it has multiple parts to
         ;; accept compound words like "well-known"
         (whole-pos (and (length> parts 1)
                         (or (jinx--valid-p start end limit)
                             ;; The final period may end the sentence
                             ;; instead, see `jinx--next-word'
                             (and (eq (char-before end) ?.)
                                  (jinx--valid-p start (1- end) limit)))))
         (pos (or whole-pos end))
         misspelled)
    (unless whole-pos
      ;; Check each part separately
      (pcase-dolist (`(,part-start . ,part-end) parts)
        (if-let* ((part-pos (jinx--valid-p part-start part-end limit)))
            (setq pos (max pos part-pos))
          (push (cons part-start part-end) misspelled)))
      ;; If a part of a word with inner punctuation is misspelled,
      ;; mark the whole word as misspelled, for example "wel-known"
      (when (and misspelled
                 (cl-loop for i from start below end
                          thereis (memq (char-after i) jinx--inner-punctuation)))
        (setq misspelled (list (cons start end)))))
    (goto-char pos)
    (nreverse misspelled)))

(defun jinx--check-region (start end &optional retry)
  "Check region between START and END.
Optionally, mark word at position RETRY to be re-checked later.  Return
updated END position."
  (let (parse-sexp-lookup-properties case-fold-search retry-start retry-end)
    (with-silent-modifications
      (save-excursion
        (save-match-data
          (with-syntax-table jinx--syntax-table
            ;; Ensure that region starts and ends at word boundaries
            (goto-char start)
            (jinx--skip-word-chars -1)
            (setq start (point))
            (goto-char end)
            (jinx--skip-word-chars 1)
            (setq end (point))
            (remove-overlays start end 'category 'jinx-overlay)
            (goto-char start)
            (while-let ((word (jinx--next-word end)))
              (pcase-dolist (`(,word-start . ,word-end)
                             (jinx--misspelled-parts (car word) (cdr word) end))
                (if (and retry (<= word-start retry word-end))
                    (setq retry-start word-start retry-end word-end retry nil)
                  (overlay-put (make-overlay word-start word-end) 'category 'jinx-overlay))))
            (remove-list-of-text-properties start end '(jinx--pending))
            (when retry-start
              (put-text-property retry-start retry-end 'jinx--pending t))))))))

(defun jinx--get-overlays (start end &optional visible)
  "Return misspelled word overlays between START and END.
If VISIBLE is non-nil, only include visible overlays."
  (let ((pt (point)) before overlays)
    (dolist (ov (overlays-in start end))
      (when (and (eq (overlay-get ov 'category) 'jinx-overlay)
                 (not (and visible (invisible-p (overlay-start ov)))))
        (push ov overlays)))
    (setq overlays
          (sort overlays
                (lambda (a b) (< (overlay-start a) (overlay-start b)))))
    (while (and (cdr overlays) (<= (overlay-start (cadr overlays)) pt))
      (push (pop overlays) before))
    (nconc overlays (nreverse before))))

(defun jinx--force-overlays (start end &optional visible)
  "Return misspelled word overlays between START and END, enforce checking.
If VISIBLE is non-nil, only include visible overlays."
  (with-delayed-message (1 "Fontifying...")
    (jinx--in-base-buffer #'jit-lock-fontify-now start end))
  (with-delayed-message (1 "Checking...")
    (jinx--check-region start end))
  (or (jinx--get-overlays start end visible)
      (user-error "No misspelled word in %s"
                  (if visible "visible text"
                    (format "buffer `%s'" (buffer-name))))))

(defun jinx--cleanup ()
  "Cleanup all overlays and trigger fontification."
  (with-silent-modifications
    (without-restriction
      (remove-overlays nil nil 'category 'jinx-overlay)
      (remove-list-of-text-properties (point-min) (point-max) '(jinx--pending))
      (jinx--in-base-buffer #'jit-lock-refontify))))

(defun jinx--mark-pending (start end)
  "Mark region between START and END as pending."
  (put-text-property start end 'jinx--pending t)
  (unless inhibit-quit ;; non-nil for stealth locking
    (jinx--schedule))
  nil)

(defun jinx--mode-list (list)
  "Lookup by mode (major or minor) in LIST."
  (cl-loop for (mode . vals) in list
           if (or (and (boundp mode) (symbol-value mode)) (derived-mode-p mode))
           append (if (symbolp vals) (alist-get vals list) vals)))

(defun jinx--get-org-language ()
  "Get language from Org #+language keyword."
  (when (and (not (local-variable-p 'jinx-languages))
             (derived-mode-p 'org-mode))
    (save-excursion
      (save-match-data
        (goto-char (point-min))
        (when (re-search-forward "^ *#\\+language: +\\([a-z_]+\\) *$" nil t)
          (setq-local jinx-languages (match-string-no-properties 1)))))))

(defun jinx--timer-handler ()
  "Global timer handler, checking the pending regions in all windows."
  (timer-set-function jinx--timer nil)
  (dolist (frame (frame-list))
    (dolist (win (window-list frame 'no-miniwindow))
      (when-let* ((buffer (window-buffer win))
                  ((buffer-local-value 'jinx-mode buffer)))
        (with-current-buffer buffer
          (jinx--check-pending (window-start win) (window-end win)))))))

(defun jinx--reschedule (&rest _)
  "Restart the global idle timer."
  (when (timer--function jinx--timer)
    (cancel-timer jinx--timer)
    (timer-set-function jinx--timer nil))
  (jinx--schedule))

(defun jinx--schedule ()
  "Start the global idle timer."
  (when (and (not (timer--function jinx--timer))
             (not completion-in-region-mode) ;; Corfu completion
             (get-buffer-window)) ;; Buffer visible
    (timer-set-function jinx--timer #'jinx--timer-handler)
    (timer-set-idle-time jinx--timer jinx-delay)
    (timer-activate-when-idle jinx--timer t)))

(defun jinx--load-module ()
  "Compile and load dynamic module."
  (unless (fboundp #'jinx--mod-dict)
    (unless module-file-suffix
      (error "Jinx: Dynamic modules are not supported"))
    (let* ((mod-name (file-name-with-extension "jinx-mod" module-file-suffix))
           (mod-file (locate-library mod-name t)))
      (unless mod-file
        (let* ((cc (or (getenv "CC")
                       (seq-find #'executable-find '("gcc" "clang" "cc"))
                       (error "Jinx: No C compiler found")))
               (c-name (file-name-with-extension mod-name ".c"))
               (default-directory (file-name-directory
                                   (or (locate-library c-name t)
                                       (error "Jinx: %s not found" c-name))))
               (command nil)
               (inhibit-read-only t))
          (with-current-buffer (get-buffer-create "*jinx module compilation*")
            (erase-buffer)
            (compilation-mode)
            (insert (format "Jinx: Compiling %s\n" mod-name))
            (setq command
                  `(,cc ,@jinx--compile-flags "-o" ,mod-name ,c-name
                        ,@(split-string-and-unquote
                           (condition-case nil
                               (car (process-lines "pkg-config" "--cflags" "--libs" "enchant-2"))
                             (error
                              (insert "Jinx: pkgconf or pkg-config not found\n")
                              "-I/usr/include/enchant-2 -I/usr/local/include/enchant-2 -L/usr/local/lib -lenchant-2")))))
            (insert (string-join command " ") "\n")
            (if (equal 0 (apply #'call-process (car command) nil (current-buffer) t (cdr command)))
                (insert (message "Jinx: %s compiled successfully" mod-name))
              (let ((msg (format "Jinx: Compilation of %s failed" mod-name)))
                (insert msg)
                (pop-to-buffer (current-buffer))
                (error msg))))
          (setq mod-file (expand-file-name mod-name))))
      ;; Initialize Mac spell checker to avoid dead lock (gh:minad/jinx#91).
      (when (and (eq window-system 'mac) (fboundp 'mac-do-applescript))
        (mac-do-applescript
         "use framework \"AppKit\"
          set spellChecker to current application's NSSpellChecker's sharedSpellChecker()"))
      (module-load mod-file))))

(defmacro jinx--correct-guard (&rest body)
  "Guard BODY during correction loop."
  `(cl-letf (((symbol-function #'jinx--timer-handler) #'ignore) ;; Inhibit
             (repeat-mode nil)) ;; No repeating of jinx-next and jinx-previous
     (unless jinx-mode (jinx-mode))
     ,@body))

(defun jinx--invisible-open-temporarily ()
  "Temporarily open overlays which hide the current line.
See `isearch-open-necessary-overlays' and `isearch-open-overlay-temporary'."
  (let (restore)
    (dolist (ov (overlays-in (pos-bol) (pos-eol)) restore)
      (let ((inv (overlay-get ov 'invisible)))
        (when (and (invisible-p inv) (overlay-get ov 'isearch-open-invisible))
          (push (if-let* ((fun (overlay-get ov 'isearch-open-invisible-temporary)))
                    (progn
                      (funcall fun ov nil)
                      (lambda () (funcall fun ov t)))
                  (overlay-put ov 'invisible nil)
                  (lambda () (overlay-put ov 'invisible inv)))
                restore))))))

(defun jinx--invisible-open-permanently ()
  "Open overlays which hide the current line.
See `isearch-open-necessary-overlays' and `isearch-open-overlay-temporary'."
  (dolist (ov (overlays-in (pos-bol) (pos-eol)))
    (when-let* ((fun (overlay-get ov 'isearch-open-invisible))
                ((invisible-p (overlay-get ov 'invisible))))
      (funcall fun ov))))

(defun jinx--correct-highlight (overlay fun)
  "Highlight and show OVERLAY during FUN."
  (declare (indent 1))
  (let (restore)
    (goto-char (overlay-end overlay))
    (unwind-protect
        (let ((hl (make-overlay (overlay-start overlay) (overlay-end overlay))))
          (overlay-put hl 'face 'jinx-highlight)
          (overlay-put hl 'window (selected-window))
          (setq restore (cons (lambda () (delete-overlay hl))
                              (jinx--invisible-open-temporarily)))
          (funcall fun))
      (mapc #'funcall restore))))

(defun jinx--recheck-overlays ()
  "Recheck all overlays in buffer after a dictionary update."
  (let (parse-sexp-lookup-properties case-fold-search)
    (save-excursion
      (save-match-data
        (without-restriction
          (with-syntax-table jinx--syntax-table
            (dolist (ov (overlays-in (point-min) (point-max)))
              (when (eq (overlay-get ov 'category) 'jinx-overlay)
                (let ((bounds (cons (overlay-start ov) (overlay-end ov))))
                  ;; Recheck the whole surrounding word, since the
                  ;; validity and the bounds of a part can depend on it
                  (goto-char (car bounds))
                  (pcase-let ((`(,start . ,end) (jinx--bounds-of-word)))
                    (unless (member bounds (jinx--misspelled-parts start end end))
                      (delete-overlay ov))))))))))))

(defun jinx--correct-setup ()
  "Setup minibuffer for correction."
  (use-local-map
   (make-composed-keymap (list jinx-correct-map) (current-local-map))))

(defun jinx--add-suggestion (list ht word group &optional suffix)
  "Add suggestion WORD to LIST and HT.
The suggestion will get a prefix key.  A GROUP and a SUFFIX property are
optionally added."
  (unless (gethash word ht)
    (add-text-properties
     0 (length word)
     `( jinx--group ,group
        jinx--prefix ,(let ((idx (1+ (hash-table-count ht))))
                        (cond
                         ((< idx 10)
                          (format #("%d " 0 3 (face jinx-key))
                                  idx))
                         ((< (- idx 10) (length jinx--select-keys))
                          (format #("0%c " 0 4 (face jinx-key))
                                  (aref jinx--select-keys (- idx 10))))))
        jinx--suffix ,suffix)
     word)
    (push word (car list))
    (puthash word t ht)))

(defun jinx--session-suggestions (word)
  "Retrieve suggestions for WORD from session."
  (mapcar #'cdr
          (sort (cl-loop for w in jinx--session-words
                         for d = (string-distance word w)
                         if (<= d jinx-suggestion-distance)
                         collect (cons d w))
                #'car-less-than-car)))

(defun jinx--correct-suggestions (word)
  "Retrieve suggestions for WORD from all dictionaries."
  (let ((ht (make-hash-table :test #'equal))
        (list (cons nil nil)))
    (dolist (dict jinx--dicts)
      (let* ((desc (jinx--mod-describe dict))
             (group (format "Suggestions from dictionary ‘%s’ - %s"
                            (car desc) (cdr desc))))
        (dolist (w (jinx--mod-suggest dict word))
          (jinx--add-suggestion list ht w group))))
    (dolist (w (jinx--session-suggestions word))
      (jinx--add-suggestion list ht w "Suggestions from session"))
    (cl-loop
     for (key . fun) in jinx--save-keys do
     (cl-loop
      for (k w a) in (funcall fun 'format key word)
      for k2 = (propertize k 'face 'jinx-save 'rear-nonsticky t)
      for a2 = (format #(" [%s]" 0 5 (face jinx-annotation)) a)
      do (cl-loop
          for w2 in (list w (downcase w)) do
          (jinx--add-suggestion list ht (concat k2 w2) "Accept and save" a2))))
    (nreverse (car list))))

(defun jinx--correct-affixation (cands)
  "Affixate CANDS during completion."
  (cl-loop for cand in cands collect
           (list cand
                 (or (get-text-property 0 'jinx--prefix cand) "")
                 (or (get-text-property 0 'jinx--suffix cand) ""))))

(defun jinx--group (word transform)
  "Group WORD during completion, TRANSFORM candidate if non-nil."
  (if transform
      word
    (get-text-property 0 'jinx--group word)))

(cl-defun jinx--correct-overlay (overlay &key info initial)
  "Correct word at OVERLAY.
Optionally show prompt INFO and insert INITIAL input."
  (catch 'jinx--goto
    (let* ((word (buffer-substring-no-properties
                  (overlay-start overlay) (overlay-end overlay)))
           (choice
            (jinx--correct-highlight overlay
              (lambda ()
                (when (or (< (point) (window-start)) (> (point) (window-end nil t)))
                  (recenter))
                (minibuffer-with-setup-hook
                    #'jinx--correct-setup
                  (or (completing-read
                       (format "Correct ‘%s’%s: " word (or info ""))
                       (completion-table-with-metadata
                        (jinx--correct-suggestions word)
                        `((category . jinx)
                          (eager-display . t)
                          (display-sort-function . ,#'identity)
                          (cycle-sort-function . ,#'identity)
                          (group-function . ,#'jinx--group)
                          (affixation-function . ,#'jinx--correct-affixation)))
                       nil nil initial t word)
                      word)))))
           (len (length choice)))
      (pcase (and (> len 0) (assq (aref choice 0) jinx--save-keys))
        (`(,key . ,fun)
         (funcall fun 'add key
                  ;; Save words like "os.pth." without the final period,
                  ;; which may end the sentence, see `jinx--next-word'
                  (string-remove-suffix
                   "." (if (> len 1) (substring-no-properties choice 1) word)))
         (jinx--recheck-overlays))
        ((guard (not (equal choice word)))
         (jinx--correct-replace overlay choice)))
      nil)))

(defun jinx--correct-replace (overlay word)
  "Replace OVERLAY with WORD."
  (when-let* ((start (overlay-start overlay))
              (end (overlay-end overlay)))
    ;; Heuristically, if we marked a final period as part of an
    ;; incorrect word but the correction does not contain a period,
    ;; the period was actually the end of a sentence, for example in a
    ;; sentence that ends in a misspelled name of a module such as
    ;; "os.pth".  Therefore, keep the period in that case.
    (when (and (eq (char-before end) ?.) (not (string-suffix-p "." word)))
      (decf end))
    (undo-boundary)
    (delete-overlay overlay)
    (goto-char end)
    (insert-before-markers word)
    (delete-region start end)))

(defun jinx--correct-menu (&rest _)
  "Return popup mouse menu to correct misspelling."
  (when-let* ((posn (event-start last-input-event))
              (pt (posn-point posn))
              (ov (car (jinx--get-overlays pt pt t))))
    (let ((menu nil)
          (word (buffer-substring-no-properties
                 (overlay-start ov) (overlay-end ov))))
      (dolist (dict jinx--dicts)
        (when-let* ((desc (jinx--mod-describe dict))
                    (suggestions (jinx--mod-suggest dict word)))
          (push `[,(concat "── " (car desc) " ─ " (cdr desc) " ──") :active nil] menu)
          (cl-loop for w in suggestions repeat jinx-menu-suggestions do
                   (push `[,w (jinx--correct-replace ,ov ,w)] menu))))
      (when-let* ((suggestions (jinx--session-suggestions word)))
        (push ["── Session ──" :active nil] menu)
        (cl-loop for w in suggestions repeat jinx-menu-suggestions do
                 (push `[,w (jinx--correct-replace ,ov ,w)] menu)))
      (let ((submenu (list "Accept and save")))
        (cl-loop for (key . fun) in jinx--save-keys do
                 (cl-loop for (k w a) in (funcall fun 'format key word) do
                          (push `[,a (jinx-correct-word
                                      ,(overlay-start ov) ,(overlay-end ov)
                                      ,(concat k w))]
                                submenu)))
        (push (nreverse submenu) menu))
      (easy-menu-create-menu (format "Correct \"%s\"" word)
                             (delete-dups (nreverse menu))))))

(defun jinx--load-dicts ()
  "Load dictionaries and setup syntax table."
  (unless (setq jinx--dicts
                (cl-loop for lang in (split-string jinx-languages)
                         ;; Keep a weak reference to loaded dictionaries.
                         ;; See <gh:rrthomas/enchant#402>.
                         for dict = (with-memoization (gethash lang jinx--dicts-hash)
                                      (jinx--mod-dict lang))
                         if dict collect dict))
    (message "Jinx: No dictionaries available for %S" jinx-languages)))

(defun jinx--bounds-of-word ()
  "Return bounds of the word at point.
If point is not at a word, return the previous or else the next word."
  (let (parse-sexp-lookup-properties case-fold-search)
    (save-excursion
      (save-match-data
        (with-syntax-table jinx--syntax-table
          (unless (looking-at-p "\\<")
            (re-search-backward "\\<" nil t))
          (let ((pt (point)))
            ;; Find the start of a run of word characters or inner
            ;; punctuation
            (jinx--skip-word-chars -1)
            ;; Find the word that contains point, because multiple
            ;; words might be joined by dashes "---" or ellipses "..."
            ;; that contain inner punctuation characters but do not
            ;; join words
            (cl-loop for word = (jinx--next-word nil)
                     while word
                     if (<= pt (cdr word)) return word)))))))

(defun jinx--read-languages ()
  "Read languages via `completing-read-multiple'."
  (jinx--load-module)
  (let ((langs (delete-dups
                (cl-loop for (l . p) in (jinx--mod-langs) collect
                         (propertize l 'jinx--group (format "Provider %s" p))))))
    (string-join
     (or (completing-read-multiple
          (format "Change languages (%s): "
                  (string-join (split-string jinx-languages) ", "))
          (completion-table-with-metadata
           langs `((group-function . ,#'jinx--group)))
          nil t)
         (user-error "No languages selected"))
     " ")))

(defun jinx--save-local-word (action var word)
  "Add/remove WORD to/from local word list VAR.
ACTION can be add or remove."
  (let ((list (split-string (symbol-value var))))
    (pcase-exhaustive action
      ('add
       (push word list)
       (add-to-list 'jinx--session-words word))
      ('remove
       (cl-callf2 remove word list)
       (cl-callf2 remove word jinx--session-words)))
    (set var (string-join (sort (delete-dups list) #'string<) " "))))

(defun jinx--add-file-local (var &optional delete)
  "Add file-local variable VAR, optionally DELETE."
  (apply (intern (concat (if delete "delete-" "add-")
                         "file-local-variable"
                         (and jinx-save-prop-line "-prop-line")))
         var (and (not delete) (list (symbol-value var)))))

;;;; Save functions

(defun jinx--save-personal (action key word)
  "Add or remove WORD from personal dictionary, or format word with KEY.
ACTION can be add, remove, has, format."
  (let* ((idx (seq-position word key (lambda (x y) (not (equal x y)))))
         (dict (or (nth idx jinx--dicts) (user-error "Invalid dictionary")))
         (word (substring word idx)))
    (pcase-exhaustive action
      ('add (jinx--mod-add dict word))
      ('remove (jinx--mod-remove dict word))
      ('has (jinx--mod-has dict word))
      ('format
       (cl-loop
        for dict in jinx--dicts for idx from 1 collect
        (list (make-string idx key) word
              (format "Personal:%s" (car (jinx--mod-describe dict)))))))))

(defun jinx--save-file (action key word)
  "Add or remove WORD from file-local variable, or format word with KEY.
ACTION can be add, remove, has, format."
  (pcase-exhaustive action
    ((or 'add 'remove)
     (jinx--save-local-word action 'jinx-local-words word)
     (jinx--add-file-local 'jinx-local-words (equal jinx-local-words "")))
    ('has (member word (split-string jinx-local-words)))
    ('format `((,(char-to-string key) ,word "File")))))

(defun jinx--save-dir (action key word)
  "Add or remove WORD from directory-local variable, or format word with KEY.
Uses a .dir-locals.el file in the current directory or any parent
directory.  If no .dir-locals.el file is found, it is created in the
project root.  If no project root is found, it is created in the current
directory.  ACTION can be add, remove, has, format."
  (pcase-exhaustive action
    ((or 'add 'remove)
     (jinx--save-local-word action 'jinx-dir-local-words word)
     (let ((default-directory
            (or (locate-dominating-file default-directory ".dir-locals.el")
                (when-let* ((proj (project-current)))
                  (declare-function project-root "project")
                  (project-root proj))
                default-directory)))
       (save-window-excursion
         (if (equal jinx-dir-local-words "")
             (delete-dir-local-variable nil 'jinx-dir-local-words)
           (add-dir-local-variable nil 'jinx-dir-local-words jinx-dir-local-words)))))
    ('has (member word (split-string jinx-dir-local-words)))
    ('format `((,(char-to-string key) ,word "Directory")))))

(defun jinx--save-session (action key word)
  "Add or remove WORD from current session, or format word with KEY.
ACTION can be add, remove, has, format."
  (pcase-exhaustive action
    ('add (add-to-list 'jinx--session-words word))
    ('remove (cl-callf2 remove word jinx--session-words))
    ('has (member word jinx--session-words))
    ('format `((,(char-to-string key) ,word "Session")))))

;;;; Public commands

;;;###autoload
(defun jinx-languages (langs &optional global)
  "Set languages locally or globally to LANGS.
LANGS should be one or more language codes as a string, separated
by whitespace.  When called interactively, the language codes are
read via `completing-read-multiple'.  If the prefix argument
GLOBAL is non-nil, the languages are changed globally for all
buffers.  See also the variable `jinx-languages'."
  (interactive (list (jinx--read-languages) current-prefix-arg))
  (unless jinx-mode (jinx-mode))
  (cond
   (global
    (kill-local-variable 'jinx-languages)
    (setq-default jinx-languages langs))
   (t
    (setq-local jinx-languages langs)
    (when (or (assq 'jinx-languages file-local-variables-alist)
              (if (eq jinx-save-languages 'ask)
                  (and buffer-file-name
                       (y-or-n-p "Save `jinx-languages' as file-local variable? "))
                jinx-save-languages))
      (jinx--add-file-local 'jinx-languages)
      (setf (alist-get 'jinx-languages file-local-variables-alist) jinx-languages))))
  (jinx--load-dicts)
  (jinx--cleanup))

;;;###autoload
(defun jinx-occur ()
  "Display all lines containing misspelled words in a separate `occur-mode' buffer."
  (interactive)
  (let ((buf (get-buffer-create "*jinx-occur*"))
        (where (buffer-name))
        overlays lines)
    (save-excursion
      (jinx--correct-guard
       (goto-char (point-min))
       (setq overlays (jinx--force-overlays (point-min) (point-max)))
       (dolist (ov overlays)
         (goto-char (overlay-start ov))
         (let ((bol (pos-bol))
               (line (line-number-at-pos))
               (ov (cons (copy-overlay ov) (copy-marker (overlay-start ov)))))
           (if (equal (caar lines) line)
               (push ov (nth 3 (car lines)))
             (push `( ,line ,(buffer-substring bol (pos-eol)) ,bol (,ov)) lines))))))
    (with-current-buffer buf
      (with-silent-modifications
        (erase-buffer)
        (insert (format (propertize "%d misspelled words in %d lines in %s" 'face 'underline)
                        (length overlays) (length lines) where)
                ?\n)
        (pcase-dolist (`(,line ,str ,bol ,ovs) (nreverse lines))
          (let ((start (point)))
            (insert
             (format (propertize "%7d:"
                                 'occur-prefix t
                                 'front-sticky t
                                 'rear-nonsticky t
                                 'read-only t
                                 'font-lock-face list-matching-lines-prefix-face)
                     line)
             str ?\n)
            (put-text-property start (1- (point)) 'mouse-face 'highlight)
            (add-text-properties start (point)
                                 `( follow-link t
                                    occur-target ,(cdar (last ovs))
                                    occur-match t))
            (dolist (ov ovs)
              (let ((beg (+ start 8 (- (overlay-start (car ov)) bol)))
                    (end (+ start 8 (- (overlay-end (car ov)) bol))))
                (add-text-properties beg end `(occur-match t occur-target ,(cdr ov)))
                (move-overlay (car ov) beg end buf)))))
        (goto-char (point-min))
        (occur-mode)
        (setq next-error-last-buffer buf)
        (pop-to-buffer buf)))))

;;;###autoload
(defun jinx-correct-all (&optional only-check)
  "Correct all misspelled words in the buffer.
With prefix argument ONLY-CHECK, only check the buffer and highlight all
misspelled words, but do not open the correction UI."
  (interactive "*P")
  (jinx--correct-guard
   (let* ((overlays (jinx--force-overlays (or (use-region-beginning) (point-min))
                                          (or (use-region-end) (point-max))))
          (count (length overlays))
          (idx 0))
     (if only-check
         (message "%d misspelled word%s in buffer `%s'"
                  count (if (= count 1) "" "s") (buffer-name))
       (deactivate-mark)
       (push-mark)
       (while-let ((ov (nth idx overlays)))
         (if-let* (((overlay-buffer ov))
                   (skip (jinx--correct-overlay ov :info (format " (%d of %d)" (1+ idx) count))))
             (setq idx (mod (+ idx skip) count))
           (incf idx)))))))

;;;###autoload
(defun jinx-correct-nearest ()
  "Correct nearest misspelled word."
  (interactive "*")
  (save-excursion
    (jinx--correct-guard
     (let* ((overlays (jinx--force-overlays (window-start) (window-end) t))
            (count (length overlays))
            (idx 0))
       ;; Not using `while-let' is intentional here.
       (while (when-let* ((ov (nth idx overlays)))
                (if (overlay-buffer ov)
                    (when-let* ((skip (jinx--correct-overlay ov)))
                      (setq idx (mod (+ idx skip) count)))
                  (incf idx)))))))) ;; Skip deleted overlay

;;;###autoload
(defun jinx-correct-word (&optional start end initial)
  "Correct word between START and END, by default the word before point.
Suggest corrections even if the word is not misspelled.
Optionally insert INITIAL input in the minibuffer."
  (interactive)
  (unless (and start end)
    (setf (cons start end) (or (jinx--bounds-of-word)
                               (user-error "No word at point"))))
  (save-excursion
    (jinx--correct-guard
     (while-let ((skip (let ((ov (make-overlay start end)))
                         (unwind-protect
                             (jinx--correct-overlay ov :initial initial)
                           (delete-overlay ov)))))
       ;; Move to word boundary, since words may contain inner
       ;; punctuation, which `forward-to-word' does not take into
       ;; account, because punctuation is not a word in the syntax
       ;; table.
       (goto-char (if (< skip 0) start end))
       (forward-to-word skip)
       (when-let* ((bounds (jinx--bounds-of-word)))
         (setf (cons start end) bounds
               initial nil))))))

(defun jinx-remove-word ()
  "Remove word from personal dictionary, session, etc.
The word and dictionary are read via the minibuffer.  The word defaults
to the word at point."
  (interactive nil jinx-mode)
  (let* ((word (read-string
                "Remove word: "
                (pcase (jinx--bounds-of-word)
                  (`(,start . ,end)
                   ;; Words are saved without final period
                   (string-remove-suffix
                    "." (buffer-substring-no-properties start end))))))
         (_ (when (equal word "") (user-error "No input")))
         (actions
          (cl-loop for (key . fun) in jinx--save-keys nconc
                   (cl-loop for (k w a) in (funcall fun 'format key word)
                            for kw = (concat (substring k 1) w)
                            if (funcall fun 'has key kw)
                            collect (list a fun 'remove key kw))))
         (choice
          (or (assoc
               (completing-read
                (format "Remove ‘%s’ from: " word)
                (completion-table-with-metadata
                 (or actions
                     (user-error "Word ‘%s’ is not saved anywhere" word))
                 `((eager-display . t)
                   (display-sort-function . ,#'identity)
                   (cycle-sort-function . ,#'identity)))
                nil nil nil t)
               actions)
              (user-error "No selection"))))
    (apply (cdr choice))
    (jinx--cleanup)))

;;;###autoload
(defun jinx-correct (&optional arg)
  "Correct word depending on prefix ARG.
This command dispatches to the following commands:
  - `jinx-correct-nearest': If prefix ARG is nil, correct nearest
    misspelled word.
  - `jinx-correct-all': If a region is marked, or if prefix ARG
    is 4, corresponding to \\[universal-argument] pressed once,
    correct all misspelled words.
  - `jinx-correct-word': If prefix ARG is 16, corresponding to
    \\[universal-argument] pressed twice, correct word before point."
  (interactive "*P")
  (pcase arg
    ('nil (if (use-region-p) (jinx-correct-all) (jinx-correct-nearest)))
    ('(16) (jinx-correct-word))
    (_ (jinx-correct-all))))

(defun jinx-correct-select ()
  "Quick selection key for corrections."
  (declare (completion ignore))
  (interactive)
  (let* ((keys (this-command-keys-vector))
         (word (nth (if (eq (aref keys 0) ?0)
                        (+ 9 (or (seq-position jinx--select-keys (aref keys 1)) 999))
                      (- (aref keys 0) ?1))
                    (all-completions "" minibuffer-completion-table))))
    (unless (and word (get-text-property 0 'jinx--prefix word))
      (user-error "Invalid select key `%s'" (key-description keys)))
    (delete-minibuffer-contents)
    (insert word)
    (exit-minibuffer)))

(defun jinx-next (&optional n)
  "Go to to Nth next misspelled word."
  (interactive "p" jinx-mode)
  (unless n (setq n 1))
  (unless (= n 0)
    (if (minibufferp)
        (throw 'jinx--goto n)
      (let ((ov (or (jinx--get-overlays (point-min) (point-max))
                    (jinx--force-overlays (point-min) (point-max)))))
        (unless (or (> n 0) (<= (overlay-start (car ov)) (point) (overlay-end (car ov))))
          (incf n))
        (goto-char (overlay-end (nth (mod n (length ov)) ov)))
        (jinx--invisible-open-permanently)))))

(defun jinx-previous (&optional n)
  "Go to to Nth previous misspelled word."
  (interactive "p" jinx-mode)
  (jinx-next (- (or n 1))))

;;;###autoload
(define-minor-mode jinx-mode
  "Enchanted Spell Checker."
  :lighter (" " (:eval (concat "Jinx[" jinx-languages "]")))
  :group 'jinx
  :keymap jinx-mode-map
  (cond
   ((buffer-base-buffer) ;; Do not enable in indirect buffers
    (when jinx-mode
      (jinx-mode -1)))
   (jinx-mode
    (jinx--load-module)
    (cl-letf* ((enable-local-variables :safe)
               (enable-local-eval nil)
               ;; Fix reentrancy problem (gh:minad/jinx#158)
               ((symbol-function #'jinx-mode) #'ignore))
      (hack-local-variables 'ignore-mode))
    (jinx--get-org-language)
    (setq jinx--exclude-regexp
          (when-let* ((regexps (jinx--mode-list jinx-exclude-regexps)))
            (mapconcat (lambda (r) (format "\\(?:%s\\)" r))
                       regexps "\\|"))
          jinx--include-faces (jinx--mode-list jinx-include-faces)
          jinx--exclude-faces (jinx--mode-list jinx-exclude-faces)
          jinx--exclude-properties (jinx--mode-list jinx-exclude-properties)
          jinx--camel (or (eq jinx-camel-modes t)
                          (seq-some #'derived-mode-p jinx-camel-modes))
          jinx--session-words (nconc (split-string jinx-dir-local-words)
                                     (split-string jinx-local-words)))
    (jinx--load-dicts)
    (dolist (hook jinx--reschedule-hooks)
      (add-hook hook #'jinx--reschedule nil t))
    (jit-lock-register #'jinx--mark-pending))
   (t
    (mapc #'kill-local-variable '( jinx--exclude-regexp jinx--include-faces
                                   jinx--exclude-faces jinx--camel
                                   jinx--dicts jinx--syntax-table
                                   jinx--session-words))
    (dolist (hook jinx--reschedule-hooks)
      (remove-hook hook #'jinx--reschedule t))
    (jit-lock-unregister #'jinx--mark-pending)
    (jinx--cleanup))))

;;;###autoload
(define-globalized-minor-mode global-jinx-mode
  jinx-mode jinx--on
  :group 'jinx
  :predicate '(text-mode prog-mode conf-mode))

(defun jinx--on ()
  "Turn `jinx-mode' on."
  (unless (or noninteractive
              buffer-read-only
              (buffer-base-buffer) ;; Do not enable in indirect buffers
              (eq (aref (buffer-name) 0) ?\s))
    (jinx-mode)))

(provide 'jinx)
;;; jinx.el ends here
