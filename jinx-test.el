;;; jinx-test.el --- Tests for jinx -*- lexical-binding: t -*-

;;; Commentary:

;; Tests to verify which buffer regions Jinx marks as misspelled.
;;
;; Run the tests with:
;;
;;   emacs -Q --batch -L . -l jinx-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'jinx)

(declare-function jinx--mod-check "jinx-mod")

(defun jinx-test--marked ()
  "Return the words marked as misspelled in buffer order."
  ;; `jinx--get-overlays' starts with the first overlay after point
  (goto-char (point-min))
  (mapcar (lambda (ov) (buffer-substring-no-properties
                        (overlay-start ov) (overlay-end ov)))
          (jinx--get-overlays (point-min) (point-max))))

(cl-defun jinx-test--check (text &key dict start end camel)
  "Check TEXT between START and END against the dictionary DICT.
DICT is a list of valid words.  Enable camelCase splitting if CAMEL is
non-nil.  Return the misspelled words in buffer order."
  (with-temp-buffer
    (insert text)
    (cl-letf (((symbol-function #'jinx--mod-check)
               (lambda (_dict word) (and (member word dict) t))))
      (setq-local jinx--dicts '(test)
                  jinx--session-words nil
                  jinx--camel camel
                  jinx--exclude-regexp
                  (mapconcat (lambda (r) (format "\\(?:%s\\)" r))
                             (alist-get t jinx-exclude-regexps) "\\|"))
      (jinx--check-region (or start (point-min)) (or end (point-max))))
    (jinx-test--marked)))

(cl-defmacro jinx-test--should (text &key dict misspelled start end camel)
  "Assert that checking TEXT yields exactly the MISSPELLED words.
DICT and MISSPELLED are unquoted lists of strings.  START, END and CAMEL
are passed to `jinx-test--check'."
  (declare (indent 1))
  `(should (equal (jinx-test--check ,text :dict ',dict :start ,start :end ,end
                                    :camel ,camel)
                  ',misspelled)))

(ert-deftest jinx-test-abbreviation-trailing-period ()
  (jinx-test--should "etc."
    :dict ("etc.") :misspelled ())
  (jinx-test--should "etc"
    :dict ("etc.") :misspelled ("etc"))
  ;; The period after a misspelled word is not part of the marked word
  (jinx-test--should "a tesst."
    :dict ("a") :misspelled ("tesst")))

(ert-deftest jinx-test-abbreviation-inner-period ()
  (jinx-test--should "Ph.D."
    :dict ("Ph.D.") :misspelled ())
  (jinx-test--should "'Ph.D.'"
    :dict ("Ph.D.") :misspelled ())
  ;; A sentence period before a closing quote is not part of the word
  (jinx-test--should "‘tesst.’"
    :dict () :misspelled ("tesst"))
  (jinx-test--should "Ph.D.-Programm"
    :dict ("Ph.D." "Programm") :misspelled ())
  ;; Misspelled abbreviations are marked as a whole including the
  ;; final period, such that the suggestion "Ph.D." replaces them.
  ;; "Q" is excluded by the default regexp for upper case words.
  (jinx-test--should "Ph.Q."
    :dict ("Ph.D.") :misspelled ("Ph.Q."))
  ;; The final period may end the sentence instead, such that saving
  ;; the word without it accepts both "os.pth" and "os.pth."
  (jinx-test--should "os.pth."
    :dict ("os.pth") :misspelled ())
  ;; Like separate words, an abbreviation with only valid parts is
  ;; accepted
  (jinx-test--should "Ph.Q.,"
    :dict ("Ph.D." "Ph") :misspelled ()))

(ert-deftest jinx-test-inner-punctuation-parts ()
  ;; Words with inner punctuation are valid if all parts are, e.g., in
  ;; code or for dictionaries without hyphenated entries
  (jinx-test--should "os.path"
    :dict ("os" "path") :misspelled ())
  (jinx-test--should "os.pth"
    :dict ("os" "path") :misspelled ("os.pth"))
  (jinx-test--should "test-case"
    :dict ("test" "case") :misspelled ())
  (jinx-test--should "wel-known"
    :dict ("well" "known") :misspelled ("wel-known"))
  (jinx-test--should "U.S."
    :dict () :misspelled ())
  (jinx-test--should "3.14"
    :dict () :misspelled ()))

(ert-deftest jinx-test-ellipsis ()
  (jinx-test--should "foo...bar"
    :dict ("foo" "bar") :misspelled ())
  (jinx-test--should "fooo..."
    :dict ("foo") :misspelled ("fooo")))

(ert-deftest jinx-test-hyphenated ()
  (jinx-test--should "well-known"
    :dict ("well-known") :misspelled ())
  ;; Non-ASCII hyphens work like the hyphen-minus
  (jinx-test--should "non‑breaking"      ; U+2011
    :dict ("non" "breaking") :misspelled ())
  (jinx-test--should "pre‐existing"      ; U+2010
    :dict ("pre" "existing") :misspelled ())
  ;; A regexp excluding only a prefix is ignored
  (jinx-test--should "E-Mial"
    :dict ("Mail") :misspelled ("E-Mial")))

(ert-deftest jinx-test-dashes ()
  ;; Runs of hyphens are dashes which separate words
  (jinx-test--should "tesst---case"
    :dict ("case") :misspelled ("tesst"))
  (jinx-test--should "-- a"
    :dict ("a") :misspelled ()))

(ert-deftest jinx-test-elided-compounds ()
  (jinx-test--should "Übungs- und Prüfungsaufgaben"
    :dict ("Übungs-" "und" "Prüfungsaufgaben") :misspelled ())
  (jinx-test--should "Ein- und -ausgang"
    :dict ("Ein-" "und" "-ausgang") :misspelled ())
  (jinx-test--should "Übungs-Prüfungs- und Testaufgaben"
    :dict ("Übungs-" "Prüfungs-" "und" "Testaufgaben") :misspelled ())
  (jinx-test--should "Übungs- und"
    :dict ("und") :misspelled ("Übungs")))

(ert-deftest jinx-test-camel-case ()
  ;; Without inner punctuation only the misspelled parts are marked
  (jinx-test--should "fooBaz"
    :dict ("foo" "Bar") :misspelled ("Baz")
    :camel t)
  ;; Words in the dictionary are not split
  (jinx-test--should "JavaScript"
    :dict ("JavaScript") :misspelled ()
    :camel t)
  (jinx-test--should "fooBar-baz"
    :dict ("foo" "Bar" "baz") :misspelled ()
    :camel t)
  (jinx-test--should "fooBar-baz"
    :dict ("foo" "Bar") :misspelled ("fooBar-baz")
    :camel t)
  ;; Checks each part of camel-case words separately
  (jinx-test--should "HTMLParser"
    :dict ("HTML" "Parser") :misspelled ()
    :camel t)
  ;; Apostrophes do not split words
  (jinx-test--should "Tesst's fooBar’s HTML's"
    :dict ("foo") :misspelled ("Tesst's" "Bar’s" "HTML's")
    :camel t)
  ;; Words of scripts without letter case are checked
  (jinx-test--should "日本語"
    :dict () :misspelled ("日本語")
    :camel t)
  ;; Upper case words are not split, even if not excluded by a regexp
  (let ((jinx-exclude-regexps nil))
    (jinx-test--should "HTML"
      :dict () :misspelled ("HTML")
      :camel t)))

(ert-deftest jinx-test-camel-case-acronyms ()
  "Two or more upper case letters in a camelCase word are an acronym.

If a lower case letter follows, the last upper case letter begins the
next part.  The dictionary is empty, such that all parts are marked."
  ;; Do not exclude upper case words
  (let ((jinx-exclude-regexps nil))
    (jinx-test--should "ID"
      :misspelled ("ID") :camel t)
    (jinx-test--should "getID"
      :misspelled ("get" "ID") :camel t)
    (jinx-test--should "IDNumber"
      :misspelled ("ID" "Number") :camel t)
    (jinx-test--should "HTMLParser"
      :misspelled ("HTML" "Parser") :camel t)
    ;; A single letter remains if the second one begins the next part
    (jinx-test--should "NTheorems"
      :misspelled ("N" "Theorems") :camel t)))

(ert-deftest jinx-test-capitalized-session-word ()
  (with-temp-buffer
    (insert "Then")
    (let ((jinx--dicts nil)
          (jinx--session-words '("then")))
      (jinx--check-region (point-min) (point-max))
      (should-not (jinx--get-overlays (point-min) (point-max))))))

(ert-deftest jinx-test-local-predicate ()
  ;; Buffer-local hooks contain t to run the global predicates
  (with-temp-buffer
    (insert "aa bb cc")
    (let ((jinx--dicts nil)
          (jinx--session-words '("bb")))
      (add-hook 'jinx--predicates
                (lambda (start) (equal (buffer-substring start (point)) "aa"))
                nil t)
      (jinx--check-region (point-min) (point-max))
      (should (equal (jinx-test--marked) '("cc"))))))

(ert-deftest jinx-test-excluded-part ()
  "An excluded part must not exclude the rest of the word."
  (dolist (prop '(face invisible))
    (with-temp-buffer
      (insert (propertize "LaTeX" prop 'bold) "-bsaed "
              (propertize "aa-bb" prop 'bold))
      (setq-local jinx--exclude-faces '(bold)
                  jinx--exclude-properties '(invisible))
      (let ((jinx--dicts nil))
        (jinx--check-region (point-min) (point-max))
        (should (equal (jinx-test--marked) '("LaTeX-bsaed")))))))

(ert-deftest jinx-test-save-without-final-period ()
  "The final period may end the sentence and must not be saved."
  (dolist (choice '("+" "+os.pth."))
    (with-temp-buffer
      (insert "os.pth.")
      (let ((jinx--dicts nil)
            (jinx--session-words nil)
            (jinx--save-keys `((?+ . ,#'jinx--save-session))))
        (cl-letf (((symbol-function #'jinx--correct-highlight)
                   (lambda (&rest _) choice)))
          (jinx--correct-overlay (make-overlay (point-min) (point-max))))
        (should (equal jinx--session-words '("os.pth")))))))

(ert-deftest jinx-test-region-boundaries ()
  ;; Regions starting or ending inside a word are extended to the
  ;; whole word
  (jinx-test--should "a Ph.Q. b"
    :dict ("a" "b") :misspelled ("Ph.Q.")
    :start 6 :end 7)
  (jinx-test--should "a Ph.D. b"
    :dict ("Ph.D.") :misspelled ()
    :start 4 :end 5))

(ert-deftest jinx-test-recheck-overlays ()
  ;; Words with inner punctuation are rechecked like during checking
  (with-temp-buffer
    (insert "fooBar-baz os.pth.")
    (cl-letf (((symbol-function #'jinx--mod-check)
               (lambda (_dict word) (and (member word '("foo" "Bar" "os")) t))))
      (setq-local jinx--dicts '(test)
                  jinx--session-words nil
                  jinx--camel t)
      (jinx--check-region (point-min) (point-max))
      (should (= (length (jinx--get-overlays (point-min) (point-max))) 2))
      (setq jinx--session-words (list "baz" "os.pth"))
      (jinx--recheck-overlays)
      (should-not (jinx--get-overlays (point-min) (point-max))))))

(ert-deftest jinx-test-recheck-camel-parts ()
  "Saving a camelCase word must also unmark its misspelled parts.

Only the part \"Baz\" of \"fooBaz\" is marked, but it becomes valid as part
of the saved word."
  (with-temp-buffer
    (insert "fooBaz")
    (let ((jinx--dicts nil)
          (jinx--session-words '("foo"))
          (jinx--camel t))
      (jinx--check-region (point-min) (point-max))
      (should (length= (jinx--get-overlays (point-min) (point-max)) 1))
      (push "fooBaz" jinx--session-words)
      (jinx--recheck-overlays)
      (should-not (jinx--get-overlays (point-min) (point-max))))))

(ert-deftest jinx-test-bounds-of-word ()
  (with-temp-buffer
    (insert " see Ph.D., well-known foo--bar -- ")
    (cl-flet ((word-at (pos)
                (goto-char pos)
                (when-let* ((bounds (jinx--bounds-of-word)))
                  (buffer-substring-no-properties (car bounds) (cdr bounds)))))
      (should (equal (word-at 8) "Ph.D."))
      (should (equal (word-at 13) "well-known"))
      (should (equal (word-at 26) "foo"))
      (should (equal (word-at 29) "bar"))
      ;; At the end of a word, choose it rather than the next one
      (should (equal (word-at 11) "Ph.D."))
      (should (equal (word-at 27) "foo"))
      (should (equal (word-at 32) "bar"))
      ;; Choose the previous word if point is not next to a word
      (should (equal (word-at 12) "Ph.D."))
      (should (equal (word-at 28) "foo"))
      (should (equal (word-at (point-max)) "bar"))
      ;; Choose the next word before the first word
      (should (equal (word-at (point-min)) "see"))
      ;; There is no word in an empty buffer
      (erase-buffer)
      (should-not (word-at (point-min))))))

(ert-deftest jinx-test-correct-word-navigation ()
  ;; Moving to the previous word must not get stuck in "wel-known"
  (with-temp-buffer
    (insert "a wel-known Ph.D. thing")
    (setq-local jinx-mode t)
    (let ((skips '(-1 -1 1 1 1 nil)) words)
      (cl-letf (((symbol-function #'jinx--correct-overlay)
                 (lambda (ov &rest _)
                   (push (buffer-substring-no-properties
                          (overlay-start ov) (overlay-end ov))
                         words)
                   (pop skips))))
        (jinx-correct-word 13 18))
      (should (equal (nreverse words)
                     '("Ph.D." "wel-known" "a" "wel-known" "Ph.D." "thing"))))))

(ert-deftest jinx-test-correct-word-quoted ()
  "Navigation in `jinx-correct-word' must not get stuck at quoted words.

Single quotes are word constituents in `text-mode', such that
`forward-to-word' stops at the opening quote.  `jinx--bounds-of-word'
must find the word there, even though its bounds exclude the quote."
  (with-temp-buffer
    (text-mode)
    (insert "foo 'bar' baz")
    (setq-local jinx-mode t)
    (let ((skips '(1 1 -1 -1 nil)) words)
      (cl-letf (((symbol-function #'jinx--correct-overlay)
                 (lambda (ov &rest _)
                   (push (buffer-substring-no-properties
                          (overlay-start ov) (overlay-end ov))
                         words)
                   (pop skips))))
        (jinx-correct-word 1 4))
      (should (equal (nreverse words) '("foo" "bar" "baz" "bar" "foo"))))))

(ert-deftest jinx-test-correct-replace-keeps-period ()
  (with-temp-buffer
    (insert "import os.pth. Then Ph.Q. now")
    (jinx--correct-replace (make-overlay 8 15) "os.path")
    (should (equal (buffer-string) "import os.path. Then Ph.Q. now"))
    (jinx--correct-replace (make-overlay 22 27) "Ph.D.")
    (should (equal (buffer-string) "import os.path. Then Ph.D. now"))))

;;; jinx-test.el ends here
