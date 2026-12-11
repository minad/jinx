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
    ;; `jinx--get-overlays' starts with the first overlay after point
    (goto-char (point-min))
    (mapcar (lambda (ov) (buffer-substring-no-properties
                          (overlay-start ov) (overlay-end ov)))
            (jinx--get-overlays (point-min) (point-max)))))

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

(ert-deftest jinx-test-ellipsis ()
  (jinx-test--should "foo...bar"
    :dict ("foo" "bar") :misspelled ())
  (jinx-test--should "fooo..."
    :dict ("foo") :misspelled ("fooo")))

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

;;; jinx-test.el ends here
