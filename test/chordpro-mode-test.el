(require 'ert)
(require 'cl-lib)
(require 'chordpro-mode)

(ert-deftest chordpro-a2crd-interactive-flush-empty-lines-uses-markers ()
  "Interactive `chordpro-a2crd' should keep region end correct after flushing.

This catches the bug where an active-region END was passed as an
integer.  After `flush-lines' deleted an empty line, the stale END
caused text after the original region to be included."
  (with-temp-buffer
    (insert "pre\nA\n\nB\npost\n")
    ;; Select only:
    ;;
    ;;   A
    ;;
    ;;   B
    ;;
    ;; not the surrounding pre/post text.
    (let ((start (progn
                   (goto-char (point-min))
                   (search-forward "A")
                   (match-beginning 0)))
          (end (progn
                 (search-forward "post")
                 (match-beginning 0)))
          captured-region)
      (goto-char start)
      (push-mark end nil t)

      (let ((mark-active t)
            (transient-mark-mode t)
            (current-prefix-arg '(4))) ; universal prefix: flush empty lines
        (cl-letf (((symbol-function #'shell-command-on-region)
                   (lambda (beg end _command &rest _args)
                     (setq captured-region
                           (buffer-substring-no-properties beg end))
                     0)))
          (call-interactively #'chordpro-a2crd)))

      ;; The empty line inside the region should be removed.
      (should (equal (buffer-string) "pre\nA\nB\npost\n"))

      ;; Most importantly, the shell command should receive only the adjusted
      ;; original region, not text after it such as \"p\" from \"post\".
      (should (equal captured-region "A\nB\n")))))

(ert-deftest chordpro-close-environment-directive-skips-closed-inner-environment ()
  "`chordpro-close-environment-directive' should close the outer open block.

This catches the bug where the command searched backward only to the
nearest environment directive.  If that directive was an already-closed
inner block's `{end_of_...}', the command incorrectly errored instead of
closing the surrounding still-open environment."
  (with-temp-buffer
    (insert "{start_of_verse}\n"
            "Verse line\n"
            "{start_of_chorus}\n"
            "Chorus line\n"
            "{end_of_chorus}\n"
            "Back to verse")
    (goto-char (point-max))

    (chordpro-close-environment-directive)

    (should
     (equal (buffer-string)
            "{start_of_verse}\n"
            "Verse line\n"
            "{start_of_chorus}\n"
            "Chorus line\n"
            "{end_of_chorus}\n"
            "Back to verse\n"
            "{end_of_verse}\n"))))
