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
