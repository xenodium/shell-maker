;;; shell-maker-history-tests.el --- Tests for history extraction -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'shell-maker)

;;; shell-maker--parse-history-chunk

(ert-deftest shell-maker-history-test-parse-chunk-basic ()
  "Parse a chunk with command and response."
  (let ((result (shell-maker--parse-history-chunk
                 "hello<shell-maker-end-of-prompt>Hi there")))
    (should (equal result '("hello" . "Hi there")))))

(ert-deftest shell-maker-history-test-parse-chunk-empty ()
  "Empty chunk returns nil."
  (should-not (shell-maker--parse-history-chunk "")))

(ert-deftest shell-maker-history-test-parse-chunk-command-only ()
  "Chunk with command but no response."
  (let ((result (shell-maker--parse-history-chunk
                 "hello<shell-maker-end-of-prompt>")))
    (should (equal (car result) "hello"))
    (should-not (cdr result))))

(ert-deftest shell-maker-history-test-parse-chunk-trims-whitespace ()
  "Whitespace around command and response is trimmed."
  (let ((result (shell-maker--parse-history-chunk
                 "  hello  <shell-maker-end-of-prompt>  world  ")))
    (should (equal result '("hello" . "world")))))

(ert-deftest shell-maker-history-test-parse-chunk-failed-command ()
  "Failed commands are excluded."
  (should-not (shell-maker--parse-history-chunk
               "hello<shell-maker-end-of-prompt><shell-maker-failed-command>")))

(ert-deftest shell-maker-history-test-parse-chunk-interrupted-command ()
  "Interrupted commands are kept."
  (let ((result (shell-maker--parse-history-chunk
                 "hello<shell-maker-end-of-prompt><shell-maker-interrupted-command>")))
    (should (equal (car result) "hello"))))

(ert-deftest shell-maker-history-test-parse-chunk-strips-markers ()
  "Internal markers are stripped from response."
  (let ((result (shell-maker--parse-history-chunk
                 "hello<shell-maker-end-of-prompt>world<shell-maker-something>")))
    (should (equal result '("hello" . "world")))))

;;; :history given to :execute-command

(defun shell-maker-history-test--submitted-histories (omit-history)
  "Submit two commands and return the `:history' each was given.
OMIT-HISTORY is passed to `make-shell-maker-config'."
  (let* ((shell-maker-root-path
          (file-name-as-directory (make-temp-file "shell-maker-history" t)))
         (histories)
         (config (make-shell-maker-config
                  :name "omit-history-test"
                  :omit-history omit-history
                  :execute-command
                  (lambda (command shell)
                    (push (map-elt shell :history) histories)
                    (funcall (map-elt shell :write-output) (upcase command))
                    (funcall (map-elt shell :finish-output) t))))
         (buffer))
    (unwind-protect
        (progn
          (shell-maker-define-major-mode config)
          (setq buffer (shell-maker-start config t nil t))
          (with-current-buffer buffer
            (shell-maker-submit :input "one")
            (shell-maker-submit :input "two"))
          (nreverse histories))
      (when buffer
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer)))
      (delete-directory shell-maker-root-path t))))

(ert-deftest shell-maker-history-test-execute-command-gets-history ()
  "The second command is given the first exchange."
  (should (equal (seq-map (lambda (history)
                            (seq-map (lambda (exchange)
                                       (cons (substring-no-properties (car exchange))
                                             (substring-no-properties (cdr exchange))))
                                     history))
                          (shell-maker-history-test--submitted-histories nil))
                 '(nil (("one" . "ONE"))))))

(ert-deftest shell-maker-history-test-omit-history ()
  "With `:omit-history' no command is given any."
  (should (equal (shell-maker-history-test--submitted-histories t)
                 '(nil nil))))

(ert-deftest shell-maker-history-test-omit-history-older-config ()
  "Configs created before omit-history existed can still submit."
  (let* ((shell-maker-root-path
          (file-name-as-directory (make-temp-file "shell-maker-history" t)))
         (submitted)
         ;; Only the slots before omit-history.
         (config (record 'shell-maker-config "older-config-test" nil nil nil
                         (lambda (command shell)
                           (push command submitted)
                           (funcall (map-elt shell :finish-output) t))
                         nil nil nil))
         (buffer))
    (unwind-protect
        (progn
          (shell-maker-define-major-mode config)
          (setq buffer (shell-maker-start config t nil t))
          (with-current-buffer buffer
            (shell-maker-submit :input "one"))
          (should (equal submitted '("one"))))
      (when buffer
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer)))
      (delete-directory shell-maker-root-path t))))

;;; shell-maker--extract-history

(defun shell-maker-history-test--marker (text)
  "Propertize TEXT with `shell-maker--marker'."
  (propertize text 'shell-maker--marker t))

(defun shell-maker-history-test--prompt (text)
  "Propertize TEXT with `comint-highlight-prompt' face."
  (propertize text 'font-lock-face 'comint-highlight-prompt))

(ert-deftest shell-maker-history-test-extract-basic ()
  "Extract history from a buffer with two exchanges."
  (with-temp-buffer
    (insert (shell-maker-history-test--prompt "Agent> ") "hello\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "Hi there\n"
            (shell-maker-history-test--prompt "Agent> ") "bye\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "Goodbye\n")
    (let ((result (shell-maker--extract-history "^Agent> ")))
      (should (= (length result) 2))
      (should (equal (car result) '("hello" . "Hi there")))
      (should (equal (nth 1 result) '("bye" . "Goodbye"))))))

(ert-deftest shell-maker-history-test-extract-empty-buffer ()
  "Empty buffer returns nil."
  (with-temp-buffer
    (should-not (shell-maker--extract-history "^Agent> "))))

(ert-deftest shell-maker-history-test-extract-single-exchange ()
  "Extract history from a buffer with one exchange."
  (with-temp-buffer
    (insert (shell-maker-history-test--prompt "Agent> ") "hello\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "Hi there\n")
    (let ((result (shell-maker--extract-history "^Agent> ")))
      (should (= (length result) 1))
      (should (equal (car result) '("hello" . "Hi there"))))))

(ert-deftest shell-maker-history-test-extract-multiline-response ()
  "Extract history with a multiline response."
  (with-temp-buffer
    (insert (shell-maker-history-test--prompt "Agent> ") "hello\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "line one\nline two\n")
    (let ((result (shell-maker--extract-history "^Agent> ")))
      (should (= (length result) 1))
      (should (equal (cdr (car result)) "line one\nline two")))))

(ert-deftest shell-maker-history-test-extract-skips-failed ()
  "Failed commands are excluded from history."
  (with-temp-buffer
    (insert (shell-maker-history-test--prompt "Agent> ") "good\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "response\n"
            (shell-maker-history-test--prompt "Agent> ") "bad\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            (shell-maker-history-test--marker "<shell-maker-failed-command>")
            "\n"
            (shell-maker-history-test--prompt "Agent> ") "also good\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "another response\n")
    (let ((result (shell-maker--extract-history "^Agent> ")))
      (should (= (length result) 2))
      (should (equal (car (car result)) "good"))
      (should (equal (car (nth 1 result)) "also good")))))

(ert-deftest shell-maker-history-test-extract-preserves-point ()
  "Extracting history should not move point."
  (with-temp-buffer
    (insert (shell-maker-history-test--prompt "Agent> ") "hello\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "Hi\n")
    (goto-char (point-min))
    (let ((pos (point)))
      (shell-maker--extract-history "^Agent> ")
      (should (= (point) pos)))))

(ert-deftest shell-maker-history-test-extract-ignores-marker-in-response ()
  "Marker text in LLM response (without property) should not split the response."
  (with-temp-buffer
    (insert (shell-maker-history-test--prompt "Agent> ") "explain\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "Here is the code:\n<shell-maker-end-of-prompt>\nMore text after\n")
    (let ((result (shell-maker--extract-history "^Agent> ")))
      (should (= (length result) 1))
      (should (equal (cdr (car result))
                     "Here is the code:\n<shell-maker-end-of-prompt>\nMore text after")))))

(ert-deftest shell-maker-history-test-search-prompt-leaves-point-when-not-found ()
  "Searching past prompt lookalikes should not move point when none is real."
  (with-temp-buffer
    (insert (shell-maker-history-test--prompt "Agent> ") "explain\n"
            (shell-maker-history-test--marker "<shell-maker-end-of-prompt>")
            "Here is a transcript excerpt:\n"
            "Agent> hello\n"
            "and the rest of the answer\n")
    (goto-char (point-min))
    (should (shell-maker--re-search-forward-prompt "^Agent> "))
    (let ((pos (point)))
      (should-not (shell-maker--re-search-forward-prompt "^Agent> "))
      (should (= (point) pos)))))

;;; Input ring persistence

(ert-deftest shell-maker-history-test-input-ring-round-trips-non-ascii ()
  "Non-ASCII entries with closure properties survive a write/read cycle.
See https://github.com/xenodium/shell-maker/issues/49"
  (let ((shell-maker-root-path (file-name-as-directory (make-temp-file "sm" t)))
        (config (make-shell-maker-config :name "Test"))
        (link (propertize "/tmp/foo.md" 'cursor-sensor-functions
                          (list (byte-compile
                                 (lambda (_window _old dir)
                                   (when (eq dir 'entered)
                                     (message "entered"))))))))
    (unwind-protect
        (progn
          (with-temp-buffer
            (setq-local comint-input-ring (make-ring 10))
            (ring-insert comint-input-ring "first")
            (ring-insert comint-input-ring (concat "日本語 " link))
            (shell-maker--write-input-ring-history config))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally (shell-maker-history-file-path config))
            (should (zerop (how-many (string 0) (point-min) (point-max)))))
          (with-temp-buffer
            (setq-local comint-input-ring nil)
            (shell-maker--read-input-ring-history config)
            (should (equal (ring-elements comint-input-ring)
                           '("日本語 /tmp/foo.md" "first")))
            (should-not (text-properties-at 0 (ring-ref comint-input-ring 0)))))
      (delete-directory shell-maker-root-path t))))

(ert-deftest shell-maker-history-test-input-ring-decodes-raw-byte-entries ()
  "Entries already persisted as raw UTF-8 bytes are decoded on read."
  (let ((shell-maker-root-path (file-name-as-directory (make-temp-file "sm" t)))
        (config (make-shell-maker-config :name "Test"))
        (ring (make-ring 10)))
    (unwind-protect
        (progn
          (ring-insert ring (encode-coding-string "日本語" 'utf-8))
          (make-directory (file-name-directory
                           (shell-maker-history-file-path config)) t)
          (with-temp-file (shell-maker-history-file-path config)
            (insert (prin1-to-string ring)))
          (with-temp-buffer
            (setq-local comint-input-ring nil)
            (shell-maker--read-input-ring-history config)
            (should (equal (ring-ref comint-input-ring 0) "日本語"))))
      (delete-directory shell-maker-root-path t))))

;;; shell-maker-search-history

(ert-deftest shell-maker-history-test-search-newest-first ()
  "Candidates are offered newest first, without repeats."
  (let ((shell-maker--config (make-shell-maker-config :name "search-test"))
        (offered))
    (with-temp-buffer
      (setq major-mode (shell-maker-major-mode shell-maker--config))
      (setq-local comint-input-ring (make-ring 10))
      (seq-do (lambda (input)
                (ring-insert comint-input-ring input))
              '("bbb" "a" "" "cc" "a"))
      (cl-letf (((symbol-function 'comint-line-beginning-position) #'point-min)
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   ;; Completion UIs query from the minibuffer, where
                   ;; `comint-input-ring' isn't the shell's.
                   (with-temp-buffer
                     (setq offered
                           (funcall (completion-metadata-get
                                     (completion-metadata "" collection nil)
                                     'display-sort-function)
                                    (all-completions "" collection))))
                   "cc")))
        (shell-maker-search-history))
      (should (equal offered '("a" "cc" "bbb")))
      (should (equal (buffer-string) "cc")))))

;;; shell-maker-files-path

(ert-deftest shell-maker-history-test-files-path ()
  "Files live under files-dir-name when given, or the downcased name."
  (let ((shell-maker-root-path "/root/"))
    (should (equal (shell-maker-files-path
                    (make-shell-maker-config :name "Agent"))
                   (expand-file-name "/root/agent/")))
    (should (equal (shell-maker-history-file-path
                    (make-shell-maker-config :name "Agent"
                                             :files-dir-name "agent-shell"))
                   (expand-file-name "/root/agent-shell/history")))))

(ert-deftest shell-maker-history-test-files-path-older-config ()
  "Configs created before files-dir-name existed use the downcased name."
  (let ((shell-maker-root-path "/root/"))
    (should (equal (shell-maker-files-path
                    ;; Only the slots before files-dir-name.
                    (record 'shell-maker-config "Agent" nil nil nil nil nil nil))
                   (expand-file-name "/root/agent/")))))

(provide 'shell-maker-history-tests)

;;; shell-maker-history-tests.el ends here
