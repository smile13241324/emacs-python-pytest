;;; -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)

;; ------------------------Helpers------------------------------------------------
(defmacro pytest-test-with-temp-text (text &rest body)
  (declare (indent 1) (debug t))
  `(let ((inside-text (if (stringp ,text) ,text (eval ,text))))
     (with-temp-buffer
       (setq python-indent-offset 2
             python-indent-guess-indent-offset nil)
       (python-mode)
       (let ((point (string-match "<point>" inside-text)))
         (if point
             (progn
               (insert (replace-match "" nil nil inside-text))
               (goto-char (1+ (match-beginning 0))))
           (insert inside-text)
           (goto-char (point-min))))
       (font-lock-ensure (point-min) (point-max))
       ,@body)))

(defmacro pytest-skip-unless-python-treesit (&rest body)
  "Run BODY only if tree-sitter and the Python grammar are available; otherwise skip."
  (declare (indent 0) (debug t))
  `(if (and (featurep 'treesit)
            (fboundp 'treesit-language-available-p)
            (treesit-language-available-p 'python))
       (progn ,@body)
     (ert-skip "tree-sitter Python grammar not available")))

(defun python-pytest--test-make-temp-exe-with-spaces ()
  "Create a temporary executable path with spaces, return (DIR EXE).
Caller is responsible for cleanup (delete-file and delete-directory)."
  (let* ((dir (make-temp-file "py ert " t))  ;; note the space in the directory name
         (exe (expand-file-name "pytest" dir)))
    (with-temp-file exe
      (insert "#!/bin/sh\nexit 0\n"))
    (set-file-modes exe #o755)
    (list dir exe)))

;; ------------------------Tests: treesit-dependent------------------------------
(ert-deftest get-current-def-outside-class ()
  (pytest-skip-unless-python-treesit
   (pytest-test-with-temp-text (concat
                                "def foo():<point>\n"
                                "  pass\n"
                                "def bar():\n"
                                "  pass\n")
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "foo"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "foo"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "bar"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "bar"))
                               ;; when the buffer is narrowed, we should get the same result.
                               (goto-char (point-min))
                               (search-forward "foo")
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "foo")))
                               (forward-line 1)
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "foo")))
                               (forward-line 1)
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "bar")))
                               (forward-line 1)
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "bar"))))))

(ert-deftest get-current-def-inside-class ()
  (pytest-skip-unless-python-treesit
   (pytest-test-with-temp-text (concat
                                "class TestGroup:\n"
                                "  def foo():<point>\n"
                                "    pass\n"
                                "  def bar():\n"
                                "    pass\n")
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::foo"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::foo"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::bar"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::bar"))
                               ;; when the buffer is narrowed, we should get the same result
                               (goto-char (point-min))
                               (search-forward "foo")
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::foo")))
                               (forward-line 1)
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::foo")))
                               (forward-line 1)
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::bar")))
                               (forward-line 1)
                               (save-restriction
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestGroup::bar"))))))

(ert-deftest get-current-def-inside-multiple-classes ()
  (pytest-skip-unless-python-treesit
   (pytest-test-with-temp-text (string-join
                                '("class TestDepthOne:"
                                  "  class TestDepthTwo:"
                                  "    class TestDepthThree:"
                                  "      def foo():<point>"
                                  "        pass"
                                  "      def bar():"
                                  "        pass")
                                "\n")
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::foo"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::foo"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::bar"))
                               (forward-line 1)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::bar"))
                               (forward-line 1)
                               ;; when the buffer is narrowed, we should get the same result.
                               (goto-char (point-min))
                               (save-restriction
                                 (search-forward "foo")
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::foo")))
                               (save-restriction
                                 (forward-line 1)
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::foo")))
                               (save-restriction
                                 (forward-line 1)
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::bar")))
                               (save-restriction
                                 (forward-line 1)
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::bar"))))
   (pytest-test-with-temp-text (string-join
                                '("class TestDepthOne:"
                                  "  def test_depth_one():<point>"
                                  "    pass"
                                  "  class TestDepthTwo:"
                                  "    def test_depth_two():"
                                  "      pass"
                                  "    class TestDepthThree:"
                                  "      def test_depth_three():"
                                  "        pass")
                                "\n")
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::test_depth_one"))
                               (search-forward "test_depth_two")
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::test_depth_two"))
                               (search-forward "test_depth_three")
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::test_depth_three"))
                               ;; when the buffer is narrowed, we should get the same result.
                               (goto-char (point-min))
                               (save-restriction
                                 (search-forward "test_depth_one")
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::test_depth_one")))
                               (save-restriction
                                 (search-forward "test_depth_two")
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::test_depth_two")))
                               (save-restriction
                                 (search-forward "test_depth_three")
                                 (narrow-to-defun)
                                 (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::test_depth_three"))))))

(ert-deftest get-current-def-inside-def ()
  (pytest-skip-unless-python-treesit
   (pytest-test-with-temp-text (string-join
                                '("def foo():"
                                  "  def bar():"
                                  "    pass<point>")
                                "\n")
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "foo"))
                               (narrow-to-defun)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "foo")))
   (pytest-test-with-temp-text (string-join
                                '("class TestDepthOne:"
                                  "  class TestDepthTwo:"
                                  "    class TestDepthThree:"
                                  "      def foo():"
                                  "        def bar():<point>"
                                  "          pass")
                                "\n")
                               ;; We want to get the outermost def because pytest can't
                               ;; identify defs inside defs. In other words, pytest can
                               ;; only identify those defs that are not contained within
                               ;; other defs.
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::foo"))
                               ;; when the buffer is narrowed, we should get the same result.
                               (narrow-to-defun)
                               (should (equal (python-pytest--node-id-def-at-point-treesit) "TestDepthOne::TestDepthTwo::TestDepthThree::foo")))))

(ert-deftest get-current-class-outside-class ()
  (pytest-skip-unless-python-treesit
   (pytest-test-with-temp-text (string-join
                                '("class Test:"
                                  "  def foo():"
                                  "    pass<point>")
                                "\n")
                               (should (equal (python-pytest--node-id-class-at-point-treesit) "Test"))
                               ;; when the buffer is narrowed, we should get the same result.
                               (narrow-to-defun)
                               (should (equal (python-pytest--node-id-class-at-point-treesit) "Test")))))

(ert-deftest get-current-class-inside-class ()
  (pytest-skip-unless-python-treesit
   ;; when the buffer is not narrowed
   (pytest-test-with-temp-text (string-join
                                '("class TestDepthOne:"
                                  "  class TestDepthTwo:"
                                  "    def foo():"
                                  "      pass<point>")
                                "\n")
                               (should (equal
                                        (python-pytest--node-id-class-at-point-treesit)
                                        "TestDepthOne::TestDepthTwo"))
                               ;; when the buffer is narrowed, we should get the same result.
                               (narrow-to-defun)
                               (should (equal
                                        (python-pytest--node-id-class-at-point-treesit)
                                        "TestDepthOne::TestDepthTwo")))))

(ert-deftest get-current-class-inside-multiple-classes ()
  (pytest-skip-unless-python-treesit
   (pytest-test-with-temp-text (string-join
                                '("class TestDepthOne:"
                                  "  class TestDepthTwo:"
                                  "    class TestDepthThree:"
                                  "      class TestDepthFour:"
                                  "        class TestDepthFive:"
                                  "          def foo():"
                                  "            pass<point>")
                                "\n")
                               (should (equal
                                        (python-pytest--node-id-class-at-point-treesit)
                                        "TestDepthOne::TestDepthTwo::TestDepthThree::TestDepthFour::TestDepthFive"))
                               ;; when the buffer is narrowed, we should get the same result.
                               (narrow-to-defun)
                               (should (equal
                                        (python-pytest--node-id-class-at-point-treesit)
                                        "TestDepthOne::TestDepthTwo::TestDepthThree::TestDepthFour::TestDepthFive")))))

;; ------------------------Tests: executable/command behavior-------------------
(ert-deftest python-pytest-command-composes-quoted-exe-when-path-has-spaces ()
  "Absolute executable with spaces should be validated and quoted when composing command."
  ;; On Windows, file-executable-p for a shell script may not be meaningful; skip.
  (when (eq system-type 'windows-nt) (ert-skip "Not applicable on Windows"))
  (cl-destructuring-bind (dir exe) (python-pytest--test-make-temp-exe-with-spaces)
    (unwind-protect
        (let ((python-pytest-executable exe)
              (python-pytest-check-executable t)
              captured)
          ;; Stub run-command to capture the composed shell command without spawning a process.
          (cl-letf (((symbol-function 'python-pytest--run-command)
                     (lambda (&rest kwargs)
                       (setq captured (plist-get kwargs :command))
                       "noop")))
            (python-pytest--run :args '("--color=no"))
            ;; Expect the command to start with a single-quoted absolute path.
            (should (string-match (concat "^" (regexp-quote (format "'%s'" exe))) captured))))
      (ignore-errors (delete-file exe))
      (ignore-errors (delete-directory dir t)))))  ;; recursive for robustness

(ert-deftest python-pytest-ensure-command-executable-accepts-quoted-path-with-spaces ()
  "Edited/repeated command with a quoted path as head token should validate."
  ;; On Windows, file-executable-p for a shell script may not be meaningful; skip.
  (when (eq system-type 'windows-nt) (ert-skip "Not applicable on Windows"))
  (cl-destructuring-bind (dir exe) (python-pytest--test-make-temp-exe-with-spaces)
    (unwind-protect
        (let ((python-pytest-check-executable t)
              (cmd (format "'%s' --color=no" exe)))
          (should (ignore-errors (python-pytest--ensure-command-executable cmd) t)))
      (ignore-errors (delete-file exe))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest python-pytest-ensure-command-executable-errors-when-head-missing ()
  "Edited/repeated command with a missing head executable should error."
  (let ((python-pytest-check-executable t))
    (should-error
     (python-pytest--ensure-command-executable "pytest-not-installed-xyz --color=no")
     :type 'user-error)))

(ert-deftest python-pytest-composite-launcher-head-on-path-passes ()
  "Composite launcher: head token on PATH should pass ensure and compose unquoted."
  (let ((python-pytest-executable "poetry run pytest")
        (python-pytest-check-executable t)
        captured)
    ;; Pretend ‘poetry’ exists in PATH regardless of environment.
    (cl-letf (((symbol-function 'executable-find)
               (lambda (prog)
                 (when (string= prog "poetry") "/usr/bin/poetry")))
              ;; Capture composed command instead of actually running it.
              ((symbol-function 'python-pytest--run-command)
               (lambda (&rest kwargs)
                 (setq captured (plist-get kwargs :command))
                 "noop")))
      (python-pytest--run :args '("-q"))
      ;; Ensure the command begins with the composite string (unquoted).
      (should (string-prefix-p "poetry run pytest -q" captured)))))

(ert-deftest python-pytest-composite-launcher-head-missing-errors ()
  "Composite launcher: missing head token on PATH should error."
  (let ((python-pytest-executable "pipenv run pytest")
        (python-pytest-check-executable t))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_prog) nil)))
      (should-error (python-pytest--ensure-executable) :type 'user-error))))

(ert-deftest python-pytest-ensure-command-executable-accepts-double-quoted-path ()
  "Edited/repeated command with a double-quoted path as head token should validate."
  (when (eq system-type 'windows-nt) (ert-skip "Not applicable on Windows"))
  (cl-destructuring-bind (dir exe) (python-pytest--test-make-temp-exe-with-spaces)
    (unwind-protect
        (let ((python-pytest-check-executable t)
              (cmd (format "\"%s\" --color=no" exe)))
          (should (ignore-errors (python-pytest--ensure-command-executable cmd) t)))
      (ignore-errors (delete-file exe))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest python-pytest-ensure-command-executable-errors-when-empty ()
  "An empty command string must error with `user-error'."
  (let ((python-pytest-check-executable t))
    (should-error (python-pytest--ensure-command-executable "") :type 'user-error)))

(ert-deftest python-pytest-shell-command-flag-nix ()
  "On non-Windows systems, we should use -c."
  (when (eq system-type 'windows-nt) (ert-skip "Windows-only"))
  (should (string= (python-pytest--shell-command-flag) "-c")))
