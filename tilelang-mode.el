;;; tilelang-mode.el --- TileLang language support and CUDA debugging -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: TileLang Emacs contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, python, cuda, gpu, tools
;; URL: https://github.com/tile-ai/tilelang-vscode-edition

;; This file is not part of GNU Emacs.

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

;; Emacs Lisp implementation of the TileLang VS Code Edition extension
;; (`tilelang-vscode-edition').  Provides:
;;
;; - Syntax highlighting (font-lock) for TileLang DSL constructs
;;   (`T.alloc_*', `T.Tensor', `T.Kernel', `T.Parallel', `T.Pipelined',
;;   `T.copy', `@T.prim_func', `@T.macro', and `# <typecheck>' directives).
;; - Language server integration with `tlsp' via built-in `eglot' (with
;;   native inlay hints support) or `lsp-mode'.
;;   Python source line mapping, pending breakpoints, and generated
;;   `.c'/`.cu' source browsing.
;;
;; To enable automatically in Python buffers containing TileLang code:
;;
;;   (require 'tilelang-mode)
;;   (add-hook 'python-mode-hook #'tilelang-maybe-enable)
;;   (add-hook 'python-ts-mode-hook #'tilelang-maybe-enable)

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'tilelang-lsp)
(require 'tilelang-debug)

;;;; Customization

(defgroup tilelang nil
  "TileLang language support and CUDA debugging."
  :group 'languages
  :prefix "tilelang-")

(defcustom tilelang-python-path "python"
  "Path to the Python interpreter that has the `tlsp' package installed.
When set to \"python\" or unavailable, `tilelang-mode' falls back to
`python-shell-interpreter', `python', and `python3'."
  :type 'string
  :group 'tilelang)

(defcustom tilelang-enable-inlay-hints t
  "Non-nil to enable inlay hints for TileLang buffers when supported."
  :type 'boolean
  :group 'tilelang)

(defcustom tilelang-server-args nil
  "Additional command-line arguments passed to `python -m tlsp'.
For example, \='(\"--target\" \"c\") sets the default analysis target."
  :type '(repeat string)
  :group 'tilelang)

(defcustom tilelang-server-env '(("TILELANG_ENABLE_DATA_RACE_CHECK" . "1")
                               ("PYTHONSAFEPATH" . "1"))
  "Environment variables merged over the inherited environment for `tlsp'.
Each element is a cons cell (NAME . VALUE) of strings.  The defaults
enable TileLang data-race diagnostics and `PYTHONSAFEPATH=1' so an
unbuilt `tilelang/' source checkout at the project root cannot shadow
the installed `tilelang' package in the `tlsp' environment.  Remove an
entry to opt out."
  :type '(alist :key-type string :value-type string)
  :group 'tilelang)

(defcustom tilelang-server-module-root nil
  "Optional directory containing the `tlsp' Python package.
When non-nil, it is prepended to PYTHONPATH for both the LSP server and
the CUDA debugger.  When nil, `tilelang-mode' checks whether the parent
directory of this package contains `tlsp/__init__.py'."
  :type '(choice (const :tag "Auto-detect" nil)
                 (directory :tag "Directory"))
  :group 'tilelang)

(defcustom tilelang-lsp-client 'auto
  "LSP client backend used by `tilelang-lsp-start'."
  :type '(choice (const :tag "Auto (prefer lsp-mode if active, else eglot)" auto)
                 (const :tag "Eglot (built-in)" eglot)
                 (const :tag "lsp-mode" lsp-mode)
                 (const :tag "Disabled" none))
  :group 'tilelang)

(defcustom tilelang-auto-start-lsp nil
  "Non-nil to start the `tlsp' LSP server automatically on mode enable."
  :type 'boolean
  :group 'tilelang)

(defcustom tilelang-debug-cuda-gdb-path ""
  "Path to `cuda-gdb' used by `tilelang-debug-kernel'.
Leave empty to search PATH and `/usr/local/cuda/bin/cuda-gdb'."
  :type 'string
  :group 'tilelang)

(defcustom tilelang-debug-device-debug t
  "Non-nil to compile device code with `-G' for full debug information.
When nil, `-lineinfo' is used for faster line-only debugging."
  :type 'boolean
  :group 'tilelang)

(defcustom tilelang-debug-break-on-launch t
  "Non-nil to set `cuda break_on_launch application' in `cuda-gdb'.
When nil, only Python pending breakpoints stop execution."
  :type 'boolean
  :group 'tilelang)

(defcustom tilelang-debug-auto-run t
  "Non-nil to start the script as soon as `cuda-gdb' is ready.
The script only starts on its own when something will stop it:
`tilelang-debug-break-on-launch', or the breakpoint set by calling
`tilelang-debug-kernel' with a prefix argument.  Otherwise, and when
this is nil, the session waits at the `cuda-gdb' prompt so that
breakpoints can be set before starting it with `gud-go'."
  :type 'boolean
  :group 'tilelang)

(defcustom tilelang-debug-args nil
  "Command-line arguments forwarded to the debugged Python script."
  :type '(repeat string)
  :group 'tilelang)

(defcustom tilelang-debug-extra-env nil
  "Extra environment variables for the debuggee process.
Each element is a cons cell (NAME . VALUE).  PYTHONPATH is merged rather
than replaced, preserving the `tlsp' module path and inherited entries."
  :type '(alist :key-type string :value-type string)
  :group 'tilelang)

(defcustom tilelang-debug-dir ""
  "Directory for generated CUDA debug sources.
Relative paths are resolved against the project root (or the script
directory).  Defaults to `.tlsp/debug' when empty."
  :type 'string
  :group 'tilelang)

(defcustom tilelang-debug-line-directives t
  "Non-nil to enable `tl.emit_line_directives' for Python line mapping.
Set to nil to pass `--no-line-directives' to `tlsp.debug' and inspect
generated CUDA source directly."
  :type 'boolean
  :group 'tilelang)

(defcustom tilelang-debug-keep-cache nil
  "Non-nil to pass `--keep-cache' to `tlsp.debug'.
By default, caching is disabled to guarantee a debug build."
  :type 'boolean
  :group 'tilelang)

;;;; Faces

(defgroup tilelang-faces nil
  "Faces used by `tilelang-mode'."
  :group 'tilelang
  :group 'faces)

(defface tilelang-namespace-face
  '((t :inherit font-lock-builtin-face))
  "Face for TileLang namespace prefixes (`T' or `tilelang.language')."
  :group 'tilelang-faces)

(defface tilelang-alloc-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for `T.alloc_*' buffer allocation calls."
  :group 'tilelang-faces)

(defface tilelang-type-face
  '((t :inherit font-lock-type-face))
  "Face for TileLang type annotations (`T.Tensor', `T.Buffer', etc.)."
  :group 'tilelang-faces)

(defface tilelang-kernel-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for `T.Kernel' and `T.ceildiv'."
  :group 'tilelang-faces)

(defface tilelang-loop-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for `T.Parallel', `T.Pipelined', `T.Serial', and `T.Reduce'."
  :group 'tilelang-faces)

(defface tilelang-builtin-face
  '((t :inherit font-lock-builtin-face))
  "Face for TileLang builtin operations (`T.copy', `T.gemm', etc.)."
  :group 'tilelang-faces)

(defface tilelang-decorator-face
  '((t :inherit font-lock-preprocessor-face :weight bold))
  "Face for TileLang decorators (`@T.prim_func', `@T.macro', `@tilelang.jit')."
  :group 'tilelang-faces)

(defface tilelang-directive-face
  '((t :inherit font-lock-warning-face :weight bold))
  "Face for `# <typecheck> ...' directives."
  :group 'tilelang-faces)

;;;; Font-lock keywords (mirrors syntaxes/tilelang-injection.tmLanguage.json)

(defconst tilelang--alloc-names
  '("alloc_fragment"
    "alloc_shared"
    "alloc_local"
    "alloc_var"
    "alloc_barrier"
    "alloc_tmem"
    "alloc_reducer"
    "alloc_descriptor"
    "alloc_wgmma_desc"
    "alloc_tcgen05_smem_desc"
    "alloc_tcgen05_instruction_desc"
    "alloc_tcgen05_instr_desc")
  "TileLang buffer allocation function names.")

(defconst tilelang--type-names
  '("Tensor" "buffer" "tensor" "Buffer")
  "TileLang buffer/tensor type annotation names.")

(defconst tilelang--kernel-names
  '("Kernel" "ceildiv")
  "TileLang kernel helper names.")

(defconst tilelang--loop-names
  '("Parallel" "Pipelined" "Serial" "Reduce")
  "TileLang loop construct names.")

(defconst tilelang--builtin-names
  '("copy" "fill" "reduce" "gemm" "clear" "atomic_add")
  "TileLang builtin operation names.")

(defconst tilelang--decorator-names
  '("prim_func" "macro")
  "TileLang language decorator names.")

(defun tilelang--make-ns-regexp (names &optional decorator-p)
  "Build a regexp matching `T.<name>' or `tilelang.language.<name>' for NAMES.
When DECORATOR-P is non-nil, require a leading `@' prefix."
  (concat
   (if decorator-p "@[[:space:]]*" "\\_<")
   "\\(" (regexp-opt '("T" "tilelang.language")) "\\)"
   "[[:space:]]*\\.[[:space:]]*"
   "\\(" (regexp-opt names) "\\)\\_>"))

(defconst tilelang-font-lock-keywords
  `((,(tilelang--make-ns-regexp tilelang--decorator-names t)
     (1 'tilelang-namespace-face t)
     (2 'tilelang-decorator-face t))
    ("@[[:space:]]*\\(tilelang\\)[[:space:]]*\\.[[:space:]]*\\(jit\\)\\_>"
     (1 'tilelang-namespace-face t)
     (2 'tilelang-decorator-face t))
    (,(tilelang--make-ns-regexp tilelang--alloc-names)
     (1 'tilelang-namespace-face t)
     (2 'tilelang-alloc-face t))
    (,(tilelang--make-ns-regexp tilelang--type-names)
     (1 'tilelang-namespace-face t)
     (2 'tilelang-type-face t))
    (,(tilelang--make-ns-regexp tilelang--kernel-names)
     (1 'tilelang-namespace-face t)
     (2 'tilelang-kernel-face t))
    (,(tilelang--make-ns-regexp tilelang--loop-names)
     (1 'tilelang-namespace-face t)
     (2 'tilelang-loop-face t))
    (,(tilelang--make-ns-regexp tilelang--builtin-names)
     (1 'tilelang-namespace-face t)
     (2 'tilelang-builtin-face t))
    ("#[[:space:]]*\\(<typecheck>\\)\\(.*\\)$"
     (1 'tilelang-directive-face t)
     (2 'font-lock-constant-face t)))
  "Font-lock keyword rules injected into Python buffers by `tilelang-mode'.")

;;;; Shared helpers

(defun tilelang--project-root (&optional file)
  "Return the root directory for FILE or the current buffer.
Checks `project-current', then `vc-root-dir', then the directory of FILE
or `default-directory'."
  (let* ((target (or file (buffer-file-name)))
         (dir (if target (file-name-directory target) default-directory))
         (proj (let ((default-directory dir))
                 (ignore-errors (project-current nil dir)))))
    (expand-file-name
     (cond
      ((and proj (fboundp 'project-root)) (project-root proj))
      ((and dir (fboundp 'vc-root-dir)
            (let ((default-directory dir)) (vc-root-dir))))
      (dir)
      (t default-directory)))))

(defun tilelang--package-dir ()
  "Return the directory containing `tilelang-mode.el'."
  (let ((lib (or load-file-name
                 (locate-library "tilelang-mode")
                 buffer-file-name)))
    (when lib
      (file-name-directory (expand-file-name lib)))))

(defun tilelang--detect-server-module-root ()
  "Return the directory containing the `tlsp' package, or nil.
Checks `tilelang-server-module-root' first, then the parent directory of
this Emacs Lisp package (mirroring the `tilelang-vscode-edition' layout)."
  (cond
   ((and tilelang-server-module-root
         (file-directory-p tilelang-server-module-root))
    (expand-file-name tilelang-server-module-root))
   (t
    (let ((pkg-dir (tilelang--package-dir)))
      (when pkg-dir
        (let* ((repo-root (directory-file-name
                           (expand-file-name ".." pkg-dir)))
               (tlsp-init (expand-file-name "tlsp/__init__.py" repo-root)))
          (when (file-exists-p tlsp-init)
            repo-root)))))))

(defun tilelang--merge-pythonpath (&rest paths)
  "Merge PATHS into a single PYTHONPATH string using variable `path-separator'.
Drops nil/empty entries and duplicate entries while preserving order."
  (let ((seen (make-hash-table :test #'equal))
        (result nil))
    (dolist (entry paths)
      (when (and entry (not (string-empty-p entry)))
        (dolist (part (split-string entry path-separator t))
          (unless (or (string-empty-p part) (gethash part seen))
            (puthash part t seen)
            (push part result)))))
    (when result
      (mapconcat #'identity (nreverse result) path-separator))))

(defvar tilelang-pipx-python-candidates
  '("~/.local/share/pipx/venvs/tlsp/bin/python")
  "Candidate Python paths checked when `tilelang-python-path' is default.")

(defun tilelang--find-pipx-python ()
  "Return the first executable Python from `tilelang-pipx-python-candidates'."
  (cl-find-if (lambda (path)
                (file-executable-p (expand-file-name path)))
              tilelang-pipx-python-candidates))

(defun tilelang--resolve-python-path (&optional configured)
  "Resolve a working Python interpreter path.
Checks CONFIGURED (defaulting to `tilelang-python-path'), then pipx
installations in `tilelang-pipx-python-candidates', then
`python-shell-interpreter', then \"python\" and \"python3\"."
  (let ((cfg (or configured tilelang-python-path "python"))
        (pipx-py (tilelang--find-pipx-python)))
    (or
     (and cfg
          (not (string-empty-p cfg))
          (not (string= cfg "python"))
          (executable-find cfg))
     (and pipx-py (expand-file-name pipx-py))
     (and (boundp 'python-shell-interpreter)
          python-shell-interpreter
          (executable-find python-shell-interpreter))
     (executable-find "python")
     (executable-find "python3")
     (if (and cfg (not (string-empty-p cfg))) cfg "python"))))

(defun tilelang--resolve-executable (command)
  "Resolve COMMAND to an absolute path if found on PATH."
  (cond
   ((or (null command) (string-empty-p command)) command)
   ((file-name-absolute-p command) command)
   (t (or (executable-find command) command))))

(defun tilelang--buffer-uses-tilelang-p ()
  "Return non-nil if the current buffer appears to use TileLang."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (re-search-forward
       (rx (or (seq line-start (* blank) (or "import" "from") (+ blank) "tilelang" word-end)
               (seq "@" (* blank) "tilelang.jit" word-end)
               (seq "@" (* blank) "T." (or "prim_func" "macro") word-end)
               (seq word-start "tilelang.language" word-end)
               (seq "#" (* blank) "<typecheck>")))
       nil t))))

;;;; Interactive helpers

;;;###autoload
(defun tilelang-insert-typecheck-directive (args)
  "Insert a `# <typecheck> ARGS' directive above the current line.
Example ARGS: `M=1024, N=1024, K=1024, block_M=128, kernel=matmul'."
  (interactive "s<typecheck> args (e.g. M=1024, N=1024, kernel=matmul): ")
  (let ((trimmed (string-trim args)))
    (save-excursion
      (beginning-of-line)
      (let ((indent (buffer-substring-no-properties
                     (point)
                     (save-excursion (skip-chars-forward " \t") (point)))))
        (insert indent "# <typecheck>"
                (if (string-empty-p trimmed) "" (concat " " trimmed))
                "\n")))))

;;;; Keymap & menu

(defvar tilelang-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c t l") #'tilelang-lsp-start)
    (define-key map (kbd "C-c t r") #'tilelang-restart-server)
    (define-key map (kbd "C-c t q") #'tilelang-stop-server)
    (define-key map (kbd "C-c t o") #'tilelang-show-output)
    (define-key map (kbd "C-c t d") #'tilelang-debug-kernel)
    (define-key map (kbd "C-c t g") #'tilelang-open-generated-source)
    (define-key map (kbd "C-c t a") #'tilelang-analyze-once)
    (define-key map (kbd "C-c t t") #'tilelang-insert-typecheck-directive)
    map)
  "Keymap for `tilelang-mode'.")

(easy-menu-define tilelang-mode-menu tilelang-mode-map
  "Menu for `tilelang-mode'."
  '("TileLang"
    ["Start LSP Server" tilelang-lsp-start t]
    ["Restart LSP Server" tilelang-restart-server t]
    ["Stop LSP Server" tilelang-stop-server t]
    ["Show LSP Output" tilelang-show-output t]
    ["Analyze File Once (CLI)" tilelang-analyze-once t]
    "---"
    ["Debug CUDA Kernel" tilelang-debug-kernel t]
    ["Open Generated CUDA Source" tilelang-open-generated-source t]
    "---"
    ["Insert <typecheck> Directive" tilelang-insert-typecheck-directive t]
    ["Customize TileLang" (customize-group 'tilelang) t]))

;;;; Minor mode

;;;###autoload
(define-minor-mode tilelang-mode
  "Minor mode providing TileLang DSL highlighting, LSP, and CUDA debugging.
Designed to be enabled on top of `python-mode' or `python-ts-mode'."
  :lighter " TileLang"
  :keymap tilelang-mode-map
  (if tilelang-mode
      (progn
        (font-lock-add-keywords nil tilelang-font-lock-keywords 'append)
        (font-lock-flush)
        (when tilelang-auto-start-lsp
          (tilelang-lsp-ensure)))
    (font-lock-remove-keywords nil tilelang-font-lock-keywords)
    (font-lock-flush)))

;;;###autoload
(defun tilelang-maybe-enable ()
  "Enable `tilelang-mode' if the current buffer appears to use TileLang."
  (interactive)
  (when (and (not tilelang-mode)
             (tilelang--buffer-uses-tilelang-p))
    (tilelang-mode 1)))

(provide 'tilelang-mode)
;;; tilelang-mode.el ends here
