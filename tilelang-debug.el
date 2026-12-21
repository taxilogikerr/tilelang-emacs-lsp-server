;;; tilelang-debug.el --- CUDA-GDB debugging for TileLang kernels -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: TileLang Emacs contributors
;; Keywords: languages, python, cuda, debug, tools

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

;; Emacs Lisp port of `src/cudaDebug.ts' and the CUDA debugging commands
;; from `tilelang-vscode-edition'.  Launches `cuda-gdb' through Emacs's
;; built-in `gdb-mi' (`gdb') running `python -m tlsp.debug', with Python
;; source line mapping (`tl.emit_line_directives'), `-G' or `-lineinfo'
;; device flags, cache isolation, and generated `.c'/`.cu' browsing.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;; Forward declarations from tilelang-mode.el and tilelang-lsp.el.
(defvar tilelang-debug-cuda-gdb-path)
(defvar tilelang-debug-device-debug)
(defvar tilelang-debug-break-on-launch)
(defvar tilelang-debug-args)
(defvar tilelang-debug-extra-env)
(defvar tilelang-debug-dir)
(defvar tilelang-debug-line-directives)
(defvar tilelang-debug-keep-cache)
(defvar tilelang-debug-auto-run)
(defvar tilelang-lsp-output-buffer)
(defvar gud-chdir-before-run)
(defvar gud-comint-buffer)
(defvar gud-minor-mode)
(defvar gud-tool-bar-map)
(defvar gdb-non-stop-setting)
(declare-function tilelang--project-root "tilelang-mode" (&optional file))
(declare-function tilelang--detect-server-module-root "tilelang-mode" ())
(declare-function tilelang--merge-pythonpath "tilelang-mode" (&rest paths))
(declare-function tilelang--resolve-python-path "tilelang-mode" (&optional configured))
(declare-function tilelang--resolve-executable "tilelang-mode" (command))
(declare-function tilelang--log "tilelang-lsp" (format-string &rest args))
(declare-function tilelang-lsp-merge-process-environment "tilelang-lsp" (overrides &optional base-env))
(declare-function gdb "gdb-mi" (command-line))
(declare-function gud-call "gud" (fmt &optional arg))

(defconst tilelang-debug-default-cuda-gdb "/usr/local/cuda/bin/cuda-gdb"
  "Fallback absolute path for `cuda-gdb' when not on PATH.")

;;;; Pure configuration helpers (mirrors src/cudaDebug.ts)

(defun tilelang-debug-resolve-dir (configured root)
  "Resolve CONFIGURED debug directory relative to ROOT.
Matches `resolveDebugDirectory' from `cudaDebug.ts': defaults to
`<ROOT>/.tlsp/debug' when CONFIGURED is empty or whitespace."
  (let ((dir (string-trim (or configured ""))))
    (cond
     ((string-empty-p dir)
      (expand-file-name ".tlsp/debug" root))
     ((file-name-absolute-p dir)
      (expand-file-name dir))
     (t
      (expand-file-name dir root)))))

(defun tilelang-debug--resolve-cuda-gdb (&optional configured)
  "Locate `cuda-gdb' using CONFIGURED path, PATH, or default CUDA path."
  (let ((cfg (string-trim (or configured tilelang-debug-cuda-gdb-path ""))))
    (cond
     ((not (string-empty-p cfg))
      (tilelang--resolve-executable cfg))
     ((executable-find "cuda-gdb"))
     ((file-executable-p tilelang-debug-default-cuda-gdb)
      tilelang-debug-default-cuda-gdb)
     (t "cuda-gdb"))))

(defun tilelang-debug-build-env (opts)
  "Build the debuggee environment alist from plist OPTS.
Recognized keys in OPTS: `:server-module-root', `:extra-env',
`:inherited-pythonpath', `:keep-cache', `:line-directives'."
  (let* ((extra-env (plist-get opts :extra-env))
         (server-root (plist-get opts :server-module-root))
         (inherited-pp (plist-get opts :inherited-pythonpath))
         (keep-cache (plist-get opts :keep-cache))
         (line-directives (if (plist-member opts :line-directives)
                              (plist-get opts :line-directives)
                            t))
         ;; `python -m tlsp.debug' would otherwise put the working directory
         ;; first on `sys.path', where a `tilelang/' source checkout shadows
         ;; the installed package.  The launcher adds the script directory
         ;; itself, as `python script.py' does.
         (env (list (cons "PYTHONSAFEPATH" "1")
                    (cons "PYTHONUNBUFFERED" "1"))))
    (unless keep-cache
      (push (cons "TILELANG_DISABLE_CACHE" "1") env))
    (when line-directives
      (push (cons "TILELANG_ENABLE_IR_SPAN" "1") env))
    (let* ((extra-pp (cdr (assoc "PYTHONPATH" extra-env)))
           (merged-pp (tilelang--merge-pythonpath server-root extra-pp inherited-pp)))
      (when merged-pp
        (push (cons "PYTHONPATH" merged-pp) env)))
    (setq env (nreverse env))
    (dolist (pair extra-env)
      (let ((name (car pair))
            (val (format "%s" (cdr pair))))
        (unless (string= name "PYTHONPATH")
          (let ((existing (assoc name env)))
            (if existing
                (setcdr existing val)
              (setq env (append env (list (cons name val)))))))))
    env))

(defun tilelang-debug-build-config (opts)
  "Build a CUDA debug launch configuration plist from plist OPTS.
Matches `buildCudaDebugConfiguration' from `cudaDebug.ts'.

Required keys: `:script-path', `:python-path', `:cwd', `:debug-dir'.
Optional keys: `:script-args', `:device-debug' (default t),
`:break-on-launch' (default t), `:line-directives' (default t),
`:keep-cache' (default nil), `:cuda-gdb-path', `:server-module-root',
`:inherited-pythonpath', `:extra-env'."
  (let* ((script-path (expand-file-name (plist-get opts :script-path)))
         (python-path (plist-get opts :python-path))
         (cwd (expand-file-name (plist-get opts :cwd)))
         (debug-dir (expand-file-name (plist-get opts :debug-dir)))
         (generated-dir (expand-file-name "generated" debug-dir))
         (script-args (plist-get opts :script-args))
         (device-debug (if (plist-member opts :device-debug)
                           (plist-get opts :device-debug)
                         t))
         (break-on-launch (if (plist-member opts :break-on-launch)
                              (plist-get opts :break-on-launch)
                            t))
         (line-directives (if (plist-member opts :line-directives)
                              (plist-get opts :line-directives)
                            t))
         (keep-cache (plist-get opts :keep-cache))
         (cuda-gdb-path (string-trim (or (plist-get opts :cuda-gdb-path) "")))
         (env (tilelang-debug-build-env
               (list :server-module-root (plist-get opts :server-module-root)
                     :extra-env (plist-get opts :extra-env)
                     :inherited-pythonpath (plist-get opts :inherited-pythonpath)
                     :keep-cache keep-cache
                     :line-directives line-directives)))
         (runner-args
          (append (list "-m" "tlsp.debug" "--debug-dir" debug-dir)
                  (unless device-debug (list "--no-device-debug"))
                  (unless line-directives (list "--no-line-directives"))
                  (when keep-cache (list "--keep-cache"))
                  (list "--" script-path)
                  script-args))
         (setup-commands
          (append (list "set breakpoint pending on")
                  (when break-on-launch
                    (list "set cuda break_on_launch application")))))
    (list :name (format "TileLang CUDA: %s" (file-name-nondirectory script-path))
          :program python-path
          :args runner-args
          :cwd cwd
          :debug-dir debug-dir
          :generated-dir generated-dir
          :environment env
          :break-on-launch break-on-launch
          :device-debug device-debug
          :line-directives line-directives
          :keep-cache keep-cache
          :cuda-gdb-path cuda-gdb-path
          :setup-commands setup-commands)))

(defun tilelang-debug-build-gdb-init (config &optional breakpoints)
  "Return the contents of a `cuda-gdb' init script for CONFIG.
BREAKPOINTS is an optional list of cons cells (FILE . LINE)."
  (let ((lines nil))
    (dolist (pair (plist-get config :environment))
      (push (format "set environment %s %s" (car pair) (cdr pair)) lines))
    (dolist (cmd (plist-get config :setup-commands))
      (push cmd lines))
    (dolist (bp breakpoints)
      (let ((file (expand-file-name (car bp))))
        (push (format (if (string-match-p "[[:space:]]" file)
                          "break \"%s\":%d"
                        "break %s:%d")
                      file (cdr bp))
              lines)))
    (concat (mapconcat #'identity (nreverse lines) "\n") "\n")))

(defun tilelang-debug-build-gdb-command (config init-file)
  "Build the `gdb' command line string for CONFIG and INIT-FILE.
The string is quoted the way `gud-common-init' splits it, with
`split-string-and-unquote'.  INIT-FILE is passed as `--command=FILE'
because GUD takes the first argument that does not start with a dash
for the program being debugged, which must be the Python interpreter."
  (let ((cuda-gdb (let ((cfg (plist-get config :cuda-gdb-path)))
                    (if (and cfg (not (string-empty-p cfg)))
                        cfg
                      (tilelang-debug--resolve-cuda-gdb)))))
    (combine-and-quote-strings
     (append (list cuda-gdb
                   "-i=mi"
                   (concat "--command=" init-file)
                   "--args"
                   (plist-get config :program))
             (plist-get config :args)))))

;;;; Generated source discovery (mirrors findGeneratedSources in cudaDebug.ts)

(defun tilelang-debug-find-generated-sources (generated-dir)
  "Recursively find `.c' and `.cu' files under GENERATED-DIR.
Returns a list of plists `(:name REL :path ABS :mtime TIME)' sorted by
modification time descending, then relative name ascending."
  (let ((root (expand-file-name generated-dir)))
    (if (not (file-directory-p root))
        nil
      (let ((sources nil))
        (cl-labels ((visit (dir)
                      (dolist (entry (directory-files dir t "\\`[^.]" t))
                        (let ((attrs (file-attributes entry 'string)))
                          (cond
                           ((eq (file-attribute-type attrs) t)
                            (visit entry))
                           ((and (null (file-attribute-type attrs))
                                 (string-match-p "\\.\\(c\\|cu\\)\\'" entry))
                            (let ((mtime (float-time
                                          (file-attribute-modification-time attrs)))
                                  (rel (file-relative-name entry root)))
                              (push (list :name rel :path entry :mtime mtime)
                                    sources))))))))
          (visit root))
        (sort sources
              (lambda (a b)
                (let ((ma (plist-get a :mtime))
                      (mb (plist-get b :mtime)))
                  (if (/= ma mb)
                      (> ma mb)
                    (string-lessp (plist-get a :name)
                                  (plist-get b :name))))))))))

;;;; Pre-flight checks

(defun tilelang-debug-preflight-check (config)
  "Run pre-flight checks for CUDA debugging CONFIG.
Returns non-nil on success, otherwise logs the reason and returns nil."
  (let* ((python (plist-get config :program))
         (cuda-gdb (let ((cfg (plist-get config :cuda-gdb-path)))
                     (if (and cfg (not (string-empty-p cfg)))
                         cfg
                       (tilelang-debug--resolve-cuda-gdb))))
         (env (plist-get config :environment))
         (line-directives (plist-get config :line-directives))
         (probe (if line-directives
                    (string-join
                     '("import tlsp"
                       "import tilelang"
                       "from tilelang.transform import PassConfigKey"
                       "assert hasattr(PassConfigKey, 'TL_EMIT_LINE_DIRECTIVES'), 'TileLang >= 0.1.15 with tl.emit_line_directives is required'")
                     "; ")
                  "import tlsp; import tilelang")))
    (cond
     ((not (eq system-type 'gnu/linux))
      (tilelang--log
       "CUDA debug pre-flight FAILED: requires Linux with an NVIDIA GPU.")
      nil)
     ((not (executable-find cuda-gdb))
      (tilelang--log
       "CUDA debug pre-flight FAILED: cuda-gdb not found (%s)." cuda-gdb)
      nil)
     (t
      ;; Probe from the debuggee's working directory: what Python finds
      ;; there is what the session will import.
      (let ((default-directory (file-name-as-directory (plist-get config :cwd)))
            (process-environment
             (tilelang-lsp-merge-process-environment env))
            (out-buf (generate-new-buffer " *tlsp-debug-preflight*")))
        (unwind-protect
            (let ((exit-code
                   (call-process python nil out-buf nil "-c" probe)))
              (if (eq exit-code 0)
                  (progn
                    (tilelang--log
                     "CUDA debug pre-flight check: tlsp, TileLang%s available."
                     (if line-directives ", and Python line mapping" ""))
                    t)
                (let ((detail (with-current-buffer out-buf
                                (string-trim (buffer-string)))))
                  (tilelang--log "CUDA debug pre-flight FAILED (exit %s): %s"
                                 exit-code
                                 (if (string-empty-p detail) "no output" detail))
                  nil)))
          (kill-buffer out-buf)))))))

(defun tilelang-debug--backend-library-loadable-p (config)
  "Return non-nil if `libcudadebugger.so.1' loads in CONFIG's environment.
`cuda-gdb' loads this NVIDIA driver library to control the GPU.  Without
it the script still runs, but never stops in device code."
  (let ((process-environment
         (tilelang-lsp-merge-process-environment
          (plist-get config :environment))))
    (eq 0 (ignore-errors
            (call-process (plist-get config :program) nil nil nil "-c"
                          "import ctypes; ctypes.CDLL('libcudadebugger.so.1')")))))

(defun tilelang-debug--end-running-session ()
  "Offer to end the debugger session that is still running, if any.
`cuda-gdb' stays at its prompt after the script exits, and GUD refuses
to debug the same program twice.  Signal a `user-error' if the user
keeps the session."
  (let ((process (and (bound-and-true-p gud-comint-buffer)
                      (buffer-live-p gud-comint-buffer)
                      (get-buffer-process gud-comint-buffer))))
    (when process
      (unless (y-or-n-p (format "End the debugger session in %s and start a new one? "
                                (buffer-name gud-comint-buffer)))
        (user-error "Kept the running debugger session"))
      ;; This runs the sentinel, which resets GUD before the new session.
      (delete-process process))))

;;;; Interactive commands

;;;###autoload
(defun tilelang-debug-kernel (&optional break-here)
  "Launch `cuda-gdb' (via `gdb-mi') to debug the current TileLang Python file.
When called with a prefix argument BREAK-HERE (e.g. `\\[universal-argument]'),
also add a pending breakpoint at the current line.  The script starts
right away when `tilelang-debug-auto-run' allows it."
  (interactive "P")
  (let ((script-path (buffer-file-name)))
    (unless (and script-path
                 (derived-mode-p 'python-base-mode 'python-mode))
      (user-error "Open a Python kernel file to start a TileLang CUDA debug session"))
    (tilelang-debug--end-running-session)
    (when (buffer-modified-p)
      (save-buffer))
    (let* ((root (tilelang--project-root script-path))
           (debug-dir (tilelang-debug-resolve-dir tilelang-debug-dir root))
           (python (tilelang--resolve-executable
                    (tilelang--resolve-python-path)))
           (cuda-gdb (tilelang-debug--resolve-cuda-gdb))
           (config (tilelang-debug-build-config
                    (list :script-path script-path
                          :python-path python
                          :cwd root
                          :debug-dir debug-dir
                          :script-args tilelang-debug-args
                          :device-debug tilelang-debug-device-debug
                          :break-on-launch tilelang-debug-break-on-launch
                          :line-directives tilelang-debug-line-directives
                          :keep-cache tilelang-debug-keep-cache
                          :cuda-gdb-path cuda-gdb
                          :server-module-root (tilelang--detect-server-module-root)
                          :inherited-pythonpath (getenv "PYTHONPATH")
                          :extra-env tilelang-debug-extra-env)))
           (breakpoints (when break-here
                          (list (cons script-path (line-number-at-pos))))))
      (unless (tilelang-debug-preflight-check config)
        (user-error
         "TileLang CUDA debug pre-flight check failed.  See %s for details"
         tilelang-lsp-output-buffer))
      (unless (tilelang-debug--backend-library-loadable-p config)
        (let ((warning
               (concat
                "libcudadebugger.so.1 (the CUDA debugger back-end of the NVIDIA"
                " driver) could not be loaded.  cuda-gdb will run the script but"
                " cannot stop in device code.  Install the library that matches"
                " your driver, or add its directory to LD_LIBRARY_PATH in"
                " `tilelang-debug-extra-env'.")))
          (tilelang--log "CUDA debug WARNING: %s" warning)
          (display-warning 'tilelang warning :warning)))
      (make-directory debug-dir t)
      (require 'gdb-mi)
      (let* ((source-buffer (current-buffer))
             (init-file (expand-file-name "tilelang.gdbinit" debug-dir))
             (init-contents (tilelang-debug-build-gdb-init config breakpoints))
             (command-line (tilelang-debug-build-gdb-command config init-file))
             (run (and tilelang-debug-auto-run
                       (or (plist-get config :break-on-launch) breakpoints)))
             (default-directory (file-name-as-directory (plist-get config :cwd)))
             (process-environment
              (tilelang-lsp-merge-process-environment
               (plist-get config :environment)))
             ;; GUD would `cd' to the directory of the debugged program,
             ;; which here is the Python interpreter.
             (gud-chdir-before-run nil)
             ;; CUDA targets do not support non-stop mode.
             (gdb-non-stop-setting nil))
        (with-temp-file init-file
          (insert init-contents))
        (tilelang--log
         "Starting CUDA debug session: %s\n  cwd: %s\n  generated: %s"
         command-line
         (plist-get config :cwd)
         (plist-get config :generated-dir))
        (gdb command-line)
        ;; Make GUD's breakpoint keys and fringe clicks work in the script
        ;; before the first stop in it; `gdb-reset' undoes this.
        (with-current-buffer source-buffer
          (setq-local gud-minor-mode 'gdbmi)
          (setq-local tool-bar-map gud-tool-bar-map))
        (if run
            (gud-call "-exec-run")
          (message "%s" (with-current-buffer source-buffer
                          (substitute-command-keys
                           "cuda-gdb is ready: set breakpoints with \\[gud-break], then start with \\[gud-go]"))))))))

;;;###autoload
(defun tilelang-open-generated-source ()
  "Open a generated `.c' or `.cu' source dumped by the last debug session."
  (interactive)
  (let* ((root (tilelang--project-root))
         (debug-dir (tilelang-debug-resolve-dir tilelang-debug-dir root))
         (generated-dir (expand-file-name "generated" debug-dir))
         (entries (tilelang-debug-find-generated-sources generated-dir)))
    (if (null entries)
        (message
         "TileLang: no generated source yet in %s.  Run `tilelang-debug-kernel' first."
         generated-dir)
      (let ((selected
             (if (= (length entries) 1)
                 (car entries)
               (let* ((candidates
                       (mapcar
                        (lambda (entry)
                          (cons (format "%s  (%s)"
                                        (plist-get entry :name)
                                        (format-time-string
                                         "%Y-%m-%d %H:%M:%S"
                                         (seconds-to-time
                                          (plist-get entry :mtime))))
                                entry))
                        entries))
                      (choice (completing-read
                               "Generated CUDA source: " candidates nil t)))
                 (cdr (assoc choice candidates))))))
        (when selected
          (find-file (plist-get selected :path)))))))

(provide 'tilelang-debug)
;;; tilelang-debug.el ends here
