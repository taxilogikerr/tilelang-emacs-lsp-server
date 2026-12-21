;;; tilelang-lsp.el --- LSP client integration for TileLang (tlsp) -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: TileLang Emacs contributors
;; Keywords: languages, python, lsp, tools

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

;; Manages the `tlsp' language server lifecycle, pre-flight checks,
;; environment composition, logging (`*TileLang LSP*'), and integration
;; with built-in `eglot' (including inlay hints) and `lsp-mode'.  Also
;; exposes `tilelang-analyze-once' for running `python -m tlsp.analyzer --once'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'json)
(require 'subr-x)

;; Forward declarations from tilelang-mode.el.
(defvar tilelang-python-path)
(defvar tilelang-enable-inlay-hints)
(defvar tilelang-server-args)
(defvar tilelang-server-env)
(defvar tilelang-lsp-client)
(declare-function tilelang--project-root "tilelang-mode" (&optional file))
(declare-function tilelang--detect-server-module-root "tilelang-mode" ())
(declare-function tilelang--merge-pythonpath "tilelang-mode" (&rest paths))
(declare-function tilelang--resolve-python-path "tilelang-mode" (&optional configured))

;; Forward declarations for the optional `lsp-mode' client.
(declare-function lsp "lsp-mode" (&optional arg))
(declare-function lsp-register-client "lsp-mode" (client))
(declare-function make-lsp-client "lsp-mode" (&rest args))
(declare-function lsp-stdio-connection "lsp-mode" (command &optional test-command))
(declare-function lsp-workspace-shutdown "lsp-mode" (workspace))
(declare-function lsp-workspaces "lsp-mode" ())
(declare-function lsp--workspace-server-id "lsp-mode" (workspace))
(declare-function lsp-inlay-hints-mode "lsp-mode" (&optional arg))

(defconst tilelang-lsp-output-buffer "*TileLang LSP*"
  "Name of the buffer used to log TileLang LSP messages.")

(defconst tilelang-lsp-cli-buffer "*TileLang Analyze*"
  "Name of the buffer used to show `tilelang-analyze-once' output.")

(defvar tilelang-lsp-output-max-size 500000
  "Size in characters at which the `*TileLang LSP*' buffer is trimmed.
`tlsp' logs every message it sends, so the buffer would otherwise grow
for as long as the server runs.")

;;;; Logging

(defun tilelang--lsp-output-buffer ()
  "Return the `*TileLang LSP*' buffer, creating it if needed."
  (or (get-buffer tilelang-lsp-output-buffer)
      (with-current-buffer (get-buffer-create tilelang-lsp-output-buffer)
        (buffer-disable-undo)
        (current-buffer))))

(defun tilelang--lsp-append-output (string)
  "Append STRING to the `*TileLang LSP*' buffer.
Drop the oldest half of the buffer once it is past
`tilelang-lsp-output-max-size'."
  (with-current-buffer (tilelang--lsp-output-buffer)
    (let ((inhibit-read-only t)
          (at-end (eobp)))
      (save-excursion
        (goto-char (point-max))
        (insert string)
        (when (> (buffer-size) tilelang-lsp-output-max-size)
          (goto-char (- (point-max) (/ tilelang-lsp-output-max-size 2)))
          (forward-line 1)
          (delete-region (point-min) (point))))
      (when at-end
        (goto-char (point-max))))))

(defun tilelang--log (format-string &rest args)
  "Append a timestamped log line formatted with FORMAT-STRING and ARGS."
  (tilelang--lsp-append-output
   (format "[%s] %s\n"
           (format-time-string "%H:%M:%S")
           (apply #'format format-string args))))

;;;###autoload
(defun tilelang-show-output ()
  "Display the `*TileLang LSP*' output buffer."
  (interactive)
  (display-buffer (tilelang--lsp-output-buffer)))

;;;; Environment & command construction

(defun tilelang-lsp-build-env (&optional server-env module-root inherited-pythonpath)
  "Build an alist of environment overrides for running `tlsp'.
SERVER-ENV defaults to `tilelang-server-env'.  MODULE-ROOT defaults to
`(tilelang--detect-server-module-root)'.  INHERITED-PYTHONPATH defaults
to `(getenv \"PYTHONPATH\")'."
  (let* ((env-alist (or server-env tilelang-server-env))
         (root (or module-root (tilelang--detect-server-module-root)))
         (extra-pp (cdr (assoc "PYTHONPATH" env-alist)))
         (inherited (or inherited-pythonpath (getenv "PYTHONPATH")))
         (merged-pp (tilelang--merge-pythonpath root extra-pp inherited))
         (result nil))
    (dolist (pair env-alist)
      (unless (string= (car pair) "PYTHONPATH")
        (push (cons (car pair) (format "%s" (cdr pair))) result)))
    (when merged-pp
      (push (cons "PYTHONPATH" merged-pp) result))
    (nreverse result)))

(defun tilelang-lsp-merge-process-environment (overrides &optional base-env)
  "Return a `process-environment' list with OVERRIDES applied over BASE-ENV.
OVERRIDES is an alist of (NAME . VALUE) string pairs."
  (let ((env (copy-sequence (or base-env process-environment))))
    (dolist (pair overrides)
      (let ((prefix (concat (car pair) "=")))
        (setq env (cl-remove-if (lambda (s) (string-prefix-p prefix s)) env))
        (push (concat prefix (cdr pair)) env)))
    env))

(defun tilelang-lsp-build-command (&optional python extra-args)
  "Return the command list to start the `tlsp' LSP server.
PYTHON defaults to `(tilelang--resolve-python-path)'.  EXTRA-ARGS
defaults to `tilelang-server-args'."
  (let ((py (or python (tilelang--resolve-python-path)))
        (args (if extra-args extra-args tilelang-server-args)))
    (append (list py "-m" "tlsp") args)))

(defun tilelang-lsp-preflight-check (&optional python env-overrides)
  "Verify that PYTHON can import `tlsp' with ENV-OVERRIDES.
Return non-nil on success; otherwise log details and return nil."
  (let* ((py (or python (tilelang--resolve-python-path)))
         (overrides (or env-overrides (tilelang-lsp-build-env)))
         (process-environment (tilelang-lsp-merge-process-environment overrides))
         (out-buf (generate-new-buffer " *tlsp-preflight*")))
    (unwind-protect
        (let ((exit-code
               (call-process py nil out-buf nil
                             "-c" "import tlsp; print('OK')")))
          (if (eq exit-code 0)
              (progn
                (tilelang--log "Pre-flight check: tlsp module found using %s." py)
                t)
            (let ((detail (with-current-buffer out-buf
                            (string-trim (buffer-string)))))
              (tilelang--log "Pre-flight check FAILED (exit %s): %s"
                             exit-code
                             (if (string-empty-p detail) "no output" detail))
              (tilelang--log
               "Install tlsp with: %s -m pip install -e <path-to-tilelang-vscode-edition>"
               py)
              nil)))
      (kill-buffer out-buf))))

;;;; Eglot backend

(defclass tilelang-eglot-server (eglot-lsp-server) ()
  :documentation "Eglot connection to the TileLang `tlsp' language server.")

(cl-defmethod eglot-client-capabilities ((_server tilelang-eglot-server))
  "Also advertise support for `workspace/inlayHint/refresh'."
  (let* ((capabilities (copy-sequence (cl-call-next-method)))
         (workspace (copy-sequence (plist-get capabilities :workspace))))
    (plist-put capabilities :workspace
               (plist-put workspace :inlayHint '(:refreshSupport t)))))

(defun tilelang--eglot-refresh-hints ()
  "Request the inlay hints of the whole current buffer again."
  (if (fboundp 'eglot--update-hints-1)
      (save-restriction
        (widen)
        (eglot--update-hints-1 (point-min) (point-max)))
    (jit-lock-refontify)))

(cl-defmethod eglot-handle-request
  ((server tilelang-eglot-server) (_method (eql workspace/inlayHint/refresh)))
  "Repaint the inlay hints of the buffers managed by SERVER.
`tlsp' asks for this when a background analysis completes.  Eglot has
no handler for the request, so the hints of the quick static analysis
would stay on screen until the next edit."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (bound-and-true-p eglot-inlay-hints-mode)
                 (eq (eglot-current-server) server))
        (tilelang--eglot-refresh-hints))))
  nil)

(defun tilelang--eglot-tlsp-server ()
  "Return the live `tlsp' Eglot server of the current buffer, or nil."
  (let ((server (eglot-current-server)))
    (and server
         (tilelang-eglot-server-p server)
         (jsonrpc-running-p server)
         server)))

(defun tilelang--eglot-make-server-contact (command env-overrides root)
  "Build an Eglot initarg plist for `tlsp'.
Returns `(:process FN)' launching COMMAND with ENV-OVERRIDES and ROOT,
preserved across `eglot-reconnect'."
  (list
   :process
   (lambda (_conn)
     (let ((default-directory (or root default-directory))
           (process-environment
            (tilelang-lsp-merge-process-environment env-overrides)))
       (make-process
        :name "EGLOT (tlsp)"
        :command command
        :coding 'utf-8-emacs-unix
        :connection-type 'pipe
        :stderr (make-pipe-process
                 :name "tlsp stderr"
                 :noquery t
                 :filter (lambda (_process string)
                           (tilelang--lsp-append-output string))
                 :sentinel #'ignore)
        :noquery t)))))

(defun tilelang--apply-eglot-inlay-hints ()
  "Apply `tilelang-enable-inlay-hints' if `tlsp' manages the current buffer."
  (when (and (bound-and-true-p tilelang-mode)
             (eglot-managed-p)
             (tilelang--eglot-tlsp-server))
    (eglot-inlay-hints-mode (if tilelang-enable-inlay-hints 1 -1))))

(add-hook 'eglot-managed-mode-hook #'tilelang--apply-eglot-inlay-hints)

(defun tilelang--start-eglot (command env-overrides root)
  "Start Eglot connected to `tlsp' using COMMAND, ENV-OVERRIDES, and ROOT.
One server manages every Python buffer of the project."
  (let ((other (eglot-current-server)))
    ;; Eglot runs a single server per buffer.
    (when other
      (unless (or (tilelang-eglot-server-p other)
                  (y-or-n-p "Replace this buffer's Eglot server with tlsp? "))
        (user-error "TileLang LSP: start aborted"))
      (ignore-errors (eglot-shutdown other))))
  (let* ((project (or (ignore-errors (project-current nil root))
                      (cons 'transient root)))
         (contact (tilelang--eglot-make-server-contact command env-overrides root))
         (modes (delete-dups (list major-mode 'python-mode 'python-ts-mode))))
    (tilelang--log "Starting Eglot: %s (cwd: %s)"
                   (string-join command " ") root)
    (eglot modes project 'tilelang-eglot-server contact
           (mapcar (lambda (_mode) "python") modes))
    (tilelang--apply-eglot-inlay-hints)))

;;;; lsp-mode backend (lazy registration)

(defun tilelang--register-lsp-mode-client ()
  "Register the `tilelang-lsp' add-on client with `lsp-mode'."
  (when (fboundp 'lsp-register-client)
    (lsp-register-client
     (make-lsp-client
      :new-connection
      (lsp-stdio-connection (lambda () (tilelang-lsp-build-command)))
      :environment-fn (lambda () (tilelang-lsp-build-env))
      :activation-fn (lambda (_filename _mode)
                       (bound-and-true-p tilelang-mode))
      :add-on? t
      :priority -1
      :server-id 'tilelang-lsp))))

;; An error here would abort the loading of `lsp-mode' itself, for every
;; language that uses it.
(with-eval-after-load 'lsp-mode
  (with-demoted-errors "TileLang: cannot register the lsp-mode client: %S"
    (tilelang--register-lsp-mode-client)))

(defun tilelang--lsp-mode-workspaces ()
  "Return the `lsp-mode' workspaces of the current buffer that run `tlsp'."
  (when (and (featurep 'lsp-mode) (fboundp 'lsp--workspace-server-id))
    (cl-remove-if-not
     (lambda (workspace)
       (eq (lsp--workspace-server-id workspace) 'tilelang-lsp))
     (lsp-workspaces))))

(defun tilelang--start-lsp-mode ()
  "Start `lsp-mode' with `tilelang-lsp' registered."
  (require 'lsp-mode)
  (tilelang--register-lsp-mode-client)
  (tilelang--log "Starting lsp-mode client `tilelang-lsp'.")
  (lsp)
  (when (fboundp 'lsp-inlay-hints-mode)
    (lsp-inlay-hints-mode (if tilelang-enable-inlay-hints 1 -1))))

;;;; Client selection & interactive commands

(defun tilelang--choose-lsp-client ()
  "Return the LSP client symbol to use: `eglot', `lsp-mode', or nil."
  (pcase tilelang-lsp-client
    ('none nil)
    ('eglot 'eglot)
    ('lsp-mode (if (locate-library "lsp-mode")
                   'lsp-mode
                 (tilelang--log "lsp-mode not found; falling back to eglot.")
                 'eglot))
    (_ (if (and (bound-and-true-p lsp-mode)
                (locate-library "lsp-mode"))
           'lsp-mode
         'eglot))))

;;;###autoload
(defun tilelang-lsp-start ()
  "Start the TileLang LSP server (`tlsp') for the current buffer.
With Eglot, the `tlsp' server already running for the buffer's project
is reused instead of starting another one."
  (interactive)
  (let ((client (tilelang--choose-lsp-client)))
    (cond
     ((not client)
      (message "TileLang LSP is disabled (`tilelang-lsp-client' is nil/none)."))
     ((and (eq client 'eglot) (tilelang--eglot-tlsp-server))
      (tilelang--apply-eglot-inlay-hints)
      (message "TileLang LSP server is already running for this project."))
     (t
      (let* ((python (tilelang--resolve-python-path))
             (env-overrides (tilelang-lsp-build-env))
             (command (tilelang-lsp-build-command python))
             (root (tilelang--project-root)))
        (tilelang--log "Python: %s" python)
        (tilelang--log "Server command: %s" (string-join command " "))
        (if (not (tilelang-lsp-preflight-check python env-overrides))
            (user-error
             "TileLang LSP: cannot import `tlsp'.  See %s for details"
             tilelang-lsp-output-buffer)
          (pcase client
            ('eglot (tilelang--start-eglot command env-overrides root))
            ('lsp-mode (tilelang--start-lsp-mode)))
          (message "TileLang LSP server started (%s)." client)))))))

(defun tilelang-lsp-ensure ()
  "Start `tlsp' for the current buffer unless a server already serves it.
For use in hooks: a failure is reported in the echo area, not signaled.
With Eglot, a buffer that another language server manages is left alone."
  (when buffer-file-name
    (condition-case err
        (unless (and (eq (tilelang--choose-lsp-client) 'eglot)
                     (eglot-current-server))
          (tilelang-lsp-start))
      (error (message "TileLang LSP: %s" (error-message-string err))))))

;;;###autoload
(defun tilelang-stop-server ()
  "Stop the active TileLang LSP server for the current buffer."
  (interactive)
  (let ((server (tilelang--eglot-tlsp-server))
        (workspaces (tilelang--lsp-mode-workspaces)))
    (cond
     (server
      (eglot-shutdown server)
      (tilelang--log "Stopped Eglot TileLang LSP server.")
      (message "TileLang LSP server stopped."))
     (workspaces
      (mapc #'lsp-workspace-shutdown workspaces)
      (tilelang--log "Stopped lsp-mode TileLang LSP workspace(s).")
      (message "TileLang LSP server stopped."))
     (t
      (message "No active TileLang LSP server for this buffer.")))))

;;;###autoload
(defun tilelang-restart-server ()
  "Restart the TileLang LSP server for the current buffer."
  (interactive)
  (tilelang--log "Restarting TileLang LSP server...")
  (tilelang-stop-server)
  (tilelang-lsp-start)
  (message "TileLang LSP server restarted."))

;;;; Direct CLI analyzer (`python -m tlsp.analyzer --once')

;;;###autoload
(defun tilelang-analyze-once (&optional file target)
  "Run `python -m tlsp.analyzer --once' on FILE and display the result.
When called interactively, analyze the current buffer's file.  With a
prefix argument, prompt for TARGET (e.g. \"cuda\", \"c\", \"llvm\")."
  (interactive
   (list (or (buffer-file-name)
             (read-file-name "TileLang Python file: "))
         (when current-prefix-arg
           (completing-read "Analysis target: "
                            '("cuda" "c" "llvm" "metal" "webgpu")
                            nil nil))))
  (when (and (buffer-file-name)
             (buffer-modified-p)
             (equal (expand-file-name file)
                    (expand-file-name (buffer-file-name))))
    (save-buffer))
  (let* ((python (tilelang--resolve-python-path))
         (env-overrides (tilelang-lsp-build-env))
         (process-environment
          (tilelang-lsp-merge-process-environment env-overrides))
         (args (append (list "-m" "tlsp.analyzer" "--once"
                             (expand-file-name file))
                       (when (and target (not (string-empty-p target)))
                         (list "--target" target))))
         (buf (get-buffer-create tilelang-lsp-cli-buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (let ((exit-code (apply #'call-process python nil buf nil args)))
          (goto-char (point-min))
          (if (not (eq exit-code 0))
              (message "TileLang analyzer exited with status %s (see %s)."
                       exit-code tilelang-lsp-cli-buffer)
            (when (fboundp 'json-pretty-print-buffer)
              (ignore-errors (json-pretty-print-buffer)))
            (goto-char (point-min))
            (when (fboundp 'json-mode)
              (json-mode))
            (message "TileLang analysis complete.")))))
    (display-buffer buf)))

(provide 'tilelang-lsp)
;;; tilelang-lsp.el ends here
