;;; acp-agent-shell.el --- Agent Shell integration for ACP Collection -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; URL: https://github.com/Jamie-Cui/acp-collection.el
;; Keywords: tools, processes
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Agent Shell registration for agents in ACP Collection.  Use an
;; `acp-agent-shell-start-*' command to start a conversation.  Agent Shell
;; and the selected agent's process are started on demand.
;;
;; The compatibility block below isolates Agent Shell's private startup API:
;; current releases probe client factories repeatedly and require a command
;; even for an already running in-process client.  The adapter retains its
;; nil command so acp.el cannot accidentally restart a raw Codex process.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'acp)

(defvar agent-shell-agent-configs)
(defvar agent-shell--state)
(defvar agent-shell-path-resolver-function)
(defvar codex-acp-program)
(defvar dsh-acp-command)
(defvar-local acp-agent-shell--tramp-command nil
  "Command for the local agent in this TRAMP conversation.")

(declare-function codex-acp-make-client "codex-acp" (&optional buffer scope))
(declare-function codex-acp--parse-command "codex-acp" (text))
(declare-function claude-acp-use-tramp "claude-acp" (client))
(declare-function dsh-acp-use-tramp "dsh-acp" (client))
(declare-function pi-acp-use-tramp "pi-acp" (client))
(declare-function agy-acp--make-client "agy-acp" (buffer make-client))
(declare-function agy-acp-use-tramp "agy-acp" (client))
(declare-function agent-shell--make-acp-client "agent-shell" (&rest arguments))
(declare-function agent-shell-make-agent-config "agent-shell" (&rest arguments))
(declare-function agent-shell-start "agent-shell" (&rest arguments))
(declare-function agent-shell-anthropic-make-claude-code-config "agent-shell-anthropic" ())
(declare-function agent-shell-pi-make-agent-config "agent-shell-pi" ())

(defvar-local acp-agent-shell--codex-client nil
  "Client owned by this Agent Shell buffer.")

(defvar acp-agent-shell--codex-starting nil
  "Non-nil while starting this integration through Agent Shell.")

(defvar acp-agent-shell--codex-starting-clients nil
  "Clients created during the current startup, for failure cleanup.")

(defvar acp-agent-shell--codex-config-source nil
  "Original callable Agent Shell configuration source.")

(defun acp-agent-shell--codex-live-p (client)
  "Return non-nil when CLIENT has a live process."
  (let ((process (map-elt client :process)))
    (and (processp process) (process-live-p process))))

(defun acp-agent-shell--codex-shutdown ()
  "Release this buffer's retained client."
  (when acp-agent-shell--codex-client
    (let ((client acp-agent-shell--codex-client))
      (setq acp-agent-shell--codex-client nil)
      (acp-shutdown :client client))))

(defun acp-agent-shell--codex-make-client (buffer)
  "Return BUFFER's retained client, creating it when needed.
Repeated startup probes reuse the same process.  A shut-down client is
replaced on restart.  Preserve complete TRAMP names in ACP requests."
  (require 'codex-acp)
  (with-current-buffer buffer
    (setq-local agent-shell-path-resolver-function #'identity)
    (unless (acp-agent-shell--codex-live-p acp-agent-shell--codex-client)
      (acp-agent-shell--codex-shutdown)
      (setq acp-agent-shell--codex-client (codex-acp-make-client buffer))
      (add-hook 'kill-buffer-hook #'acp-agent-shell--codex-shutdown nil t)
      (when acp-agent-shell--codex-starting
        (push acp-agent-shell--codex-client
              acp-agent-shell--codex-starting-clients)))
    acp-agent-shell--codex-client))

;;;###autoload
(defun acp-agent-shell-codex-config ()
  "Return an Agent Shell configuration for the Emacs Codex adapter.
Enable `acp-agent-shell-codex-mode' before starting this configuration."
  (require 'agent-shell)
  (agent-shell-make-agent-config
   :identifier 'codex-emacs
   :mode-line-name "Codex Emacs"
   :buffer-name "Codex Emacs"
   :shell-prompt "Codex> "
   :shell-prompt-regexp "Codex> "
   :needs-authentication nil
   :client-maker #'acp-agent-shell--codex-make-client
   :install-instructions "Install Codex CLI 0.162.1 or newer and run codex login locally."))

(defun acp-agent-shell--codex-configs ()
  "Add the Emacs adapter to the original callable configuration source."
  (cons #'acp-agent-shell-codex-config
        (remq #'acp-agent-shell-codex-config
              (funcall acp-agent-shell--codex-config-source))))

;;;; Compatibility with Agent Shell's external-process startup checks

(defun acp-agent-shell--codex-start (function &rest arguments)
  "Call Agent Shell startup FUNCTION with ARGUMENTS for this adapter.
Only bypass the nil-command executable check for this buffer's live
client.  Other agents and executable lookups keep their original behavior.
Release newly created clients if startup exits with an error or quit."
  (if (not (eq (map-elt (plist-get arguments :config) :identifier)
               'codex-emacs))
      (apply function arguments)
    (let ((acp-agent-shell--codex-starting t)
          (acp-agent-shell--codex-starting-clients nil)
          (find-executable (symbol-function 'executable-find))
          completed)
      (unwind-protect
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (command &optional remote)
                       (if (and (null command)
                                (acp-agent-shell--codex-live-p
                                 acp-agent-shell--codex-client))
                           codex-acp-program
                         (funcall find-executable command remote)))))
            (prog1 (apply function arguments)
              (setq completed t)))
        (unless completed
          (dolist (client acp-agent-shell--codex-starting-clients)
            ;; Cleanup must not replace the startup error or quit.
            (condition-case err
                (acp-shutdown :client client)
              (error (display-warning 'codex-acp
                                      (error-message-string err))))))))))

(defun acp-agent-shell--codex-prompt-content (original prompt)
  "Preserve a Codex /rename title in PROMPT before ORIGINAL expands mentions."
  (if (and (map-nested-elt agent-shell--state '(:client :codex-acp-state))
           (equal (car (codex-acp--parse-command prompt)) "rename"))
      `(((type . "text") (text . ,(substring-no-properties prompt))))
    (funcall original prompt)))

(define-obsolete-variable-alias 'codex-acp-agent-shell-mode
  'acp-agent-shell-codex-mode "0.1.0")

;;;###autoload
(define-minor-mode acp-agent-shell-codex-mode
  "Register the Codex Emacs agent and enable startup compatibility.
This global mode does not change the preferred agent or start Codex.
Disabling it removes registration and advice; running clients remain owned
by their conversation buffers until Agent Shell or buffer cleanup closes them."
  :global t
  :group 'codex-acp
  (if acp-agent-shell-codex-mode
      (progn
        (unless (require 'agent-shell nil t)
          (setq acp-agent-shell-codex-mode nil)
          (user-error "Install agent-shell before enabling this integration"))
        (unless (fboundp 'agent-shell--start)
          (setq acp-agent-shell-codex-mode nil)
          (user-error "This agent-shell version has no supported startup entry"))
        (if (functionp agent-shell-agent-configs)
            (unless (eq agent-shell-agent-configs
                        #'acp-agent-shell--codex-configs)
              (setq acp-agent-shell--codex-config-source
                    agent-shell-agent-configs
                    agent-shell-agent-configs
                    #'acp-agent-shell--codex-configs))
          (add-to-list 'agent-shell-agent-configs
                       #'acp-agent-shell-codex-config))
        (advice-add 'agent-shell--start :around
                    #'acp-agent-shell--codex-start)
        (when (fboundp 'agent-shell--prompt-content-blocks)
          (advice-add 'agent-shell--prompt-content-blocks :around
                      #'acp-agent-shell--codex-prompt-content)))
    (if (and (boundp 'agent-shell-agent-configs)
             (eq agent-shell-agent-configs #'acp-agent-shell--codex-configs))
        (setq agent-shell-agent-configs acp-agent-shell--codex-config-source)
      (when (and (boundp 'agent-shell-agent-configs)
                 (listp agent-shell-agent-configs))
        (setq agent-shell-agent-configs
              (remq #'acp-agent-shell-codex-config
                    agent-shell-agent-configs))))
    (setq acp-agent-shell--codex-config-source nil)
    (advice-remove 'agent-shell--start #'acp-agent-shell--codex-start)
    (advice-remove 'agent-shell--prompt-content-blocks #'acp-agent-shell--codex-prompt-content)))

;;;###autoload
(defun acp-agent-shell-start-codex ()
  "Start an Agent Shell conversation using local Codex and Emacs tools."
  (interactive)
  (acp-agent-shell-codex-mode 1)
  (agent-shell-start :config (acp-agent-shell-codex-config)))

(defun acp-agent-shell-unload-function ()
  "Release clients and remove startup compatibility before unloading."
  (acp-agent-shell-codex-mode -1)
  (advice-remove 'agent-shell--start #'acp-agent-shell--tramp-start)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (local-variable-p 'acp-agent-shell--codex-client)
        (acp-agent-shell--codex-shutdown)
        (remove-hook 'kill-buffer-hook
                     #'acp-agent-shell--codex-shutdown t))))
  nil)

;;;; TRAMP workspace adapters for external agents

(defun acp-agent-shell--tramp-start (original &rest args)
  "Validate external TRAMP agents locally during ORIGINAL startup with ARGS."
  (if (not (map-elt (plist-get args :config) :acp-tramp))
      (apply original args)
    (let ((lookup (symbol-function 'executable-find)))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (command &optional remote)
                   (if (and command remote (equal command acp-agent-shell--tramp-command)
                            (file-remote-p default-directory))
                       (let ((default-directory temporary-file-directory))
                         (funcall lookup command))
                     (funcall lookup command remote)))))
        (apply original args)))))

(defun acp-agent-shell--with-tramp (config use-tramp)
  "Enable USE-TRAMP for the remote projects opened with CONFIG."
  (let ((make-client (map-elt config :client-maker)))
    (push (cons :acp-tramp t) config)
    (map-put!
     config :client-maker
     (lambda (buffer)
       (let ((client (funcall make-client buffer)))
         (if (file-remote-p (buffer-local-value 'default-directory buffer))
             (with-current-buffer buffer
               (setq-local agent-shell-path-resolver-function #'identity)
               (setq-local acp-agent-shell--tramp-command (map-elt client :command))
               (funcall use-tramp client))
           client)))))
  (unless (advice-member-p #'acp-agent-shell--tramp-start 'agent-shell--start)
    (advice-add 'agent-shell--start :around #'acp-agent-shell--tramp-start))
  config)

;;;; DeepSeek Harness

;;;###autoload
(defun acp-agent-shell-dsh-config ()
  "Return an Agent Shell configuration for local DSH."
  (require 'dsh-acp)
  (require 'agent-shell)
  (acp-agent-shell--with-tramp
   (agent-shell-make-agent-config
    :identifier 'dsh
    :mode-line-name "DSH"
    :buffer-name "DSH"
    :shell-prompt "DSH> "
    :shell-prompt-regexp "DSH> "
    :client-maker
    (lambda (buffer)
      (with-current-buffer buffer
        (agent-shell--make-acp-client :context-buffer buffer
                                      :command (car dsh-acp-command)
                                      :command-params (cdr dsh-acp-command))))
    :install-instructions "Install @deepseek-ai/dsh and configure its ACP profile.")
   #'dsh-acp-use-tramp))

;;;###autoload
(defun acp-agent-shell-start-dsh ()
  "Start a DSH conversation in Agent Shell."
  (interactive)
  (let ((config (acp-agent-shell-dsh-config)))
    (agent-shell-start :config config)))

;;;###autoload
(defun acp-agent-shell-claude-config ()
  "Return the Claude Code configuration with TRAMP workspace support."
  (require 'claude-acp)
  (require 'agent-shell)
  (require 'agent-shell-anthropic)
  (let ((config (agent-shell-anthropic-make-claude-code-config)))
    (map-put! config :identifier 'claude-code-tramp)
    (map-put! config :mode-line-name "Claude TRAMP")
    (map-put! config :buffer-name "Claude TRAMP")
    (acp-agent-shell--with-tramp config #'claude-acp-use-tramp)))

;;;###autoload
(defun acp-agent-shell-start-claude ()
  "Start a Claude conversation using Agent Shell."
  (interactive)
  (let ((config (acp-agent-shell-claude-config)))
    (agent-shell-start :config config)))

;;;###autoload
(defun acp-agent-shell-pi-config ()
  "Return the Pi configuration with TRAMP workspace support."
  (require 'pi-acp)
  (require 'agent-shell)
  (require 'agent-shell-pi)
  (let ((config (agent-shell-pi-make-agent-config)))
    (map-put! config :identifier 'pi-tramp)
    (map-put! config :mode-line-name "Pi TRAMP")
    (map-put! config :buffer-name "Pi TRAMP")
    (acp-agent-shell--with-tramp config #'pi-acp-use-tramp)))

;;;###autoload
(defun acp-agent-shell-start-pi ()
  "Start a Pi conversation using Agent Shell."
  (interactive)
  (let ((config (acp-agent-shell-pi-config)))
    (agent-shell-start :config config)))

;;;; Antigravity CLI

;;;###autoload
(defun acp-agent-shell-agy-config ()
  "Return an Agent Shell configuration for Antigravity CLI."
  (require 'agy-acp)
  (require 'agent-shell)
  (acp-agent-shell--with-tramp
   (agent-shell-make-agent-config
    :identifier 'agy
    :mode-line-name "Antigravity CLI"
    :buffer-name "Antigravity CLI"
    :shell-prompt "Antigravity> "
    :shell-prompt-regexp "Antigravity> "
    :client-maker
    (lambda (buffer)
      (agy-acp--make-client buffer #'agent-shell--make-acp-client))
    :install-instructions "Install Antigravity CLI (agy) and run agy acp --login.")
   #'agy-acp-use-tramp))

;;;###autoload
(defun acp-agent-shell-start-agy ()
  "Start an Antigravity CLI conversation in Agent Shell."
  (interactive)
  (let ((config (acp-agent-shell-agy-config)))
    (agent-shell-start :config config)))

(define-obsolete-function-alias 'codex-acp-agent-shell-make-config
  #'acp-agent-shell-codex-config "0.1.0")
(define-obsolete-function-alias 'codex-acp-agent-shell-start
  #'acp-agent-shell-start-codex "0.1.0")
(define-obsolete-function-alias 'codex-acp-agent-shell-mode
  #'acp-agent-shell-codex-mode "0.1.0")
(define-obsolete-function-alias 'codex-acp-agent-shell-unload-function
  #'acp-agent-shell-unload-function "0.1.0")
(define-obsolete-function-alias 'dsh-acp-agent-shell-make-config
  #'acp-agent-shell-dsh-config "0.1.0")
(define-obsolete-function-alias 'dsh-acp-agent-shell-start
  #'acp-agent-shell-start-dsh "0.1.0")

(provide 'acp-agent-shell)
;;; acp-agent-shell.el ends here
