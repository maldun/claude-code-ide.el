;;; claude-code-ide-history.el --- Readable conversation history for Claude Code sessions -*- lexical-binding: t; -*-

;; Author: Yoav Orot
;; Keywords: ai, claude, tools

;; This file is part of claude-code-ide.el.

;;; Commentary:

;; A terminal emulator only keeps what the CLI paints on screen, and
;; the Claude Code TUI repaints in place (or uses the alternate screen),
;; so the terminal buffer's scrollback does not hold the conversation.
;; The CLI does however write a complete transcript of every session to
;; disk.  This file renders that transcript into a read-only "log
;; buffer" so the whole history can be scrolled and searched with normal
;; Emacs commands.  `claude-code-ide-toggle-history' switches between
;; that buffer and the live terminal buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup claude-code-ide-history nil
  "Readable history buffer for Claude Code sessions."
  :group 'claude-code-ide
  :prefix "claude-code-ide-history-")

(defcustom claude-code-ide-history-max-tool-output 2000
  "Maximum number of characters of a tool result shown in the history.
Longer results are cut and marked.  Nil means never truncate."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'claude-code-ide-history)

(defcustom claude-code-ide-history-show-thinking nil
  "Whether the history buffer includes the model's thinking blocks."
  :type 'boolean
  :group 'claude-code-ide-history)

(defcustom claude-code-ide-history-config-directory nil
  "Directory holding the CLI's data (the one containing `projects').
Nil means use the CLAUDE_CONFIG_DIR environment variable, falling
back to ~/.claude."
  :type '(choice (const :tag "Automatic" nil) directory)
  :group 'claude-code-ide-history)

;;; Locating the transcript

(defun claude-code-ide-history--generate-id ()
  "Return a random version-4 UUID string for a new CLI session."
  (let ((hex (apply #'concat
                    (cl-loop repeat 32
                             collect (format "%x" (random 16))))))
    (format "%s-%s-4%s-%x%s-%s"
            (substring hex 0 8) (substring hex 8 12)
            (substring hex 13 16)
            (+ 8 (random 4)) (substring hex 17 20)
            (substring hex 20 32))))

(defun claude-code-ide-history--projects-directory (project-dir)
  "Return the directory where the CLI stores transcripts of PROJECT-DIR."
  (let* ((config (or claude-code-ide-history-config-directory
                     (getenv "CLAUDE_CONFIG_DIR")
                     "~/.claude"))
         (path (directory-file-name (expand-file-name project-dir))))
    (expand-file-name
     (replace-regexp-in-string "[^[:alnum:]]" "-" path)
     (expand-file-name "projects" config))))

(defun claude-code-ide-history-transcript-file (project-dir &optional id)
  "Return the transcript file for the session ID in PROJECT-DIR, or nil.
Without ID, or when its file does not exist yet, fall back to the most
recently modified transcript of the project."
  (let* ((dir (claude-code-ide-history--projects-directory project-dir))
         (exact (and id (expand-file-name (concat id ".jsonl") dir))))
    (cond
     ((and exact (file-exists-p exact)) exact)
     ((file-directory-p dir)
      (car (sort (directory-files dir t "\\.jsonl\\'")
                 (lambda (a b)
                   (time-less-p (file-attribute-modification-time
                                 (file-attributes b))
                                (file-attribute-modification-time
                                 (file-attributes a))))))))))

;;; Rendering

(defun claude-code-ide-history--truncate (text)
  "Cut TEXT to `claude-code-ide-history-max-tool-output' characters."
  (if (and claude-code-ide-history-max-tool-output
           (> (length text) claude-code-ide-history-max-tool-output))
      (format "%s\n[... %d more characters]"
              (substring text 0 claude-code-ide-history-max-tool-output)
              (- (length text) claude-code-ide-history-max-tool-output))
    text))

(defun claude-code-ide-history--tool-result-text (content)
  "Return the text of a tool result CONTENT (string or list of blocks)."
  (if (stringp content)
      content
    (mapconcat (lambda (block)
                 (if (equal (alist-get 'type block) "text")
                     (or (alist-get 'text block) "")
                   (format "[%s]" (or (alist-get 'type block) "?"))))
               (if (listp content) content nil)
               "\n")))

(defun claude-code-ide-history--render-block (block)
  "Return the text for one content BLOCK, or nil to omit it."
  (if (stringp block)
      block
    (pcase (alist-get 'type block)
      ("text" (alist-get 'text block))
      ("thinking"
       (when claude-code-ide-history-show-thinking
         (format "(thinking)\n%s" (alist-get 'thinking block))))
      ("tool_use"
       (format "[tool: %s] %s" (alist-get 'name block)
               (claude-code-ide-history--truncate
                (json-serialize (or (alist-get 'input block) (make-hash-table))
                                :null-object nil :false-object :false))))
      ("tool_result"
       (format "[result]\n%s"
               (claude-code-ide-history--truncate
                (claude-code-ide-history--tool-result-text
                 (alist-get 'content block)))))
      ("image" "[image]")
      (_ nil))))

(defun claude-code-ide-history--render-entry (entry)
  "Return the history text for one transcript ENTRY alist, or nil."
  (let* ((type (alist-get 'type entry))
         (message (alist-get 'message entry))
         (content (and message (alist-get 'content message)))
         (role (cond ((equal type "user") "You")
                     ((equal type "assistant") "Claude"))))
    (when (and role content (not (eq (alist-get 'isMeta entry) t)))
      (let* ((blocks (if (stringp content) (list content) (append content nil)))
             (parts (delq nil (mapcar #'claude-code-ide-history--render-block
                                      blocks)))
             (tool-only (and (not (stringp content))
                             (cl-every (lambda (b)
                                         (member (alist-get 'type b)
                                                 '("tool_use" "tool_result")))
                                       blocks))))
        (when parts
          (if tool-only
              (concat (mapconcat #'identity parts "\n") "\n")
            (format "── %s ──\n%s\n" role
                    (string-trim (mapconcat #'identity parts "\n")))))))))

(defun claude-code-ide-history--render-file (file)
  "Return the readable history of the transcript FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (let (chunks)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring (point) (line-end-position))))
          (unless (string-empty-p line)
            (when-let* ((entry (ignore-errors
                                 (json-parse-string
                                  line :object-type 'alist
                                  :array-type 'list
                                  :null-object nil :false-object nil)))
                        (text (claude-code-ide-history--render-entry entry)))
              (push text chunks))))
        (forward-line 1))
      (mapconcat #'identity (nreverse chunks) "\n"))))

;;; The history buffer

(defvar-local claude-code-ide-history--terminal nil
  "The terminal buffer this history buffer belongs to.")

(defvar-local claude-code-ide-history--file nil
  "The transcript file this history buffer renders.")

(defvar claude-code-ide-history-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'claude-code-ide-history-refresh)
    (define-key map (kbd "q") #'claude-code-ide-toggle-history)
    map)
  "Keymap for `claude-code-ide-history-mode'.")

(define-derived-mode claude-code-ide-history-mode special-mode "Claude-History"
  "Read-only view of a Claude Code conversation.
\\<claude-code-ide-history-mode-map>\\[claude-code-ide-history-refresh] reloads it,
\\[claude-code-ide-toggle-history] returns to the terminal."
  (setq-local revert-buffer-function
              (lambda (&rest _) (claude-code-ide-history-refresh))))

(defun claude-code-ide-history-refresh ()
  "Re-render the current history buffer from its transcript.
Point stays where it was, or follows the end if it was at the end."
  (interactive)
  (unless (and claude-code-ide-history--file
               (file-readable-p claude-code-ide-history--file))
    (user-error "No transcript to read yet"))
  (let* ((text (claude-code-ide-history--render-file
                claude-code-ide-history--file))
         (at-end (>= (point) (1- (point-max))))
         (old-point (point))
         (inhibit-read-only t))
    (erase-buffer)
    (insert text)
    (goto-char (if at-end (point-max) (min old-point (point-max))))
    (dolist (win (get-buffer-window-list (current-buffer) nil t))
      (set-window-point win (point)))))

(defun claude-code-ide-history-buffer (terminal project-dir id)
  "Return the history buffer for TERMINAL, creating it if needed.
PROJECT-DIR and ID locate the transcript."
  (let ((file (claude-code-ide-history-transcript-file project-dir id)))
    (unless file
      (user-error "No transcript found yet; send a first message to Claude"))
    (let ((buffer (get-buffer-create
                   (format "*%s history*"
                           (string-remove-suffix
                            "*" (string-remove-prefix
                                 "*" (buffer-name terminal)))))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'claude-code-ide-history-mode)
          (claude-code-ide-history-mode))
        (setq claude-code-ide-history--terminal terminal
              claude-code-ide-history--file file)
        (claude-code-ide-history-refresh))
      buffer)))

(provide 'claude-code-ide-history)

;;; claude-code-ide-history.el ends here
