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

(defcustom claude-code-ide-history-detailed nil
  "Whether new history buffers include tool calls and their output.
Nil shows only what you wrote and Claude's written answers.  In a
history buffer, \\<claude-code-ide-history-mode-map>\\[claude-code-ide-history-toggle-detail] switches between the two views."
  :type 'boolean
  :group 'claude-code-ide-history)

(defcustom claude-code-ide-history-code-color "blue"
  "Terminal color used for code in the history buffer.
A color name such as \"blue\" or \"cyan\"; it is looked up in the matching
`vterm-color-NAME' face (then `ansi-color-NAME'), so the history follows
the terminal's palette.  Re-render a history buffer with `g' to apply."
  :type '(choice (const "blue") (const "cyan") (const "green")
                 (const "magenta") (const "yellow") (const "red")
                 (const "white") (const "bright-blue") (const "bright-cyan")
                 (string :tag "Other color name"))
  :group 'claude-code-ide-history)

(defcustom claude-code-ide-history-auto-refresh 2
  "Seconds between checks for new transcript content in a visible history.
The history buffer re-renders itself when the transcript has changed,
so recent messages show up without pressing g.  Nil disables it."
  :type '(choice (const :tag "Off" nil) number)
  :group 'claude-code-ide-history)

(defcustom claude-code-ide-history-show-thinking nil
  "Whether the detailed history view includes the model's thinking blocks."
  :type 'boolean
  :group 'claude-code-ide-history)

(defcustom claude-code-ide-history-config-directory nil
  "Directory holding the CLI's data (the one containing `projects').
Nil means look in the CLAUDE_CONFIG_DIR environment variable, in
~/.claude, and in every other ~/.claude* directory.  The last one
covers wrapper commands that set CLAUDE_CONFIG_DIR themselves, which
Emacs cannot see."
  :type '(choice (const :tag "Automatic" nil) directory)
  :group 'claude-code-ide-history)

(defcustom claude-code-ide-history-repair-directory
  (locate-user-emacs-file "claude-code-ide-history/")
  "Directory of the repair files, one for each session.
A repair file replaces the automatic search for the transcript.  Its
only line is the absolute path of a transcript, or its whole content is
the conversation as markdown."
  :type 'directory
  :group 'claude-code-ide-history)

(defvar claude-code-ide--session)
(declare-function claude-code-ide-send-prompt "claude-code-ide" (&optional prompt session))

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

(defun claude-code-ide-history--config-directories ()
  "Return the CLI data directories to search for transcripts."
  (if claude-code-ide-history-config-directory
      (list (expand-file-name claude-code-ide-history-config-directory))
    (delete-dups
     (append (when-let* ((env (getenv "CLAUDE_CONFIG_DIR")))
               (list (expand-file-name env)))
             (list (expand-file-name "~/.claude"))
             (directory-files (expand-file-name "~") t "\\`\\.claude[^/]*\\'")))))

(defun claude-code-ide-history--projects-directory (project-dir &optional config)
  "Return where the CLI stores transcripts of PROJECT-DIR.
CONFIG is the CLI data directory; it defaults to the first candidate."
  (let ((path (directory-file-name (expand-file-name project-dir))))
    (expand-file-name
     (replace-regexp-in-string "[^[:alnum:]]" "-" path)
     (expand-file-name
      "projects"
      (or config (car (claude-code-ide-history--config-directories)))))))

(defun claude-code-ide-history--mtime (file)
  "Return the modification time of FILE."
  (file-attribute-modification-time (file-attributes file)))

(defun claude-code-ide-history-transcript-file (project-dir &optional id)
  "Return the transcript file for the session ID in PROJECT-DIR, or nil.
Every candidate data directory is searched.  Without ID, or when no
file for it exists yet, fall back to the most recently modified
transcript of the project."
  (let (exact all)
    (dolist (config (claude-code-ide-history--config-directories))
      (let ((dir (claude-code-ide-history--projects-directory project-dir config)))
        (when (file-directory-p dir)
          (when id
            (let ((file (expand-file-name (concat id ".jsonl") dir)))
              (when (file-exists-p file) (setq exact file))))
          (setq all (append (directory-files dir t "\\.jsonl\\'") all)))))
    (or exact
        (car (sort all (lambda (a b)
                         (time-less-p (claude-code-ide-history--mtime b)
                                      (claude-code-ide-history--mtime a))))))))

;; The id given at the start is not enough: the CLI starts a new transcript
;; after /clear, when a session continues in the background and when it
;; moves to another directory.  It notes the current one for its process.
(defun claude-code-ide-history--read-json (file)
  "Return the JSON object in FILE as an alist, or nil if there is none."
  (when (file-readable-p file)
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents file)
          (json-parse-buffer :object-type 'alist :array-type 'list
                             :null-object nil :false-object nil))
      (error nil))))

(defun claude-code-ide-history--live-id (pid)
  "Return the id of the transcript the CLI process PID writes now, or nil.
If the session continues in the background, it is the one of that job."
  (cl-some
   (lambda (config)
     (when-let* ((state (claude-code-ide-history--read-json
                         (expand-file-name (format "sessions/%s.json" pid) config))))
       (let* ((job (alist-get 'parkedJobId state))
              (job-state (and (stringp job)
                              (claude-code-ide-history--read-json
                               (expand-file-name (format "jobs/%s/state.json" job)
                                                 config)))))
         (or (alist-get 'resumeSessionId job-state)
             (alist-get 'sessionId job-state)
             (alist-get 'sessionId state)))))
   (claude-code-ide-history--config-directories)))

(defun claude-code-ide-history--find-id (id)
  "Return the transcript file of the session ID in any project, or nil."
  (when (and (stringp id) (string-match-p "\\`[[:alnum:]-]+\\'" id))
    (cl-some (lambda (config)
               (car (file-expand-wildcards
                     (expand-file-name (format "projects/*/%s.jsonl" id) config))))
             (claude-code-ide-history--config-directories))))

(defun claude-code-ide-history--repaired-file (repair)
  "Return the file to show according to the REPAIR file, or nil.
That is the transcript it names, or REPAIR itself if it holds text."
  (when (and repair (file-readable-p repair))
    (let ((content (with-temp-buffer
                     (insert-file-contents repair)
                     (string-trim (buffer-string)))))
      (cond
       ((string-empty-p content) nil)
       ((string-match-p "\\`[~/][^\n]*\\.jsonl\\'" content)
        (let ((file (expand-file-name content)))
          (and (file-readable-p file) file)))
       (t repair)))))

;;; Rendering

(defvar claude-code-ide-history--unreadable 0
  "Number of transcript lines the last rendering could not read.")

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

(defun claude-code-ide-history--format-input (input)
  "Return a one-line summary of a tool call's INPUT alist."
  (if (consp input)
      (mapconcat
       (lambda (pair)
         (format "%s=%s" (car-safe pair)
                 (let ((v (cdr-safe pair)))
                   (if (stringp v) (prin1-to-string v) (format "%S" v)))))
       input " ")
    ""))

;;; Styling in the terminal's colors

(defvar claude-code-ide-history--detailed nil
  "Non-nil while rendering the detailed view with tool calls and output.")

(defun claude-code-ide-history--terminal-color (name fallback)
  "Return the foreground of the terminal color face NAME, or FALLBACK.
NAME is a suffix such as \"blue\", looked up among the vterm faces and
then the built-in ANSI faces, so the history matches the terminal."
  (or (cl-some (lambda (face)
                 (and (facep face)
                      (let ((fg (face-foreground face nil t)))
                        (and (stringp fg)
                             (not (string-prefix-p "unspecified" fg))
                             fg))))
               (list (intern (format "vterm-color-%s" name))
                     (intern (format "ansi-color-%s" name))))
      fallback))

(defun claude-code-ide-history--face (kind)
  "Return the face spec for KIND (code, dim, you, claude, bold)."
  (pcase kind
    ('code `(:foreground ,(claude-code-ide-history--terminal-color
                          claude-code-ide-history-code-color "#3b8eea")))
    ('dim `(:foreground ,(claude-code-ide-history--terminal-color "bright-black" "#808080")))
    ('you `(:weight bold :foreground ,(claude-code-ide-history--terminal-color "green" "#23d18b")))
    ('claude `(:weight bold :foreground ,(claude-code-ide-history--terminal-color "magenta" "#d670d6")))
    (_ '(:weight bold))))

(defun claude-code-ide-history--style-inline (line)
  "Style the inline markdown of LINE: drop backticks and ** markers."
  (let ((pos 0) parts)
    (while (string-match "`\\([^`\n]+\\)`\\|\\*\\*\\([^*\n]+\\)\\*\\*" line pos)
      (push (substring line pos (match-beginning 0)) parts)
      (push (if (match-beginning 1)
                (propertize (match-string 1 line)
                            'face (claude-code-ide-history--face 'code))
              (propertize (match-string 2 line)
                          'face (claude-code-ide-history--face 'bold)))
            parts)
      (setq pos (match-end 0)))
    (push (substring line pos) parts)
    (apply #'concat (nreverse parts))))

(defun claude-code-ide-history--table-line-p (line)
  "Return non-nil if LINE looks like a row of a markdown table."
  (string-match-p "\\`[ \t]*|.*|[ \t]*\\'" line))

(defun claude-code-ide-history--table-cells (line)
  "Return the trimmed cell strings of the table row LINE."
  (let ((inner (string-trim line "[ \t]*|" "|[ \t]*")))
    (mapcar #'string-trim (split-string inner "|"))))

(defun claude-code-ide-history--table-separator-p (line)
  "Return non-nil if LINE is the |---|---| row under a table header."
  (string-match-p "\\`[ \t]*|?[ \t]*:?-+:?[ \t]*\\(|[ \t]*:?-+:?[ \t]*\\)*|?[ \t]*\\'"
                  line))

(defun claude-code-ide-history--render-table (rows)
  "Return ROWS (lists of cell strings, header first) as a boxed table."
  (let* ((rows (mapcar (lambda (row)
                         (mapcar #'claude-code-ide-history--style-inline row))
                       rows))
         (ncols (apply #'max (mapcar #'length rows)))
         (widths (cl-loop for i below ncols
                          collect (apply #'max 1
                                         (mapcar (lambda (row)
                                                   (string-width (or (nth i row) "")))
                                                 rows))))
         (dim (claude-code-ide-history--face 'dim)))
    (cl-flet ((rule (left mid right)
                (propertize
                 (concat left
                         (mapconcat (lambda (w) (make-string (+ w 2) ?─))
                                    widths mid)
                         right)
                 'face dim))
              (row-line (row bold)
                (let ((bar (propertize "│" 'face dim)))
                  (concat bar
                          (mapconcat
                           (lambda (i)
                             (let* ((cell (or (nth i row) ""))
                                    (cell (if bold
                                              (propertize
                                               cell 'face (claude-code-ide-history--face 'bold))
                                            cell)))
                               (concat " " cell
                                       (make-string (max 0 (- (nth i widths)
                                                              (string-width cell)))
                                                    ?\s)
                                       " ")))
                           (number-sequence 0 (1- ncols)) bar)
                          bar))))
      (mapconcat
       #'identity
       (append (list (rule "┌" "┬" "┐") (row-line (car rows) t)
                     (rule "├" "┼" "┤"))
               (mapcar (lambda (row) (row-line row nil)) (cdr rows))
               (list (rule "└" "┴" "┘")))
       "\n"))))

(defun claude-code-ide-history--style-line (line)
  "Style one ordinary markdown LINE: headings, rules, quotes, bullets."
  (cond
   ((string-match "\\`#+[ \t]+\\(.*\\)" line)
    (propertize (match-string 1 line)
                'face (claude-code-ide-history--face 'bold)))
   ((string-match-p "\\`[ \t]*\\(?:---+\\|\\*\\*\\*+\\|___+\\)[ \t]*\\'" line)
    (propertize (make-string 40 ?─) 'face (claude-code-ide-history--face 'dim)))
   ((string-match "\\`[ \t]*>[ \t]?\\(.*\\)" line)
    (concat (propertize "▎ " 'face (claude-code-ide-history--face 'dim))
            (claude-code-ide-history--style-inline (match-string 1 line))))
   ((string-match "\\`\\([ \t]*\\)[-*+][ \t]+\\(.*\\)" line)
    (concat (match-string 1 line) "• "
            (claude-code-ide-history--style-inline (match-string 2 line))))
   (t (claude-code-ide-history--style-inline line))))

(defun claude-code-ide-history--style-markdown (text)
  "Return TEXT with its markdown shown the way the terminal shows it.
Headings are bold, `code` and fenced blocks are blue, **bold** is
bold, tables are drawn as boxes, bullets, quotes and rules get their
glyphs; the markers themselves are dropped so copying yields clean text."
  (let ((in-fence nil) (todo (split-string text "\n")) lines)
    (while todo
      (let ((line (pop todo)))
        (cond
         ((string-match-p "\\`[ \t]*```" line)
          (setq in-fence (not in-fence)))
         (in-fence
          (push (propertize line 'face (claude-code-ide-history--face 'code))
                lines))
         ;; A table: header row, separator row, then body rows
         ((and (claude-code-ide-history--table-line-p line)
               todo (claude-code-ide-history--table-separator-p (car todo)))
          (pop todo)
          (let ((rows (list (claude-code-ide-history--table-cells line))))
            (while (and todo (claude-code-ide-history--table-line-p (car todo)))
              (push (claude-code-ide-history--table-cells (pop todo)) rows))
            (push (claude-code-ide-history--render-table (nreverse rows))
                  lines)))
         (t (push (claude-code-ide-history--style-line line) lines)))))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun claude-code-ide-history--dim (text)
  "Return TEXT indented and dimmed, like tool output in the terminal."
  (propertize (mapconcat (lambda (line) (concat "  " line))
                         (split-string text "\n") "\n")
              'face (claude-code-ide-history--face 'dim)))

(defun claude-code-ide-history--render-block (block)
  "Return the styled text for one content BLOCK, or nil to omit it."
  (if (stringp block)
      (claude-code-ide-history--style-markdown block)
    (pcase (alist-get 'type block)
      ("text" (claude-code-ide-history--style-markdown
               (or (alist-get 'text block) "")))
      ((and "thinking" (guard claude-code-ide-history--detailed))
       (when claude-code-ide-history-show-thinking
         (claude-code-ide-history--dim (or (alist-get 'thinking block) ""))))
      ((and "tool_use" (guard claude-code-ide-history--detailed))
       (concat (propertize (format "● %s " (alist-get 'name block))
                           'face (claude-code-ide-history--face 'bold))
               (propertize
                (string-trim
                 (replace-regexp-in-string
                  "\n+" " "
                  (claude-code-ide-history--truncate
                   (claude-code-ide-history--format-input
                    (alist-get 'input block)))))
                'face (claude-code-ide-history--face 'dim))))
      ((and "tool_result" (guard claude-code-ide-history--detailed))
       (claude-code-ide-history--dim
        (claude-code-ide-history--truncate
         (claude-code-ide-history--tool-result-text
          (alist-get 'content block)))))
      ((and "image" (guard claude-code-ide-history--detailed))
       (claude-code-ide-history--dim "[image]"))
      (_ nil))))

(defun claude-code-ide-history--role-header (role)
  "Return the styled heading for ROLE (`you' or `claude')."
  (propertize (if (eq role 'you) "You" "Claude")
              'face (claude-code-ide-history--face role)))

(defun claude-code-ide-history--render-entry (entry)
  "Return (ROLE . BODY) for one transcript ENTRY alist, or nil.
ROLE is `you' or `claude', or nil for an entry made only of tool
calls and results, which belongs to the turn before it."
  (let* ((type (alist-get 'type entry))
         (message (alist-get 'message entry))
         (content (and message (alist-get 'content message)))
         (role (cond ((equal type "user") 'you)
                     ((equal type "assistant") 'claude))))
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
              (cons nil (mapconcat #'identity parts "\n"))
            (cons role (string-trim (mapconcat #'identity parts "\n\n")))))))))

(defun claude-code-ide-history--render-file (file &optional detailed)
  "Return the readable history of the transcript FILE as a string.
With DETAILED, include tool calls and their output.  Consecutive
entries of the same speaker share one heading."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((claude-code-ide-history--detailed detailed)
          (last-role nil)
          chunks)
      (setq claude-code-ide-history--unreadable 0)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring (point) (line-end-position))))
          (unless (string-empty-p line)
            ;; One odd entry must not blank the whole history
            (when-let* ((rendered
                         (condition-case nil
                             (claude-code-ide-history--render-entry
                              (json-parse-string
                               line :object-type 'alist :array-type 'list
                               :null-object nil :false-object nil))
                           ;; The CLI may still be writing the last line
                           (error (unless (= (line-end-position) (point-max))
                                    (cl-incf claude-code-ide-history--unreadable))
                                  nil))))
              (let ((role (car rendered)) (body (cdr rendered)))
                (cond
                 ((null role) (push body chunks))
                 ((eq role last-role) (push body chunks))
                 (t (setq last-role role)
                    (push (concat (claude-code-ide-history--role-header role)
                                  "\n" body)
                          chunks)))))))
        (forward-line 1))
      (mapconcat #'identity (nreverse chunks) "\n\n"))))

;;; The history buffer

(defvar-local claude-code-ide-history--terminal nil
  "The terminal buffer this history buffer belongs to.")

(defvar-local claude-code-ide-history--show-detail nil
  "Non-nil when this buffer shows tool calls and their output.")

(defvar-local claude-code-ide-history--file nil
  "The transcript file this history buffer renders.")

(defvar-local claude-code-ide-history--project-dir nil
  "The project directory the session of this history was started in.")

(defvar-local claude-code-ide-history--id nil
  "The transcript id the session of this history was started with.")

(defvar-local claude-code-ide-history--problem nil
  "What is wrong with the shown history, or nil.")

(defvar claude-code-ide-history-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'claude-code-ide-history-refresh)
    (define-key map (kbd "d") #'claude-code-ide-history-toggle-detail)
    (define-key map (kbd "r") #'claude-code-ide-history-request-repair)
    (define-key map (kbd "o") #'claude-code-ide-history-choose-transcript)
    (define-key map (kbd "q") #'claude-code-ide-toggle-history)
    (define-key map (kbd "C-c C-v") #'claude-code-ide-toggle-history)
    map)
  "Keymap for `claude-code-ide-history-mode'.")

(define-minor-mode claude-code-ide-history-mode
  "Minor mode of the Claude Code history buffer.
\\<claude-code-ide-history-mode-map>\\[claude-code-ide-history-refresh] reloads and checks it,
\\[claude-code-ide-history-request-repair] asks the session to repair it,
\\[claude-code-ide-history-choose-transcript] lets you choose the transcript,
\\[claude-code-ide-toggle-history] returns to the terminal."
  :lighter " Claude-History"
  :keymap claude-code-ide-history-mode-map
  (setq-local revert-buffer-function
              (lambda (&rest _) (claude-code-ide-history-refresh))))

;; Seen state of the transcript, to skip re-rendering an unchanged file
(defvar-local claude-code-ide-history--stamp nil
  "Size and mtime of the transcript when it was last rendered.")

(defvar-local claude-code-ide-history--timer nil
  "Timer that refreshes this history buffer when the transcript grows.")

(defun claude-code-ide-history--file-stamp (file)
  "Return a value that changes when FILE does, or nil."
  (when-let* ((attrs (file-attributes file)))
    (cons (file-attribute-size attrs) (file-attribute-modification-time attrs))))

(defun claude-code-ide-history--terminal-live-id ()
  "Return the id of the transcript the terminal's CLI writes now, or nil."
  (when-let* ((terminal claude-code-ide-history--terminal)
              ((buffer-live-p terminal))
              (process (get-buffer-process terminal))
              (pid (process-id process)))
    (claude-code-ide-history--live-id pid)))

(defun claude-code-ide-history--repair-file ()
  "Return the name of the repair file of this history's session, or nil."
  (when-let* ((key (or claude-code-ide-history--id
                       (when-let* ((terminal claude-code-ide-history--terminal)
                                   ((buffer-live-p terminal))
                                   (process (get-buffer-process terminal)))
                         (format "pid-%s" (process-id process))))))
    (expand-file-name (concat key ".md") claude-code-ide-history-repair-directory)))

(defun claude-code-ide-history--locate ()
  "Return the file this history should show now.
The repair file wins, then the transcript the CLI writes now, then the
file shown so far, then the one the session was started with."
  (or (claude-code-ide-history--repaired-file (claude-code-ide-history--repair-file))
      (claude-code-ide-history--find-id (claude-code-ide-history--terminal-live-id))
      claude-code-ide-history--file
      (and claude-code-ide-history--project-dir
           (claude-code-ide-history-transcript-file
            claude-code-ide-history--project-dir claude-code-ide-history--id))))

(defun claude-code-ide-history--find-problem (file text)
  "Return what is wrong with TEXT as the history rendered from FILE, or nil."
  (let ((live (claude-code-ide-history--terminal-live-id))
        (repair (claude-code-ide-history--repair-file)))
    (cond
     ((and repair (file-exists-p repair)
           (not (claude-code-ide-history--repaired-file repair)))
      "the repair file names no readable transcript")
     ((string-empty-p text) "the transcript holds no messages")
     ((> claude-code-ide-history--unreadable 0)
      (format "%d lines of the transcript cannot be read"
              claude-code-ide-history--unreadable))
     ((and live (not (claude-code-ide-history--repaired-file repair))
           (not (equal live (file-name-base file))))
      (format "the session writes to %s, but no such transcript was found" live)))))

(defun claude-code-ide-history--auto-refresh (buffer)
  "Refresh history BUFFER if it is visible and its transcript changed."
  (if (not (buffer-live-p buffer))
      nil
    (with-current-buffer buffer
      (when (and (get-buffer-window buffer t)
                 claude-code-ide-history--file
                 (let ((file (claude-code-ide-history--locate)))
                   (not (and (equal file claude-code-ide-history--file)
                             (equal claude-code-ide-history--stamp
                                    (claude-code-ide-history--file-stamp file))))))
        (condition-case nil (claude-code-ide-history-refresh) (error nil))))))

(defun claude-code-ide-history--start-timer ()
  "Start the auto-refresh timer of the current history buffer."
  (when (and claude-code-ide-history-auto-refresh
             (not (timerp claude-code-ide-history--timer)))
    (let ((buffer (current-buffer)))
      (setq claude-code-ide-history--timer
            (run-with-timer claude-code-ide-history-auto-refresh
                            claude-code-ide-history-auto-refresh
                            #'claude-code-ide-history--auto-refresh buffer)))
    (add-hook 'kill-buffer-hook
              (lambda ()
                (when (timerp claude-code-ide-history--timer)
                  (cancel-timer claude-code-ide-history--timer)))
              nil t)))

(defun claude-code-ide-history--setup-buffer ()
  "Make the current buffer a read-only history buffer.
Must run before buffer-local state is set, as a major mode resets it."
  (special-mode)
  (setq-local truncate-lines nil)
  (visual-line-mode 1)
  (claude-code-ide-history-mode 1))

(defun claude-code-ide-history--render (file)
  "Return FILE as text to show: a transcript, or markdown of a repair file."
  (if (string-suffix-p ".jsonl" file)
      (claude-code-ide-history--render-file file claude-code-ide-history--show-detail)
    (setq claude-code-ide-history--unreadable 0)
    (claude-code-ide-history--style-markdown
     (with-temp-buffer
       (insert-file-contents file)
       (string-trim (buffer-string))))))

(defun claude-code-ide-history-refresh (&optional check)
  "Find the transcript of the session again and re-render this buffer.
Point stays where it was, or follows the end if it was at the end.
With CHECK, as in interactive use, say whether the history is in order
and offer to ask the session for a repair if it is not."
  (interactive (list t))
  (let ((file (claude-code-ide-history--locate)))
    (unless (and file (file-readable-p file))
      (user-error "No transcript to read yet"))
    (let* ((stamp (claude-code-ide-history--file-stamp file)) ; before reading
           (text (claude-code-ide-history--render file))
           (at-end (or (not (equal file claude-code-ide-history--file))
                       (>= (point) (1- (point-max)))))
           (old-point (point))
           (inhibit-read-only t))
      (setq claude-code-ide-history--file file
            claude-code-ide-history--stamp stamp
            claude-code-ide-history--problem
            (claude-code-ide-history--find-problem file text))
      (claude-code-ide-history--update-header)
      (erase-buffer)
      (insert text)
      (goto-char (if at-end (point-max) (min old-point (point-max))))
      (dolist (win (get-buffer-window-list (current-buffer) nil t))
        (set-window-point win (point))))
    (when check
      (if (not claude-code-ide-history--problem)
          (message "History is in order, last written %s; press r if something is missing"
                   (format-time-string "%F %T" (claude-code-ide-history--mtime file)))
        (when (y-or-n-p (format "History problem: %s.  Ask the session to repair it? "
                                claude-code-ide-history--problem))
          (claude-code-ide-history-request-repair claude-code-ide-history--problem))))))

(defun claude-code-ide-history--repair-prompt (reason)
  "Return the one-line request to repair this history because of REASON."
  (format
   (concat "The history buffer of this session in Emacs is not right: %s. It shows %s."
           " Please find the transcript of this conversation (a .jsonl file below the"
           " folder projects of the CLI data directory) and check that it holds the"
           " latest messages. Then write one line with its absolute path to %s"
           " (create the folder if needed). If there is no usable transcript, write the"
           " conversation itself as markdown to that file. Do not change any transcript."
           " The history buffer picks the file up by itself, or with g.")
   reason (or claude-code-ide-history--file "nothing")
   (claude-code-ide-history--repair-file)))

(defun claude-code-ide-history-request-repair (reason)
  "Ask the session in the terminal to repair this history because of REASON."
  (interactive
   (list (read-string "What is wrong with the history? "
                      (or claude-code-ide-history--problem "messages are missing"))))
  (let ((terminal claude-code-ide-history--terminal))
    (unless (and (buffer-live-p terminal) (get-buffer-process terminal))
      (user-error "The session of this history has ended; use o to choose a transcript"))
    (claude-code-ide-send-prompt
     (replace-regexp-in-string "[\n\r\t ]+" " "
                               (claude-code-ide-history--repair-prompt reason))
     (buffer-local-value 'claude-code-ide--session terminal))
    (message "Asked the session to repair the history")))

(defun claude-code-ide-history-choose-transcript (file)
  "Show the transcript FILE in this history buffer from now on.
With a prefix argument, forget the choice or the repair and search again."
  (interactive
   (list (unless current-prefix-arg
           (read-file-name "Transcript: "
                           (and claude-code-ide-history--file
                                (file-name-directory claude-code-ide-history--file))
                           nil t))))
  (let ((repair (or (claude-code-ide-history--repair-file)
                    (user-error "The session of this history is not known"))))
    (cond
     ((null file)
      (when (file-exists-p repair) (delete-file repair))
      (setq claude-code-ide-history--file nil))
     ((not (string-suffix-p ".jsonl" file))
      (user-error "Not a transcript (.jsonl): %s" file))
     (t
      (make-directory (file-name-directory repair) t)
      (write-region (concat (expand-file-name file) "\n") nil repair nil 'quiet)))
    (claude-code-ide-history-refresh)))

(defun claude-code-ide-history--update-header ()
  "Show the transcript, the current view and a problem in the header line."
  (setq header-line-format
        (replace-regexp-in-string
         "%" "%%"
         (concat
          (when claude-code-ide-history--problem
            (propertize (format " PROBLEM: %s (g: repair) |"
                                claude-code-ide-history--problem)
                        'face 'warning))
          (format " %s view (d: %s) | %s"
                  (if claude-code-ide-history--show-detail "Detailed" "Conversation")
                  (if claude-code-ide-history--show-detail
                      "conversation only" "show tools")
                  claude-code-ide-history--file)))))

(defun claude-code-ide-history-toggle-detail ()
  "Switch between the conversation-only and the detailed history view.
The conversation view shows what you wrote and Claude's written
answers; the detailed view adds tool calls and their output."
  (interactive)
  (setq claude-code-ide-history--show-detail
        (not claude-code-ide-history--show-detail))
  (goto-char (point-max))
  (claude-code-ide-history-refresh))

(defun claude-code-ide-history-buffer (terminal project-dir id)
  "Return the history buffer for TERMINAL, creating it if needed.
PROJECT-DIR and ID locate the transcript."
  (let ((file (claude-code-ide-history-transcript-file project-dir id))
        (process (get-buffer-process terminal)))
    (unless (or file
                (and process
                     (claude-code-ide-history--find-id
                      (claude-code-ide-history--live-id (process-id process)))))
      (user-error "No transcript found yet; send a first message to Claude"))
    (let ((buffer (get-buffer-create
                   (format "*%s history*"
                           (string-remove-suffix
                            "*" (string-remove-prefix
                                 "*" (buffer-name terminal)))))))
      (with-current-buffer buffer
        (unless claude-code-ide-history-mode
          (claude-code-ide-history--setup-buffer)
          (claude-code-ide-history--start-timer)
          (setq claude-code-ide-history--show-detail
                claude-code-ide-history-detailed))
        (setq claude-code-ide-history--terminal terminal
              claude-code-ide-history--project-dir project-dir
              claude-code-ide-history--id id)
        ;; The refresh replaces it if the session writes another one now
        (when file (setq claude-code-ide-history--file file))
        (claude-code-ide-history-refresh))
      buffer)))

(provide 'claude-code-ide-history)

;;; claude-code-ide-history.el ends here
