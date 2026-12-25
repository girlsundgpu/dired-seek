;;; dired-seek.el --- Live recursive search for files/directories, then jump  -*- lexical-binding: t -*-

;; Author: @girlsandgpu
;; Version: 0.3.0
;; Package-Requires: ((emacs "30.1"))
;; Usage:
;;   (require 'dired-seek)
;;   (keymap-set dired-mode-map "C-f" #'dired-seek)
;;   (keymap-global-set "C-c s" #'dired-seek)
(require 'dired)
(require 'seq)

(defgroup dired-seek nil
  "Recursively search for files and directories, then jump to them."
  :group 'files
  :prefix "dired-seek-")

(defcustom dired-seek-ignored-names '(".git" "node_modules" "__pycache__")
  "Directory names that are never descended into"
  :type '(repeat string))

(defcustom dired-seek-max-depth nil
  "Maximum depth to search below the starting directory, or nil for no limit."
  :type '(choice (const :tag "No limit" nil) natnum))

(defcustom dired-seek-max-results 1000
  "roof of files that can appear"
  :type 'natnum)

(defcustom dired-seek-delay 0.08
  "Seconds to wait after the last keystroke before starting a new search.
What was already found is narrowed immediately, without waiting."
  :type 'number)

(defcustom dired-seek-prefix-below 3
  "Queries shorter than this only match the start of names.
\"k\" finds \"kernel\" but not \"Desktop\"; longer queries match anywhere
in the name, with names starting with them listed first."
  :type 'natnum)

(defcustom dired-seek-jobs (max 2 (num-processors))
  "How many find(1) processes may run at the same time."
  :type 'natnum)

(defcustom dired-seek-paragraph-rows 5
  "How many matches `forward-paragraph' and `backward-paragraph' move by."
  :type 'natnum)

(defcustom dired-seek-fullscreen t
  "When non-nil, the results take the whole frame while searching."
  :type 'boolean)

;;;; Faces

(defface dired-seek-badge
  '((((background dark)) :background "#ff8fc7" :foreground "#1a1022" :weight bold)
    (t :background "#d6336c" :foreground "white" :weight bold))
  "The \"seek\" badge in the header.")

(defface dired-seek-root
  '((((background dark)) :foreground "#8ccfff" :weight bold)
    (t :foreground "#1565c0" :weight bold))
  "The directory being searched.")

(defface dired-seek-pointer
  '((((background dark)) :foreground "#ff8fc7" :weight bold)
    (t :foreground "#d6336c" :weight bold))
  "The arrow in front of the selected match, and the prompt.")

(defface dired-seek-selection
  '((((background dark)) :background "#3a2b4a" :extend t)
    (t :background "#f3e5ff" :extend t))
  "The selected match.")

(defface dired-seek-dir
  '((((background dark)) :foreground "#c3a6ff" :weight bold)
    (t :foreground "#6a3fc1" :weight bold))
  "Directory names.")

(defface dired-seek-dir-icon
  '((((background dark)) :foreground "#c3a6ff")
    (t :foreground "#6a3fc1"))
  "The icon in front of directories.")

(defface dired-seek-file
  '((t))
  "File names.")

(defface dired-seek-file-icon
  '((((background dark)) :foreground "#8de8c4")
    (t :foreground "#1b8a5a"))
  "The icon in front of files.")

(defface dired-seek-parent
  '((((background dark)) :foreground "#8a8499")
    (t :foreground "#7a7486"))
  "The leading directories of a match.")

(defface dired-seek-match
  '((((background dark)) :foreground "#ffd36e" :weight bold :underline t)
    (t :foreground "#b26b00" :weight bold :underline t))
  "The part of a name that matches what you typed.")

(defface dired-seek-dim
  '((((background dark)) :foreground "#8a8499" :slant italic)
    (t :foreground "#7a7486" :slant italic))
  "Hints and empty states.")

(defface dired-seek-busy
  '((((background dark)) :foreground "#ffb38a")
    (t :foreground "#c45a1a"))
  "Status while searching.")

(defface dired-seek-count
  '((((background dark)) :foreground "#8de8c4" :weight bold)
    (t :foreground "#1b8a5a" :weight bold))
  "Number of matches.")

(defface dired-seek-none
  '((((background dark)) :foreground "#ff8fc7")
    (t :foreground "#d6336c"))
  "Status when nothing matched.")

;;;; State

(defvar dired-seek-history nil
  "Minibuffer history for `dired-seek'.")

(defvar dired-seek--root nil "Directory being searched.")
(defvar dired-seek--top-dirs nil "Top-level directories of the root, searched one per job.")
(defvar dired-seek--query "" "What the user typed; the results are filtered by it.")
(defvar dired-seek--search-query "" "What the running (or last) find looks for.")
(defvar dired-seek--seen nil "Hash table of every path found for the search query.")
(defvar dired-seek--found nil "Paths found for the search query.")
(defvar dired-seek--found-count 0 "Length of `dired-seek--found'.")
(defvar dired-seek--entries nil "Found paths matching the query, as (PATH . RANK).")
(defvar dired-seek--results nil "`dired-seek--entries' sorted, best first, paths only.")
(defvar dired-seek--dirty nil "Non-nil when `dired-seek--results' is stale.")
(defvar dired-seek--done t "Non-nil when nothing more will be found for the query.")
(defvar dired-seek--truncated nil "Non-nil when the search hit `dired-seek-max-results'.")
(defvar dired-seek--procs nil "Live find processes.")
(defvar dired-seek--queue nil "find argument lists waiting for a free job.")
(defvar dired-seek--shallow nil "The process searching the first two levels.")
(defvar dired-seek--cache nil "Finished searches: lowercase query -> paths.")
(defvar dired-seek--index 0 "Position of the selected match.")
(defvar dired-seek--scroll 0 "Position of the first match shown.")
(defvar dired-seek--selected nil "Selected path, so it survives re-sorting.")
(defvar dired-seek--chosen nil "Absolute file name picked with RET.")
(defvar dired-seek--buffer nil "Results buffer.")
(defvar dired-seek--row-height nil "Pixel height of the tallest row drawn, or nil.")
(defvar dired-seek--stopped nil "Non-nil when the user quit before the search finished.")
(defvar dired-seek--leave nil "Buffer-switching command that closed the prompt.")
(defvar dired-seek--input-timer nil)
(defvar dired-seek--render-timer nil)
(defvar dired-seek--spinner-timer nil)
(defvar dired-seek--last-render 0)
(defvar dired-seek--spin 0)
(defvar dired-seek--prompt-window nil "Minibuffer window holding the seek prompt.")

(defconst dired-seek--spinner "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏")

;;;; Searching

(defun dired-seek--start-directory ()
  "Return the directory the search starts from."
  (if (derived-mode-p 'dired-mode)
      (dired-current-directory)
    default-directory))

(defun dired-seek--prefix-only-p (query)
  "Non-nil if QUERY is short enough to only match the start of names."
  (< (length query) dired-seek-prefix-below))

(defun dired-seek--name-matches-p (path query)
  "Non-nil if the name of PATH matches QUERY, ignoring case."
  (let ((name (downcase (file-name-nondirectory (directory-file-name path))))
        (query (downcase query)))
    (if (dired-seek--prefix-only-p query)
        (string-prefix-p query name)
      (string-search query name))))

(defun dired-seek--covers-p (outer inner)
  "Non-nil if everything query INNER matches is also matched by query OUTER."
  (let ((outer (downcase outer))
        (inner (downcase inner)))
    (if (dired-seek--prefix-only-p outer)
        (and (dired-seek--prefix-only-p inner) (string-prefix-p outer inner))
      (string-search outer inner))))

(defun dired-seek--rank (path query)
  "Sort key for PATH: names equal to QUERY, then starting with it, then
containing it; within each, shallowest, then shortest name, then A-Z."
  (let* ((bare (directory-file-name path))
         (name (downcase (file-name-nondirectory bare)))
         (query (downcase query)))
    (list (cond ((string= name query) 0)
                ((string-prefix-p query name) 1)
                (t 2))
          (seq-count (lambda (c) (eq c ?/)) bare)
          (length name)
          (downcase path))))

(defun dired-seek--refilter ()
  "Recompute the entries from everything found, for the current query."
  (setq dired-seek--entries
        (seq-keep (lambda (path)
                    (when (dired-seek--name-matches-p path dired-seek--query)
                      (cons path (dired-seek--rank path dired-seek--query))))
                  dired-seek--found)
        dired-seek--dirty t))

(defun dired-seek--set-found (paths)
  "Make PATHS everything found so far for the search query."
  (setq dired-seek--seen (make-hash-table :test #'equal :size (max 64 (length paths)))
        dired-seek--found paths
        dired-seek--found-count (length paths))
  (dolist (path paths)
    (puthash path t dired-seek--seen)))

(defun dired-seek--add (line)
  "Record one LINE of find output (\"TYPE ./PATH\", NUL-terminated)."
  (when (> (length line) 2)
    (let* ((name (substring line 2))
           (name (if (string-prefix-p "./" name) (substring name 2) name))
           (path (if (eq (aref line 0) ?d) (concat name "/") name)))
      (unless (gethash path dired-seek--seen)
        (puthash path t dired-seek--seen)
        (push path dired-seek--found)
        (setq dired-seek--found-count (1+ dired-seek--found-count))
        (when (dired-seek--name-matches-p path dired-seek--query)
          (push (cons path (dired-seek--rank path dired-seek--query)) dired-seek--entries)
          (setq dired-seek--dirty t))))))

(defun dired-seek--top-level-dirs ()
  "Directories right below the root that find should descend into.
Visible ones come first: they are what people usually look for."
  (or dired-seek--top-dirs
      (setq dired-seek--top-dirs
            (sort (seq-keep (lambda (entry)
                              (and (eq (file-attribute-type (cdr entry)) t)
                                   (not (member (car entry) dired-seek-ignored-names))
                                   (car entry)))
                            (ignore-errors
                              (directory-files-and-attributes
                               dired-seek--root nil directory-files-no-dot-files-regexp t)))
                  :key (lambda (dir) (list (if (string-prefix-p "." dir) 1 0) dir))))))

(defun dired-seek--shell-command (args)
  "Shell command running find with ARGS, looking for the search query."
  (let* ((escaped (replace-regexp-in-string "[][*?\\]" "\\\\\\&" dired-seek--search-query))
         (pattern (if (dired-seek--prefix-only-p dired-seek--search-query)
                      (concat escaped "*")
                    (concat "*" escaped "*"))))
    ;; LC_ALL=C and testing the ignored names on directories only make
    ;; find 2-3x faster on big trees (locale-aware -iname is expensive)
    (concat (mapconcat #'shell-quote-argument
                       (append (list "env" "LC_ALL=C" "find") args
                               (when dired-seek-ignored-names
                                 `("-type" "d"
                                   "(" ,@(cdr (mapcan (lambda (name) (list "-o" "-name" name))
                                                      dired-seek-ignored-names))
                                   ")" "-prune" "-o"))
                               (list "-iname" pattern "-printf" "%y %p\\0"))
                       " ")
            ;; unreadable dirs (/proc, ...) are expected, so drop stderr
            " 2>/dev/null")))

(defun dired-seek--spawn (args)
  "Start a find with ARGS and return its process."
  (let* ((default-directory dired-seek--root)
         (proc (make-process
                :name "dired-seek"
                :command (list shell-file-name shell-command-switch
                               (dired-seek--shell-command args))
                :connection-type 'pipe
                :noquery t
                :file-handler t
                :filter #'dired-seek--filter
                :sentinel #'dired-seek--sentinel)))
    (process-put proc 'dired-seek-partial "")
    (push proc dired-seek--procs)
    proc))

(defun dired-seek--pump ()
  "Start queued finds while there are free jobs."
  (while (and dired-seek--queue
              (< (length dired-seek--procs) (max 1 dired-seek-jobs)))
    (dired-seek--spawn (pop dired-seek--queue))))

(defun dired-seek--kill-all ()
  "Stop every running find and forget the queued ones."
  (let ((procs dired-seek--procs))
    (setq dired-seek--procs nil
          dired-seek--queue nil
          dired-seek--shallow nil)
    (dolist (proc procs)
      (when (process-live-p proc)
        (delete-process proc)))))

(defun dired-seek--check-limit ()
  "Stop searching once `dired-seek-max-results' paths were found.
If they were found for a broader query than the current one, search for
the current one instead, or its matches could be missed."
  (when (>= dired-seek--found-count dired-seek-max-results)
    (if (< (length dired-seek--entries) dired-seek-max-results)
        (dired-seek--launch dired-seek--query)
      (dired-seek--kill-all)
      (setq dired-seek--done t
            dired-seek--truncated t))))

(defun dired-seek--filter (proc string)
  "Collect find output STRING from PROC."
  (when (memq proc dired-seek--procs)
    (let ((lines (split-string (concat (process-get proc 'dired-seek-partial) string) "\0")))
      (process-put proc 'dired-seek-partial (car (last lines)))
      (mapc #'dired-seek--add (butlast lines))
      (dired-seek--check-limit)
      (dired-seek--schedule-render))))

(defun dired-seek--sentinel (proc _event)
  "Start the next queued find when PROC exits, or finish the search."
  (when (and (memq proc dired-seek--procs)
             (memq (process-status proc) '(exit signal)))
    (dired-seek--add (process-get proc 'dired-seek-partial))
    (setq dired-seek--procs (delq proc dired-seek--procs))
    (when (eq proc dired-seek--shallow)
      (setq dired-seek--shallow nil))
    (dired-seek--check-limit)
    (unless dired-seek--done
      (dired-seek--pump)
      (unless dired-seek--procs
        (setq dired-seek--done t)
        (puthash (downcase dired-seek--search-query) dired-seek--found dired-seek--cache)))
    (dired-seek--render)))

(defun dired-seek--launch (query)
  "Start searching for QUERY, keeping what already matches it."
  (when dired-seek--input-timer
    (cancel-timer dired-seek--input-timer)
    (setq dired-seek--input-timer nil))
  (dired-seek--kill-all)
  (setq dired-seek--search-query query
        dired-seek--done nil
        dired-seek--stopped nil
        dired-seek--truncated nil)
  (dired-seek--set-found (mapcar #'car dired-seek--entries))
  (let* ((max-depth dired-seek-max-depth)
         (depth-args (lambda (depth) (list "-maxdepth" (number-to-string depth)))))
    ;; the first two levels on their own, so shallow matches arrive at once;
    ;; then each top-level directory in its own job (they overlap at level 2,
    ;; duplicates are dropped)
    (setq dired-seek--shallow
          (dired-seek--spawn `("." "-mindepth" "1"
                               ,@(funcall depth-args (min 2 (or max-depth 2))))))
    (when (or (null max-depth) (> max-depth 2))
      (setq dired-seek--queue
            (mapcar (lambda (dir)
                      `(,(concat "./" dir)
                        ,@(when max-depth (funcall depth-args (1- max-depth)))))
                    (dired-seek--top-level-dirs))))
    (dired-seek--pump)))

(defun dired-seek--cached-superset (query)
  "Return the longest finished search covering QUERY, as (KEY . PATHS)."
  (let ((best nil))
    (maphash (lambda (key paths)
               (when (and (dired-seek--covers-p key query)
                          (or (null best) (> (length key) (length (car best)))))
                 (setq best (cons key paths))))
             dired-seek--cache)
    best))

(defun dired-seek--set-query (query)
  "Show the matches for QUERY right away, and search more if needed."
  (unless (equal query dired-seek--query)
    (when dired-seek--input-timer
      (cancel-timer dired-seek--input-timer)
      (setq dired-seek--input-timer nil))
    (setq dired-seek--query query
          dired-seek--stopped nil
          dired-seek--selected nil
          dired-seek--scroll 0)
    (let ((cached (and (not (string-empty-p query))
                       (dired-seek--cached-superset query))))
      (cond
       ((string-empty-p query)
        (dired-seek--kill-all)
        (setq dired-seek--search-query ""
              dired-seek--done t
              dired-seek--truncated nil)
        (dired-seek--set-found nil))
       ;; everything QUERY can match is (or will be) among what the
       ;; running/finished search finds, e.g. "Down" covers "Downl"
       ((and (not (string-empty-p dired-seek--search-query))
             (not dired-seek--truncated)
             (dired-seek--covers-p dired-seek--search-query query)))
       (cached
        (dired-seek--kill-all)
        (setq dired-seek--search-query (car cached)
              dired-seek--done t
              dired-seek--truncated nil)
        (dired-seek--set-found (cdr cached)))
       (t
        ;; show what we have that fits, search for the rest after a pause;
        ;; the old search must not finish on behalf of the new one
        (dired-seek--kill-all)
        (setq dired-seek--search-query ""
              dired-seek--done nil
              dired-seek--input-timer
              (run-with-timer dired-seek-delay nil #'dired-seek--launch query)))))
    (dired-seek--refilter)
    (dired-seek--render)))

(defun dired-seek--on-change (&rest _)
  "React to the query in the minibuffer changing."
  (dired-seek--set-query (string-trim (minibuffer-contents-no-properties))))

;;;; Drawing

(defun dired-seek--refresh-results ()
  "Re-sort the matches if new ones arrived."
  (when dired-seek--dirty
    (setq dired-seek--results (mapcar #'car (sort dired-seek--entries :key #'cdr))
          dired-seek--dirty nil)))

(defun dired-seek--schedule-render ()
  "Redraw now, or soon if we just did."
  (cond
   ((> (- (float-time) dired-seek--last-render) 0.05) (dired-seek--render))
   ((null dired-seek--render-timer)
    (setq dired-seek--render-timer (run-with-timer 0.05 nil #'dired-seek--render)))))

(defun dired-seek--status ()
  "Describe the state of the search, for the header line."
  (let ((n (length dired-seek--entries)))
    (cond
     ((string-empty-p dired-seek--query)
      (propertize "waiting for you…" 'face 'dired-seek-dim))
     ((not dired-seek--done)
      (propertize (format "%c seeking · %d found"
                          (aref dired-seek--spinner
                                (% dired-seek--spin (length dired-seek--spinner)))
                          n)
                  'face 'dired-seek-busy))
     (dired-seek--stopped
      (propertize (format "stopped · %d found" n) 'face 'dired-seek-busy))
     (dired-seek--truncated
      (propertize (format "first %d · keep typing to narrow" n) 'face 'dired-seek-busy))
     ((zerop n) (propertize "no matches" 'face 'dired-seek-none))
     (t (propertize (format "%d match%s ♡" n (if (= n 1) "" "es"))
                    'face 'dired-seek-count)))))

(defun dired-seek--header ()
  "Contents of the results buffer's header line."
  (let* ((badge (concat " " (propertize " ✿ seek " 'face 'dired-seek-badge) "  "))
         (status (concat "   " (dired-seek--status)))
         (room (- (dired-seek--columns) (string-width badge) (string-width status)))
         (root (dired-seek--shorten (dired-seek--printable
                                     (abbreviate-file-name dired-seek--root))
                                    (max 10 room))))
    (string-replace "%" "%%"
                    (concat badge (propertize root 'face 'dired-seek-root) status))))

(defun dired-seek--printable (string)
  "Return STRING with control characters replaced by visible symbols."
  (replace-regexp-in-string
   "[\0-\x1f\x7f]"
   (lambda (char)
     (let ((code (aref char 0)))
       (string (if (= code 127) ?␡ (+ #x2400 code)))))
   string t t))

(defun dired-seek--shorten (string width)
  "Return STRING cut in the middle to fit in WIDTH columns."
  (let ((total (string-width string)))
    (cond
     ((<= total width) string)
     ((< width 2) (if (= width 1) "…" ""))
     (t (let ((head (/ (1- width) 3)))
          (concat (truncate-string-to-width string head)
                  "…"
                  (truncate-string-to-width string total (- total (- width 1 head)))))))))

(defun dired-seek--shorten-name (name width)
  "Return NAME cut to fit in WIDTH columns, keeping the matching part."
  (let* ((case-fold-search t)
         (match (string-match (regexp-quote dired-seek--query) name))
         (end (and match (string-width (substring name 0 (match-end 0)))))
         (total (string-width name)))
    (cond
     ((<= total width) name)
     ;; neither end shows the match: start a little before it
     ((and match
           (> end (/ (1- width) 3))
           (< (string-width (substring name 0 match))
              (- total (- width 1 (/ (1- width) 3)))))
      (concat (if (> match 4) "…" "")
              (truncate-string-to-width (substring name (if (> match 4) (- match 3) 0))
                                        (max 1 (if (> match 4) (1- width) width))
                                        nil nil "…")))
     (t (dired-seek--shorten name width)))))

(defun dired-seek--highlight (name face)
  "Return NAME in FACE with the part matching the query emphasized."
  (let ((name (propertize name 'face face))
        (case-fold-search t))
    (when (string-match (regexp-quote dired-seek--query) name)
      (add-face-text-property (match-beginning 0) (match-end 0) 'dired-seek-match nil name))
    name))

(defun dired-seek--insert-line (path selected)
  "Insert the line showing PATH, highlighted if SELECTED.
Long paths lose the middle of their directories, so the name is
always in sight."
  (let* ((dirp (string-suffix-p "/" path))
         (bare (directory-file-name path))
         (room (max 8 (- (dired-seek--columns) (if dirp 7 6))))
         (name (dired-seek--shorten-name
                (dired-seek--printable (file-name-nondirectory bare)) room))
         (parent (dired-seek--shorten
                  (dired-seek--printable (or (file-name-directory bare) ""))
                  (max 0 (- room (string-width name)))))
         (start (point)))
    (insert (if selected (propertize " ❯ " 'face 'dired-seek-pointer) "   ")
            (if dirp
                (propertize "◆ " 'face 'dired-seek-dir-icon)
              (propertize "◇ " 'face 'dired-seek-file-icon))
            (propertize parent 'face 'dired-seek-parent)
            (dired-seek--highlight name (if dirp 'dired-seek-dir 'dired-seek-file))
            (if dirp (propertize "/" 'face 'dired-seek-parent) "")
            "\n")
    (when selected
      (add-face-text-property start (point) 'dired-seek-selection t))))

(defun dired-seek--window ()
  "Return the window showing the results, or nil."
  (and (buffer-live-p dired-seek--buffer)
       (get-buffer-window dired-seek--buffer t)))

(defun dired-seek--columns ()
  "Number of columns that fit in the results window."
  ;; not `window-max-chars-per-line': it selects the window, which moves
  ;; point while the rows are being inserted
  (if-let* ((window (dired-seek--window)))
      (let ((columns (/ (window-body-width window t)
                        (frame-char-width (window-frame window)))))
        ;; without a right fringe the last column shows the truncation mark
        (if (> (or (cadr (window-fringes window)) 0) 0) columns (1- columns)))
    80))

(defun dired-seek--rows ()
  "Number of matches that fit in the results window."
  (if-let* ((window (dired-seek--window)))
      (max 1 (if dired-seek--row-height
                 (/ (window-body-height window t) dired-seek--row-height)
               (window-body-height window)))
    40))

(defun dired-seek--measure-rows (window)
  "Update the row height from what WINDOW shows; return non-nil if it grew.
Symbols missing from the default font come from another one, which can
make rows taller than a normal line."
  (when (display-graphic-p (window-frame window))
    (let ((tallest (or dired-seek--row-height 1)))
      (with-current-buffer dired-seek--buffer
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (setq tallest (max tallest
                               (cdr (window-text-pixel-size
                                     window (point) (line-end-position)))))
            (forward-line 1))))
      (unless (eql tallest dired-seek--row-height)
        (setq dired-seek--row-height tallest)))))

(defun dired-seek--render ()
  "Redraw the results buffer; only the rows that fit are drawn."
  (when dired-seek--render-timer
    (cancel-timer dired-seek--render-timer)
    (setq dired-seek--render-timer nil))
  (setq dired-seek--last-render (float-time))
  (when (buffer-live-p dired-seek--buffer)
    (dired-seek--refresh-results)
    (let* ((results dired-seek--results)
           (rows (dired-seek--rows))
           (index (or (and dired-seek--selected
                           (seq-position results dired-seek--selected))
                      0)))
      (setq dired-seek--index index
            dired-seek--scroll (max 0 (min dired-seek--scroll index
                                           (max 0 (- (length results) rows)))))
      (when (>= index (+ dired-seek--scroll rows))
        (setq dired-seek--scroll (1+ (- index rows))))
      (with-current-buffer dired-seek--buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (cond
           ((string-empty-p dired-seek--query)
            (setq truncate-lines nil)
            (insert "\n" (propertize " lets play a game anon, type some file/directory name i'll find it !✿"
                                     'face 'dired-seek-dim)))
           ((and (null results) dired-seek--done (not dired-seek--stopped))
            (setq truncate-lines nil)
            (insert "\n" (propertize (format " Im done , nothing named “%s” down here, i lost anon(◞‸◟)   "
                                             dired-seek--query)
                                     'face 'dired-seek-dim)))
           (t
            (setq truncate-lines t)
            (seq-do-indexed
             (lambda (path i)
               (dired-seek--insert-line path (= (+ i dired-seek--scroll) index)))
             (take rows (nthcdr dired-seek--scroll results))))))
        (force-mode-line-update))
      (when-let* ((window (dired-seek--window)))
        (set-window-start window 1)
        (set-window-point window 1)
        (set-window-hscroll window 0)
        ;; rows turned out taller than assumed: fewer of them fit
        (when (and results (dired-seek--measure-rows window))
          (dired-seek--render))))))

(defun dired-seek--tick ()
  "Advance the spinner while a search runs."
  (when (and dired-seek--done (null dired-seek--prompt-window)
             dired-seek--spinner-timer)
    (cancel-timer dired-seek--spinner-timer)
    (setq dired-seek--spinner-timer nil))
  (unless dired-seek--done
    (setq dired-seek--spin (1+ dired-seek--spin))
    (when (buffer-live-p dired-seek--buffer)
      (with-current-buffer dired-seek--buffer
        (force-mode-line-update)))))

(defvar-keymap dired-seek-results-mode-map
  "C-n"     #'dired-seek-next
  "C-f"     #'dired-seek-next
  "<down>"  #'dired-seek-next
  "C-p"     #'dired-seek-previous
  "<up>"    #'dired-seek-previous
  "<next>"  #'dired-seek-page-down
  "<prior>" #'dired-seek-page-up
  "<remap> <forward-paragraph>"  #'dired-seek-forward-paragraph
  "<remap> <backward-paragraph>" #'dired-seek-backward-paragraph
  "RET"     #'dired-seek-open
  "DEL"     #'dired-seek-edit-delete
  "<remap> <self-insert-command>" #'dired-seek-edit-insert)

(define-derived-mode dired-seek-results-mode nil "Seek"
  "Major mode of the `dired-seek' results buffer.
The buffer outlives the prompt: RET opens the selected match, and
typing or deleting text continues the search."
  (setq-local header-line-format '((:eval (dired-seek--header)))
              buffer-read-only t
              truncate-lines t
              cursor-type nil
              cursor-in-non-selected-windows nil
              revert-buffer-function #'dired-seek--revert)
  ;; only the rows that fit are drawn, so redraw for the window it lands in
  (add-hook 'window-buffer-change-functions #'dired-seek--window-changed nil t)
  (add-hook 'window-size-change-functions #'dired-seek--window-changed nil t)
  (add-hook 'kill-buffer-hook #'dired-seek--forget nil t))

(defun dired-seek--window-changed (window)
  "Redraw the results if WINDOW is showing them."
  (when (eq (window-buffer window) dired-seek--buffer)
    (setq dired-seek--row-height nil)
    (dired-seek--render)))

;;;; Commands

(defun dired-seek--move (delta)
  "Move the selection by DELTA matches."
  (dired-seek--refresh-results)
  (when dired-seek--results
    (let ((index (max 0 (min (1- (length dired-seek--results))
                             (+ dired-seek--index delta)))))
      (setq dired-seek--selected (nth index dired-seek--results))
      (dired-seek--render))))

(defun dired-seek-next ()
  "Select the next match."
  (interactive)
  (dired-seek--move 1))

(defun dired-seek-previous ()
  "Select the previous match."
  (interactive)
  (dired-seek--move -1))

(defun dired-seek-forward-paragraph (&optional arg)
  "Move the selection down ARG blocks of `dired-seek-paragraph-rows' matches."
  (interactive "p")
  (dired-seek--move (* (or arg 1) dired-seek-paragraph-rows)))

(defun dired-seek-backward-paragraph (&optional arg)
  "Move the selection up ARG blocks of `dired-seek-paragraph-rows' matches."
  (interactive "p")
  (dired-seek-forward-paragraph (- (or arg 1))))

(defun dired-seek-page-down ()
  "Select the match one page further down."
  (interactive)
  (dired-seek--move (dired-seek--rows)))

(defun dired-seek-page-up ()
  "Select the match one page further up."
  (interactive)
  (dired-seek--move (- (dired-seek--rows))))

(defun dired-seek--selected-file ()
  "Return the absolute name of the selected match, and keep it selected."
  (setq dired-seek--selected (nth dired-seek--index dired-seek--results))
  (expand-file-name dired-seek--selected dired-seek--root))

(defun dired-seek-open ()
  "Go to the selected match from the results buffer."
  (interactive)
  (dired-seek--refresh-results)
  (unless dired-seek--results
    (user-error "Nothing to go to"))
  (dired-seek--visit (dired-seek--selected-file)))

(defun dired-seek-edit-insert ()
  "Continue the search, adding the typed character to the query."
  (interactive)
  (dired-seek--run (concat dired-seek--query (string last-command-event))))

(defun dired-seek-edit-delete ()
  "Continue the search, deleting the last character of the query."
  (interactive)
  (dired-seek--run (substring dired-seek--query 0 (max 0 (1- (length dired-seek--query))))))

(defun dired-seek-leave ()
  "Close the prompt and switch buffers, keeping the results buffer."
  (interactive)
  (setq dired-seek--leave this-original-command)
  (exit-minibuffer))

(defun dired-seek--revert (&rest _)
  "Search for the current query again, from scratch."
  (unless (string-empty-p dired-seek--query)
    (clrhash dired-seek--cache)
    (setq dired-seek--top-dirs nil
          dired-seek--entries nil
          dired-seek--dirty t)
    (dired-seek--launch dired-seek--query)
    (dired-seek--start-spinner)
    (dired-seek--render)))

(defun dired-seek-accept ()
  "Go to the selected match.
If nothing was found yet for what was just typed, wait for the first
levels to be searched (C-g gives up), so RET on a fresh query still
takes the best shallow match."
  (interactive)
  (dired-seek--set-query (string-trim (minibuffer-contents-no-properties)))
  (when dired-seek--input-timer
    (dired-seek--launch dired-seek--query))
  (let ((deadline (+ (float-time) 3)))
    (while (and (not dired-seek--done)
                (or (null dired-seek--entries) dired-seek--shallow)
                (< (float-time) deadline))
      (accept-process-output nil 0.02)))
  (dired-seek--render)
  (cond
   (dired-seek--results
    (setq dired-seek--chosen (dired-seek--selected-file))
    (exit-minibuffer))
   ((string-empty-p dired-seek--query) (minibuffer-message "Type something to seek"))
   ((not dired-seek--done) (minibuffer-message "Still seeking…"))
   (t (minibuffer-message "Nothing to go to"))))

(defvar-keymap dired-seek-minibuffer-map
  :parent minibuffer-local-map
  "C-n"     #'dired-seek-next
  "C-f"     #'dired-seek-next
  "<down>"  #'dired-seek-next
  "C-p"     #'dired-seek-previous
  "<up>"    #'dired-seek-previous
  "<next>"  #'dired-seek-page-down
  "<prior>" #'dired-seek-page-up
  "<remap> <forward-paragraph>"  #'dired-seek-forward-paragraph
  "<remap> <backward-paragraph>" #'dired-seek-backward-paragraph
  "RET"     #'dired-seek-accept
  "<remap> <previous-buffer>" #'dired-seek-leave
  "<remap> <next-buffer>"     #'dired-seek-leave)

(defun dired-seek--reset (root)
  "Forget everything and get ready to search below ROOT."
  (dired-seek--cancel)
  (setq dired-seek--root root
        dired-seek--top-dirs nil
        dired-seek--cache (make-hash-table :test #'equal)
        dired-seek--query ""
        dired-seek--search-query ""
        dired-seek--entries nil
        dired-seek--results nil
        dired-seek--dirty nil
        dired-seek--done t
        dired-seek--stopped nil
        dired-seek--truncated nil
        dired-seek--index 0
        dired-seek--scroll 0
        dired-seek--selected nil
        dired-seek--chosen nil
        dired-seek--spin 0)
  (dired-seek--set-found nil))

(defun dired-seek--close-if-left ()
  "Close the search once another window is selected (C-x o, a click...).
Otherwise the prompt stays open and nothing else can use the minibuffer."
  (when (and (window-live-p dired-seek--prompt-window)
             (not (eq (selected-window) dired-seek--prompt-window)))
    (abort-recursive-edit)))

(defun dired-seek--start-spinner ()
  "Animate the header until the search finishes."
  (unless dired-seek--spinner-timer
    (setq dired-seek--spinner-timer (run-with-timer 0.1 0.1 #'dired-seek--tick))))

(defun dired-seek--cancel ()
  "Stop every timer and find process."
  (dolist (timer (list dired-seek--input-timer dired-seek--render-timer
                       dired-seek--spinner-timer))
    (when timer (cancel-timer timer)))
  (setq dired-seek--input-timer nil
        dired-seek--render-timer nil
        dired-seek--spinner-timer nil)
  (dired-seek--kill-all))

(defun dired-seek--stop ()
  "Stop searching but keep what was found; continuing searches again."
  (dired-seek--cancel)
  (unless dired-seek--done
    (setq dired-seek--search-query ""
          dired-seek--done t
          dired-seek--stopped t))
  (dired-seek--render))

(defun dired-seek--forget ()
  "Stop everything and free the results when their buffer is killed."
  (when (eq (current-buffer) dired-seek--buffer)
    (dired-seek--cancel)
    (setq dired-seek--buffer nil
          dired-seek--cache nil
          dired-seek--top-dirs nil
          dired-seek--entries nil
          dired-seek--results nil)
    (dired-seek--set-found nil)))

(defun dired-seek--remember-in-window ()
  "Make the results the previous buffer of the selected window."
  (when (and (buffer-live-p dired-seek--buffer)
             (not (eq (window-buffer) dired-seek--buffer)))
    (set-window-prev-buffers
     nil (cons (with-current-buffer dired-seek--buffer
                 (list dired-seek--buffer (copy-marker 1) (copy-marker 1)))
               (assq-delete-all dired-seek--buffer (window-prev-buffers))))))

(defun dired-seek--visit (file)
  "Open FILE: Dired for directories, `find-file' for everything else."
  (if (file-directory-p file)
      (dired file)
    (find-file file)))

;;;###autoload
(defun dired-seek (&optional root)
  "Live search below ROOT for files and directories, then go to one.
The results replace the current window (the whole frame when
`dired-seek-fullscreen' is non-nil) and update as you type.
Their buffer stays around afterwards, so \\[previous-buffer] gets back to it.
ROOT defaults to the directory shown in Dired, or `default-directory';
with a prefix argument, ask for it."
  (interactive
   (list (if current-prefix-arg
             (read-directory-name "Seek from: ")
           (dired-seek--start-directory))))
  (dired-seek--check-prompt)
  (dired-seek--reset (file-name-as-directory
                      (expand-file-name (or root (dired-seek--start-directory)))))
  (setq dired-seek--buffer (with-current-buffer (get-buffer-create "*dired-seek*")
                             (dired-seek-results-mode)
                             ;; after the mode, or the global mode turns it back on
                             (display-line-numbers-mode -1)
                             (setq default-directory dired-seek--root)
                             (current-buffer)))
  (dired-seek--run ""))

(defun dired-seek--check-prompt ()
  "Signal an error if a minibuffer prompt is selected."
  (when (minibufferp)
    (user-error "Finish or quit (C-g) the current prompt first")))

(defun dired-seek--run (query)
  "Show the results and read the query, starting with QUERY."
  (dired-seek--check-prompt)
  (let ((config (current-window-configuration))
        (finished nil))
    (setq dired-seek--chosen nil
          dired-seek--leave nil)
    (unwind-protect
        (progn
          (when dired-seek-fullscreen
            (delete-other-windows))
          (switch-to-buffer dired-seek--buffer t t)
          (dired-seek--render)
          (dired-seek--start-spinner)
          (minibuffer-with-setup-hook
              (lambda ()
                (add-hook 'after-change-functions #'dired-seek--on-change nil t)
                (setq dired-seek--prompt-window (selected-window))
                (add-hook 'post-command-hook #'dired-seek--close-if-left)
                (dired-seek--on-change)
                (when dired-seek--stopped
                  (dired-seek--launch dired-seek--query)))
            (read-from-minibuffer (propertize "✿ seek: " 'face 'dired-seek-pointer)
                                  query dired-seek-minibuffer-map nil 'dired-seek-history))
          (setq finished t))
      (remove-hook 'post-command-hook #'dired-seek--close-if-left)
      (setq dired-seek--prompt-window nil)
      (unless finished
        (dired-seek--stop))
      (set-window-configuration config)
      (unless finished
        (dired-seek--remember-in-window)))
    ;; go through the results buffer, so it is one `previous-buffer' away
    (when (buffer-live-p dired-seek--buffer)
      (switch-to-buffer dired-seek--buffer nil t))
    (cond
     (dired-seek--chosen (dired-seek--visit dired-seek--chosen))
     (dired-seek--leave (call-interactively dired-seek--leave)))))

(provide 'dired-seek)
;;; dired-seek.el ends here
