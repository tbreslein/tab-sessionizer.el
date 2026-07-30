;;; tab-sessionizer.el --- Project-based tab switching -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; A minimalist project/tab switcher inspired by tmux-sessionizer.
;; Register project sources (fixed paths or directory trees), pick one with
;; completion, and switch to an existing tab or create a new one.  Bare git
;; repositories are expanded into their worktrees.  Called with an argument,
;; it opens a given path or runs a function in a dedicated tab.

;;; Code:

(require 'cl-lib)
(require 'dired)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'tab-bar)

(defgroup tab-sessionizer nil
  "Project-based tab switching."
  :group 'convenience)

(defcustom tab-sessionizer-sources nil
  "Sources for `tab-sessionizer'.

Each source is either a fixed path string or a cons cell (BASE . DEPTH).
DEPTH is the number of subdirectory levels to include under BASE:
  0 = BASE itself
  1 = immediate subdirectories
  2 = two levels of subdirectories, etc.
Directories that do not exist are silently skipped."
  :type '(repeat (choice (string :tag "Fixed path")
                         (cons :tag "Directory with depth"
                               (string :tag "Base directory")
                               (integer :tag "Max depth"))))
  :group 'tab-sessionizer)

(defun tab-sessionizer--git-common-dir (path)
  "Return the git common directory for PATH, or nil if not a git repo."
  (let ((default-directory path))
    (with-temp-buffer
      (when (eq 0 (call-process "git" nil t nil "rev-parse" "--git-common-dir"))
        (expand-file-name (string-trim (buffer-string)))))))

(defun tab-sessionizer--git-bare-p (path)
  "Return t if PATH is a bare git repository."
  (let ((default-directory path))
    (with-temp-buffer
      (when (eq 0 (call-process "git" nil t nil "rev-parse" "--is-bare-repository"))
        (string= "true" (string-trim (buffer-string)))))))

(defun tab-sessionizer--parse-worktrees (output)
  "Parse `git worktree list --porcelain' OUTPUT into a list of plists."
  (let ((blocks (split-string output "\n\n+"))
        (result nil))
    (dolist (block blocks)
      (unless (string-blank-p block)
        (let ((lines (split-string block "\n"))
              (worktree-path nil)
              (bare nil)
              (branch nil))
          (dolist (line lines)
            (cond
             ((string-prefix-p "worktree " line)
              (setq worktree-path (substring line 9)))
             ((string= line "bare")
              (setq bare t))
             ((string-prefix-p "branch " line)
              (setq branch (file-name-nondirectory line)))))
          (when worktree-path
            (push (list :path worktree-path :bare bare :branch branch) result)))))
    (nreverse result)))

(defun tab-sessionizer--git-worktrees (path)
  "Return worktree plists for the git repository at PATH."
  (let ((default-directory path))
    (with-temp-buffer
      (when (eq 0 (call-process "git" nil t nil "worktree" "list" "--porcelain"))
        (tab-sessionizer--parse-worktrees (string-trim (buffer-string)))))))

(defun tab-sessionizer--project-name (path)
  "Return the project name for PATH."
  (let ((git-common-dir (tab-sessionizer--git-common-dir path)))
    (if git-common-dir
        (if (tab-sessionizer--git-bare-p git-common-dir)
            (file-name-base git-common-dir)
          (file-name-nondirectory
           (directory-file-name
            (file-name-directory git-common-dir))))
      (file-name-nondirectory (directory-file-name (abbreviate-file-name path))))))

(defun tab-sessionizer--abbreviate-path (path)
  "Return PATH abbreviated with `~' for the home directory."
  (abbreviate-file-name (expand-file-name path)))

(defun tab-sessionizer--path-equal-p (a b)
  "Return t if A and B refer to the same directory."
  (and a b
       (string= (directory-file-name (expand-file-name a))
                (directory-file-name (expand-file-name b)))))

(defun tab-sessionizer--expand-directory (dir)
  "Return a list of records for DIR.
If DIR is a bare git repo, include it and its worktrees."
  (let ((abs (expand-file-name dir)))
    (if (tab-sessionizer--git-bare-p abs)
        (let ((records nil))
          (push (list :path abs :type 'bare) records)
          (dolist (wt (tab-sessionizer--git-worktrees abs))
            (let ((wt-path (plist-get wt :path)))
              (when (and wt-path
                         (file-directory-p wt-path)
                         (not (plist-get wt :bare))
                         (not (file-equal-p wt-path abs)))
                (push (list :path wt-path
                            :type 'worktree
                            :branch (or (plist-get wt :branch) "detached"))
                      records))))
          (nreverse records))
      (list (list :path abs
                  :type (if (tab-sessionizer--git-common-dir abs) 'repo 'plain))))))

(defun tab-sessionizer--expand-directory-tree (base depth)
  "Return records for BASE and its subdirectories up to DEPTH levels."
  (let ((records nil))
    (when (file-directory-p base)
      (dolist (entry (directory-files base t))
        (let ((name (file-name-nondirectory entry)))
          (when (and (file-directory-p entry)
                     (not (member name '("." "..")))
                     (not (string-prefix-p "." name)))
            (setq records (append records (tab-sessionizer--expand-directory entry)))
            (when (> depth 1)
              (setq records (append records
                                     (tab-sessionizer--expand-directory-tree entry (1- depth)))))))))
    records))

(defun tab-sessionizer--expand-source (source)
  "Expand a single SOURCE into a list of records."
  (cond
   ((stringp source)
    (let ((abs (expand-file-name source)))
      (when (file-directory-p abs)
        (tab-sessionizer--expand-directory abs))))
   ((consp source)
    (let ((base (expand-file-name (car source)))
          (depth (cdr source)))
      (when (file-directory-p base)
        (if (<= depth 0)
            (tab-sessionizer--expand-directory base)
          (tab-sessionizer--expand-directory-tree base depth)))))
   (t nil)))

(defun tab-sessionizer--collect-records ()
  "Collect all project records from `tab-sessionizer-sources'."
  (let ((records nil))
    (dolist (source tab-sessionizer-sources)
      (setq records (append records (tab-sessionizer--expand-source source))))
    (cl-delete-duplicates records
                          :key (lambda (r) (plist-get r :path))
                          :test #'string=
                          :from-end t)))

(defun tab-sessionizer--suffix (record)
  "Return the bracket suffix for RECORD, or nil if none."
  (pcase (plist-get record :type)
    ('bare "[bare]")
    ('worktree (format "[%s]" (or (plist-get record :branch) "detached")))
    (_ nil)))

(defun tab-sessionizer--choice-string (record)
  "Return the picker string for RECORD."
  (let ((suffix (tab-sessionizer--suffix record)))
    (concat (tab-sessionizer--abbreviate-path (plist-get record :path))
            (when suffix (concat " " suffix)))))

(defun tab-sessionizer--tab-name (record)
  "Return the tab name for RECORD."
  (let ((suffix (tab-sessionizer--suffix record)))
    (concat (tab-sessionizer--project-name (plist-get record :path))
            (when suffix (concat " " suffix)))))

(defun tab-sessionizer--tab-candidates ()
  "Return an alist of (display . candidate) for existing tabs."
  (let ((tabs (tab-bar-tabs))
        (index 1)
        (result nil))
    (dolist (tab tabs)
      (let ((name (alist-get 'name tab)))
        (when name
          (push (cons name
                      (list :kind 'tab
                            :index index
                            :path (alist-get 'tab-sessionizer-path tab)))
                result))
        (setq index (1+ index))))
    (nreverse result)))

(defun tab-sessionizer--project-candidates ()
  "Return an alist of (choice-string . candidate) for registered projects."
  (let ((records (tab-sessionizer--collect-records))
        (result nil))
    (dolist (record records)
      (push (cons (tab-sessionizer--choice-string record)
                  (list :kind 'project :record record))
            result))
    (nreverse result)))

(defun tab-sessionizer--deduplicate-projects (project-candidates tab-candidates)
  "Remove PROJECT-CANDIDATES already open in TAB-CANDIDATES.
Match by stored path when available; fall back to the tab name so
manually-created or restored tabs still hide their project entry."
  (let ((tab-paths (mapcar (lambda (c) (plist-get (cdr c) :path)) tab-candidates))
        (tab-names (mapcar #'car tab-candidates)))
    (seq-remove (lambda (c)
                  (let* ((record (plist-get (cdr c) :record))
                         (path (plist-get record :path)))
                    (or (seq-find (lambda (tp)
                                    (tab-sessionizer--path-equal-p path tp))
                                  tab-paths)
                        ;; ponytail: name match is a heuristic fallback for tabs
                        ;; without a stored `tab-sessionizer-path' (e.g. restored
                        ;; sessions). Switch to path extraction from tab window
                        ;; state if two projects ever share the same display name.
                        (member (tab-sessionizer--tab-name record) tab-names))))
                project-candidates)))

(defun tab-sessionizer--find-tab-index (path)
  "Return the 1-based index of the tab whose `tab-sessionizer-path' is PATH."
  (let ((tabs (tab-bar-tabs))
        (index 1))
    (catch 'found
      (dolist (tab tabs)
        (when (tab-sessionizer--path-equal-p path (alist-get 'tab-sessionizer-path tab))
          (throw 'found index))
        (setq index (1+ index)))
      nil)))

(defun tab-sessionizer--set-current-tab-path (path)
  "Store PATH on the current tab's `tab-sessionizer-path' property."
  (let ((tab (tab-bar--current-tab)))
    (setf (alist-get 'tab-sessionizer-path tab) path)))

(defun tab-sessionizer--create-tab (record &optional file)
  "Create a new tab for RECORD and switch to its project or directory.
If FILE is non-nil, open that file instead of prompting with
`project-switch-project' or falling back to `dired'."
  (unless tab-bar-mode
    (tab-bar-mode 1))
  (tab-bar-new-tab)
  (tab-bar-rename-tab (tab-sessionizer--tab-name record))
  (let ((path (plist-get record :path))
        (type (plist-get record :type)))
    (tab-sessionizer--set-current-tab-path path)
    (cond (file (find-file (expand-file-name file path)))
          ((and (not (eq type 'bare))
                (project-current nil path))
           (project-switch-project path))
          (t (dired path)))))

(defun tab-sessionizer--dispatch (candidate)
  "Switch to or create a tab for CANDIDATE."
  (pcase (plist-get candidate :kind)
    ('tab (tab-bar-select-tab (plist-get candidate :index)))
    ('project (let* ((record (plist-get candidate :record))
                     (path (plist-get record :path))
                     (tab-index (tab-sessionizer--find-tab-index path)))
                (if tab-index
                    (tab-bar-select-tab tab-index)
                  (tab-sessionizer--create-tab record))))
    (_ (error "Unknown tab-sessionizer candidate kind"))))

(defun tab-sessionizer--function-name (fn)
  "Return a display name for function FN."
  (cond
   ((symbolp fn) (symbol-name fn))
   ((subrp fn) (or (subr-name fn) "<function>"))
   (t "<function>")))

(defun tab-sessionizer--function-tab-name (fn)
  "Return the tab name for a function tab running FN."
  (concat "[fn] " (tab-sessionizer--function-name fn)))

(defun tab-sessionizer--find-function-tab-index (fn)
  "Return the 1-based index of the tab whose function is FN."
  (let ((tabs (tab-bar-tabs))
        (index 1))
    (catch 'found
      (dolist (tab tabs)
        (when (eq fn (alist-get 'tab-sessionizer-function tab))
          (throw 'found index))
        (setq index (1+ index)))
      nil)))

(defun tab-sessionizer--create-function-tab (fn)
  "Create a new tab, name it after FN, and run FN."
  (unless tab-bar-mode
    (tab-bar-mode 1))
  (tab-bar-new-tab)
  (tab-bar-rename-tab (tab-sessionizer--function-tab-name fn))
  (let ((tab (tab-bar--current-tab)))
    (setf (alist-get 'tab-sessionizer-function tab) fn))
  (funcall fn))

(defun tab-sessionizer--open-path (path &optional file)
  "Open directory PATH in a tab, creating one if needed.
If FILE is non-nil, open it in the new tab."
  (let* ((expanded (expand-file-name path))
         (record (list :path expanded :type 'plain))
         (tab-index (tab-sessionizer--find-tab-index expanded)))
    (if tab-index
        (tab-bar-select-tab tab-index)
      (unless (file-directory-p expanded)
        (error "Not a directory: %s" expanded))
      (tab-sessionizer--create-tab record file))))

(defun tab-sessionizer--open-function (fn)
  "Open a tab running function FN, creating one if needed."
  (let ((tab-index (tab-sessionizer--find-function-tab-index fn)))
    (if tab-index
        (tab-bar-select-tab tab-index)
      (tab-sessionizer--create-function-tab fn))))

(defun tab-sessionizer--interactive ()
  "Show the interactive project/tab picker."
  (when (null tab-sessionizer-sources)
    (error "No tab-sessionizer sources configured; set `tab-sessionizer-sources'"))
  (let* ((tab-candidates (tab-sessionizer--tab-candidates))
         (project-candidates (sort (tab-sessionizer--project-candidates)
                                   (lambda (a b) (string< (car a) (car b)))))
         (candidates (append tab-candidates
                             (tab-sessionizer--deduplicate-projects project-candidates tab-candidates)))
         (selected (completing-read "Project/tab: " candidates nil t)))
    (when selected
      (tab-sessionizer--dispatch (cdr (assoc selected candidates))))))

;;;###autoload
(defun tab-sessionizer (&optional arg file)
  "Switch to an existing project tab or create a new one.
With no ARG, show the interactive picker.
With a string ARG, treat it as an absolute directory path and open it.
When FILE is non-nil, open it inside the directory given by string ARG.
With a function ARG, create a tab named after the function and run it.
Function tabs are named \"[fn] FUNCTION-NAME\" so they do not collide
with project paths."
  (interactive)
  (cond
   ((null arg) (tab-sessionizer--interactive))
   ((stringp arg) (tab-sessionizer--open-path arg file))
   ((functionp arg) (tab-sessionizer--open-function arg))
   (t (error "Invalid tab-sessionizer argument: %S" arg))))

(provide 'tab-sessionizer)
;;; tab-sessionizer.el ends here
