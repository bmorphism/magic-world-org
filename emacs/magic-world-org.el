;;; magic-world-org.el --- Magic World (goblin.tools-style) in Org -*- lexical-binding: t; -*-

;; Local-first task breakdown UI for Org buffers.
;; Shells out to scripts/magic_world_mlx.py (MLX-LM) and inserts an Org checklist.

(require 'json)
(require 'subr-x)
(require 'cl-lib)

;; Optional UI: if transient is installed, expose a single popup menu
;; similar to the goblin.tools page (task + spice + model + action).
(declare-function transient-define-prefix "transient")

;; If this file ever gets byte-compiled, ensure the transient macros are
;; available at compile time (prevents partially-defined menus).
(eval-when-compile
  (require 'transient nil t))

(defgroup magic-world-org nil
  "Magic World task breakdown in Org."
  :group 'org)

(defun magic-world-org--clean-python-env ()
  "Return `process-environment' with PYTHONPATH and PYTHONHOME removed.
Prevents flox/nix system packages from shadowing the venv."
  (cl-remove-if (lambda (e)
                  (or (string-prefix-p "PYTHONPATH=" e)
                      (string-prefix-p "PYTHONHOME=" e)))
                process-environment))

(defun magic-world-org--walk-up-for (filename &optional start)
  "Walk up from START looking for FILENAME, return full path or nil."
  (let ((dir (or start default-directory)))
    (cl-block nil
      (while dir
        (let ((candidate (expand-file-name filename dir)))
          (when (file-exists-p candidate)
            (cl-return candidate)))
        (let ((parent (file-name-directory (directory-file-name dir))))
          (if (equal parent dir)
              (cl-return nil)
            (setq dir parent)))))))

(defun magic-world-org--resolve-python ()
  "Find .venv-mlx-lm/bin/python, checking `default-directory' first, then load path."
  (or (magic-world-org--walk-up-for ".venv-mlx-lm/bin/python" default-directory)
      (magic-world-org--walk-up-for
       ".venv-mlx-lm/bin/python"
       (file-name-directory (or load-file-name buffer-file-name "")))
      magic-world-org-python))

(defun magic-world-org--resolve-script ()
  "Find scripts/magic_world_mlx.py, checking `default-directory' first, then load path."
  (or (magic-world-org--walk-up-for "scripts/magic_world_mlx.py" default-directory)
      (magic-world-org--walk-up-for
       "scripts/magic_world_mlx.py"
       (file-name-directory (or load-file-name buffer-file-name "")))
      magic-world-org-script))

(defcustom magic-world-org-python "python3"
  "Fallback Python for Magic World. Normally auto-detected from .venv-mlx-lm."
  :type 'string)

(defcustom magic-world-org-script "magic_world_mlx.py"
  "Fallback path to magic_world_mlx.py. Normally auto-detected."
  :type 'string)

(defcustom magic-world-org-default-model "mlx-community/Llama-3.2-1B-Instruct-4bit"
  "Default MLX model repo id."
  :type 'string)

(defcustom magic-world-org-default-spice 3
  "Default spiciness (1-5)."
  :type 'integer)

(defcustom magic-world-org-default-max-tokens 900
  "Default max tokens for generation."
  :type 'integer)

(defcustom magic-world-org-roam-directory nil
  "Directory to create org-roam notes in (nil means: use `org-roam-directory` if available, else ~/org-roam/)."
  :type '(choice (const :tag "Auto" nil) directory))

(defcustom magic-world-org-temp 0.2
  "Sampling temperature."
  :type 'number)

(defcustom magic-world-org-top-p 0.9
  "Nucleus sampling top_p."
  :type 'number)

(defcustom magic-world-org-store-settings-in-properties t
  "If non-nil, store model/spice/task in Org properties for refresh."
  :type 'boolean)

(defvar magic-world-org--last-task ""
  "Last task entered via UI.")

(defvar magic-world-org--last-spice magic-world-org-default-spice
  "Last spice used via UI.")

(defvar magic-world-org--last-model magic-world-org-default-model
  "Last model used via UI.")

(defun magic-world-org--assert-exec ()
  (let ((py (magic-world-org--resolve-python))
        (sc (magic-world-org--resolve-script)))
    (unless (file-exists-p py)
      (user-error "Missing python: %s (create .venv-mlx-lm with: python3 -m venv .venv-mlx-lm && .venv-mlx-lm/bin/pip install -r requirements.txt)" py))
    (unless (file-exists-p sc)
      (user-error "Missing script: %s" sc))))

(defun magic-world-org--call-json (task spice model)
  "Return parsed JSON object from generator for TASK."
  (magic-world-org--assert-exec)
  (let ((python (magic-world-org--resolve-python))
        (script (magic-world-org--resolve-script))
        (process-environment (magic-world-org--clean-python-env)))
    (with-temp-buffer
      (insert task)
      (let ((args (list script
                        "--format" "json"
                        "--spice" (number-to-string spice)
                        "--model" model
                        "--max-tokens" (number-to-string magic-world-org-default-max-tokens)
                        "--temp" (number-to-string magic-world-org-temp)
                        "--top-p" (number-to-string magic-world-org-top-p)))
            (errfile (make-temp-file "magic-world-org-stderr-" nil ".log")))
        (unwind-protect
            (let ((exit (apply
                         #'call-process-region
                         (point-min)
                         (point-max)
                         python
                         nil
                         (list t errfile)
                         nil
                         args)))
            (unless (equal exit 0)
              (let ((stderr (when (file-exists-p errfile)
                              (with-temp-buffer
                                (insert-file-contents errfile)
                                (buffer-string))))
                    (stdout (buffer-string)))
                (user-error "Magic World failed (exit %s)\n\nstdout:\n%s\n\nstderr:\n%s"
                            exit stdout (or stderr "")))))
        (ignore-errors (delete-file errfile))))
    (let* ((raw (buffer-string))
           ;; The generator may emit non-JSON status text (e.g. model fetch progress).
           ;; Extract the first JSON object from the output.
           (start (string-match "{" raw)))
      (unless start
        (user-error "Magic World produced no JSON.\n\nOutput:\n%s" raw))
      (let ((depth 0)
            (end nil)
            (i start))
        (while (and (< i (length raw)) (not end))
          (pcase (aref raw i)
            (?{ (setq depth (1+ depth)))
            (?} (setq depth (1- depth))
                (when (= depth 0) (setq end (1+ i)))))
          (setq i (1+ i)))
        (unless end
          (user-error "Magic World produced incomplete JSON.\n\nOutput:\n%s" raw))
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-false nil)
              (json-null nil))
          (json-read-from-string (substring raw start end))))))))

(defun magic-world-org--cached-models ()
  (magic-world-org--assert-exec)
  (let ((process-environment (magic-world-org--clean-python-env)))
    (with-temp-buffer
      (let ((exit (process-file (magic-world-org--resolve-python) nil t nil
                                (magic-world-org--resolve-script) "--list-models")))
        (if (equal exit 0)
            (split-string (string-trim (buffer-string)) "\n" t)
          nil)))))

(defun magic-world-org--read-spice ()
  (let* ((choices '("1" "2" "3" "4" "5"))
         (s (completing-read
             (format "Spice (1-5, default %d): " magic-world-org-default-spice)
             choices nil t nil nil (number-to-string magic-world-org-default-spice))))
    (string-to-number s)))

(defun magic-world-org--read-model ()
  (let* ((models (magic-world-org--cached-models))
         (default magic-world-org-default-model)
         (prompt (format "Model (default %s): " default)))
    (if (and models (member default models))
        (completing-read prompt models nil t nil nil default)
      (read-string prompt nil nil default))))

(defun magic-world-org--insert-checklist (steps)
  (dolist (step steps)
    (let* ((text (string-trim (or (alist-get 'text step) "")))
           (note (alist-get 'note step))
           (substeps (alist-get 'substeps step)))
      (when (string-empty-p text)
        (setq text "Step"))
      (insert (format "- [ ] %s\n" text))
      (when (and note (stringp note) (not (string-empty-p (string-trim note))))
        (insert (format "  - Note: %s\n" (string-trim note))))
      (when (listp substeps)
        (dolist (ss substeps)
          (let ((sst (string-trim (or (alist-get 'text ss) ""))))
            (unless (string-empty-p sst)
              (insert (format "  - [ ] %s\n" sst)))))))))

(defun magic-world-org--props-get (key)
  (when (derived-mode-p 'org-mode)
    (org-entry-get (point) key t)))

(defun magic-world-org--props-put (key val)
  (when (and magic-world-org-store-settings-in-properties
             (derived-mode-p 'org-mode))
    (org-entry-put (point) key val)))

(defun magic-world-org--heading-text ()
  (string-trim
   (or (magic-world-org--props-get "MAGIC_WORLD_MORPHISM")
       (nth 4 (org-heading-components))
       "")))

(defun magic-world-org--read-spice-maybe (prompt default)
  (let* ((choices '("1" "2" "3" "4" "5"))
         (s (completing-read prompt choices nil t nil nil (number-to-string default))))
    (string-to-number s)))

(defun magic-world-org--read-model-maybe (prompt default)
  (let ((models (magic-world-org--cached-models)))
    (if (and models (member default models))
        (completing-read prompt models nil t nil nil default)
      (read-string prompt nil nil default))))

(defun magic-world-org--delete-subtree-body ()
  "Delete everything inside the current heading, leaving the heading and properties."
  (save-excursion
    (org-back-to-heading t)
    (let ((start (progn
                   (forward-line 1)
                   (when (looking-at-p "^[ \t]*:PROPERTIES:")
                     (re-search-forward "^[ \t]*:END:[ \t]*$" nil t)
                     (forward-line 1))
                   (point)))
          (end (progn (org-end-of-subtree t t) (point))))
      (when (< start end)
        (delete-region start end)
        (goto-char start)))))

(defun magic-world-org--goto-subtree-body-start ()
  "Move point to where checklist content should be inserted for this heading."
  (org-back-to-heading t)
  (forward-line 1)
  (when (looking-at-p "^[ \t]*:PROPERTIES:")
    (re-search-forward "^[ \t]*:END:[ \t]*$" nil t)
    (forward-line 1)))

(defun magic-world-org--ui-read-task ()
  (interactive)
  (setq magic-world-org--last-task
        (read-string "Task: " (when (use-region-p)
                                (buffer-substring-no-properties (region-beginning) (region-end)))))
  magic-world-org--last-task)

(defun magic-world-org--ui-read-spice ()
  (interactive)
  (setq magic-world-org--last-spice (magic-world-org--read-spice))
  magic-world-org--last-spice)

(defun magic-world-org--ui-read-model ()
  (interactive)
  (setq magic-world-org--last-model (magic-world-org--read-model))
  magic-world-org--last-model)

(defun magic-world-org--ui-insert ()
  (interactive)
  (magic-world-org-insert magic-world-org--last-task magic-world-org--last-spice magic-world-org--last-model))

(defun magic-world-org--ui-roam-new ()
  (interactive)
  (magic-world-org-roam-new magic-world-org--last-task magic-world-org--last-spice magic-world-org--last-model))

(defun magic-world-org--transient-available-p ()
  (require 'transient nil t))

;; Define the transient UI only after transient is loaded, to avoid
;; partial-load edge cases. We also force `require` here so calling the menu
;; always happens in a session where transient's command registry is ready.
(with-eval-after-load 'transient
  (when (magic-world-org--transient-available-p)
    (transient-define-suffix magic-world-org-set-task ()
      "Set task text."
      (interactive)
      (magic-world-org--ui-read-task))

    (transient-define-suffix magic-world-org-set-spice ()
      "Set spiciness."
      (interactive)
      (magic-world-org--ui-read-spice))

    (transient-define-suffix magic-world-org-set-model ()
      "Set model."
      (interactive)
      (magic-world-org--ui-read-model))

    (transient-define-prefix magic-world-org-menu ()
      "Magic World"
      [["Inputs"
        ("t" "Task" magic-world-org-set-task)
        ("s" "Spice" magic-world-org-set-spice)
        ("m" "Model" magic-world-org-set-model)]
       ["Actions"
        ("i" "Insert here" magic-world-org--ui-insert)
        ("r" "New org-roam note" magic-world-org--ui-roam-new)]])))

(defun magic-world-org--slugify (s)
  (let* ((s (downcase (string-trim s)))
         (s (replace-regexp-in-string "[^a-z0-9]+" "-" s))
         (s (replace-regexp-in-string "^-+" "" s))
         (s (replace-regexp-in-string "-+$" "" s)))
    (if (string-empty-p s) "magic-world" s)))

;;;###autoload
(defun magic-world-org-insert (task spice model)
  "Insert a Magic World breakdown as an Org subtree at point.

TASK is the natural language task.
SPICE is 1-5.
MODEL is an MLX model repo id (e.g. mlx-community/Qwen3-4B-4bit)."
  (interactive
   (list (read-string "Task: " (when (use-region-p)
                                (buffer-substring-no-properties (region-beginning) (region-end))))
         (magic-world-org--read-spice)
         (magic-world-org--read-model)))
  (unless (derived-mode-p 'org-mode)
    (user-error "Not an Org buffer"))
  (let* ((plan (magic-world-org--call-json task spice model))
         (title (string-trim (or (alist-get 'title plan) task)))
         (steps (alist-get 'steps plan)))
    (unless (listp steps)
      (user-error "Bad plan: missing steps"))
    (org-insert-heading-respect-content)
    (insert title)
    (insert "\n")
    (magic-world-org--insert-checklist steps)
    (when (use-region-p)
      (delete-region (region-beginning) (region-end)))))

;;;###autoload
(defun magic-world-org-refresh-at-point (&optional force-prompt)
  "Regenerate the checklist under the current Org heading.

Uses heading text or MAGIC_WORLD_MORPHISM property as the task.
If MAGIC_WORLD_MODEL / MAGIC_WORLD_SPICE properties are set, reuse them.
With prefix argument FORCE-PROMPT, always prompt for model/spice/task."
  (interactive "P")
  (unless (derived-mode-p 'org-mode)
    (user-error "Not an Org buffer"))
  (save-excursion
    (org-back-to-heading t)
    (let* ((task0 (magic-world-org--heading-text))
           (task (if force-prompt
                     (read-string "Task: " task0)
                   task0))
           (spice0 (or (when-let ((s (magic-world-org--props-get "MAGIC_WORLD_SPICE")))
                         (ignore-errors (string-to-number s)))
                       magic-world-org-default-spice))
           (spice (if force-prompt
                      (magic-world-org--read-spice-maybe
                       (format "Spice (1-5, default %d): " spice0) spice0)
                    spice0))
           (model0 (or (magic-world-org--props-get "MAGIC_WORLD_MODEL")
                       magic-world-org-default-model))
           (model (if force-prompt
                      (magic-world-org--read-model-maybe
                       (format "Model (default %s): " model0) model0)
                    model0)))
      (when (string-empty-p (string-trim task))
        (user-error "No task found (heading is empty)."))
      (magic-world-org--props-put "MAGIC_WORLD_MORPHISM" task)
      (magic-world-org--props-put "MAGIC_WORLD_SPICE" (number-to-string spice))
      (magic-world-org--props-put "MAGIC_WORLD_MODEL" model)
      (let* ((plan (magic-world-org--call-json task spice model))
             (steps (alist-get 'steps plan)))
        (unless (listp steps)
          (user-error "Bad plan: missing steps"))
        (magic-world-org--delete-subtree-body)
        (magic-world-org--goto-subtree-body-start)
        (magic-world-org--insert-checklist steps)
        (save-buffer)))))

;;;###autoload
(defun magic-world-org-roam-new (task spice model)
  "Create a new org-roam note containing a Magic World breakdown."
  (interactive
   (list (read-string "Task: " (when (use-region-p)
                                (buffer-substring-no-properties (region-beginning) (region-end))))
         (magic-world-org--read-spice)
         (magic-world-org--read-model)))
  (let* ((plan (magic-world-org--call-json task spice model))
         (title (string-trim (or (alist-get 'title plan) task)))
         (steps (alist-get 'steps plan))
         (dir (cond
               ((and magic-world-org-roam-directory (file-directory-p magic-world-org-roam-directory))
                (expand-file-name magic-world-org-roam-directory))
               ((and (boundp 'org-roam-directory) (stringp org-roam-directory))
                (expand-file-name org-roam-directory))
               (t (expand-file-name "~/org-roam/"))))
         (fname (format "%s-%s.org"
                        (format-time-string "%Y%m%d%H%M%S")
                        (magic-world-org--slugify title)))
         (path (expand-file-name fname dir)))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (find-file path)
    (when (= (buffer-size) 0)
      (insert "#+title: " title "\n")
      (insert "#+created: " (format-time-string "[%Y-%m-%d %a %H:%M]") "\n\n")
      (insert "* " title "\n")
      (magic-world-org--insert-checklist steps))
    (save-buffer)))

(provide 'magic-world-org)
;;; magic-world-org.el ends here
