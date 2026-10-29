;;; bloom-capture.el --- The Android app's capture flow -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Bloom 1.11's capture, under the design runtime, over Emacs's own
;; `org-capture-templates':
;;
;; - the "Capture to…" sheet over Notebooks, one row per template with its
;;   monogram tile, its file and where entries land;
;; - a prompt dialog for the template's `%^{NAME}' fields;
;; - the capture editor: the template expanded by Org, in Bloom's raw Org
;;   field, under a bar showing where the entry will land, and Save.
;;
;; Org owns templates, expansion and placement.  The editor's text is
;; filed by `ebp-org-capture-file' exactly as typed: Org places it at the
;; template's target with the template's properties and never reads it as
;; template source.  With a single template the sheet is skipped, as the
;; app skips it.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-capture)
(require 'ebp-org)
(require 'ebp-sync)
(require 'jetpacs-widgets)
(require 'jetpacs-design)
(require 'jetpacs-design-profiles)
(require 'jetpacs-dialog-slot)
(require 'jetpacs-dates)
(require 'bloom-core)
(require 'bloom-design)
(require 'bloom-library)
(require 'bloom-read)
(require 'bloom-edit)

(declare-function jetpacs-app-defer-refresh "jetpacs-apps" (&optional params))
(declare-function jetpacs-chrome-push-screen "jetpacs-chrome" (surface-or-owner id builder))
(declare-function jetpacs-chrome-pop-screen "jetpacs-chrome" (surface-or-owner))
(declare-function jetpacs-flow-continue "jetpacs-surfaces" (fn))
(declare-function jetpacs-shell-notify "jetpacs-shell" (text &optional surface-or-owner &rest keys))
(declare-function jetpacs-client "jetpacs-connect")
(declare-function jetpacs-defaction "jetpacs-surfaces")
(declare-function jetpacs-undefaction "jetpacs-surfaces" (name))

(define-error 'bloom-capture-no-heading "The capture has no heading text")

(defvar bloom-capture--picker nil
  "Non-nil while the \"Capture to…\" sheet is up over Notebooks.")

(defvar bloom-capture--draft nil
  "The capture being edited, or nil.
A plist of the template's :key and :name, its :initial text and the
editor :buffer.")

(defconst bloom-capture--screen-id "bloom-capture"
  "The editor screen's id on Bloom's surface.")

(defconst bloom-capture--verbs
  '("bloom.capture.open" "bloom.capture.close" "bloom.capture.pick"
    "bloom.capture.manage" "bloom.capture.save" "bloom.capture.discard")
  "Action names owned by the capture flow.")

;;;; Templates

(defun bloom-capture-templates ()
  "Return the selectable Org capture templates as plists.
Each has :key, :name, :type, :target and :prompts, the `%^{NAME}' fields
the editor cannot hold."
  (cl-loop
   for entry in org-capture-templates
   when (> (length entry) 4)
   collect (list :key (nth 0 entry) :name (nth 1 entry) :type (nth 2 entry)
                 :target (nth 3 entry)
                 :prompts (remove "Headline"
                                  (ebp-org-capture-prompts
                                   (let ((tmpl (nth 4 entry))) (if (stringp tmpl) tmpl "")))))))

(defun bloom-capture--template (key)
  "Return the capture template with KEY, or nil."
  (cl-find key (bloom-capture-templates) :key (lambda (tm) (plist-get tm :key)) :test #'equal))

(defun bloom-capture--file-label (file)
  "Return FILE as the app names a target: its path in the vault."
  (let ((file (org-capture-expand-file file)))
    (if (and (stringp file) org-directory
             (file-in-directory-p file org-directory))
        (file-relative-name file org-directory)
      (file-name-nondirectory (or file "")))))

(defun bloom-capture--entry (key)
  "Return KEY's raw `org-capture-templates' entry."
  (assoc key org-capture-templates))

(defun bloom-capture--placement (template)
  "Return TEMPLATE's target as (FILE TRAIL KIND).
FILE is the vault path, TRAIL the headings under it, and KIND one of
`top', `bottom', `first', `last', `datetree' or `custom'."
  (let* ((entry (bloom-capture--entry (plist-get template :key)))
         (target (plist-get template :target))
         (prepend (plist-get (nthcdr 5 entry) :prepend)))
    (pcase target
      (`(file ,file) (list (bloom-capture--file-label file) nil (if prepend 'top 'bottom)))
      (`(file+headline ,file ,heading)
       (list (bloom-capture--file-label file) (list heading) (if prepend 'first 'last)))
      (`(file+olp ,file . ,olp)
       (list (bloom-capture--file-label file) olp (if prepend 'first 'last)))
      (`(file+olp+datetree ,file . ,olp)
       (list (bloom-capture--file-label file) olp 'datetree))
      (`(file+datetree ,file . ,_) (list (bloom-capture--file-label file) nil 'datetree))
      (_ (list nil nil 'custom)))))

(defun bloom-capture--describe (kind)
  "Return the picker's words for placement KIND."
  (pcase kind
    ('top "top of file") ('bottom "bottom of file") ('first "first child")
    ('last "last child") ('datetree "datetree") (_ "custom target")))

;;;; The sheet

(defun bloom-capture--text (role text &optional ink)
  "Return TEXT in capture text ROLE, optionally in INK."
  (bloom-read--text (concat "capture-" role) text ink))

(defun bloom-capture--line (role text ink)
  "Return TEXT in capture text ROLE and INK, kept on one line."
  (jetpacs-design-styled
   (list (concat "bloom.t.capture-" role) (concat "bloom.fg." ink))
   (list (jetpacs-text text :max-lines 1))))

(defun bloom-capture--tile (template)
  "Return TEMPLATE's monogram tile with the app's add badge.
The app's own templates wear the accent tile; Org's carry no color.  The
badge overhangs the tile's corner, so the box keeps the tile's 44 dp."
  (jetpacs-with-attrs
   (jetpacs-box
    (jetpacs-design-styled
     (list "bloom.capture.tile" "bloom.tile.accent" "bloom.tile-edge.accent")
     (list (jetpacs-box (bloom-read--text "monogram"
                                          (bloom-library--monogram (plist-get template :name))
                                          "primary")
                        :alignment "center")))
    (jetpacs-with-attrs
     (jetpacs-design-styled
      (list "bloom.capture.badge")
      (list (jetpacs-box (jetpacs-icon "add_circle_outline" :size 16
                                       :color (bloom-design-color "error"))
                         :alignment "center")))
     :pad '(:start 32.6 :top 32.6))
    :alignment "top_start")
   :width 44 :height 44))

(defun bloom-capture--row (template)
  "Return the picker row for TEMPLATE."
  (pcase-let ((`(,file ,_ ,kind) (bloom-capture--placement template)))
    (jetpacs-with-semantics
     (jetpacs-with-attrs
      (jetpacs-box
       (jetpacs-row
        (bloom-capture--tile template)
        (jetpacs-spacer :width 12)
        (jetpacs-with-attrs
         (jetpacs-column
          (bloom-capture--text "name" (or (plist-get template :name) "") "on-background")
          (bloom-capture--text "where"
                               (if file (format "%s · %s" file (bloom-capture--describe kind))
                                 (bloom-capture--describe kind))
                               "muted"))
         :weight 1)
        (bloom-capture--text "chevron" "›" "faint")
        :align "center" :fill t)
       :on-tap (jetpacs-action "bloom.capture.pick"
                               :args (list :key (plist-get template :key))))
      :pad '(:start 22 :end 22 :top 8 :bottom 8))
     :name (or (plist-get template :name) ""))))

(defun bloom-capture-sheet ()
  "Return the app's \"Capture to…\" sheet."
  (bloom-design-screen-scope
   (bloom-design-capture-styles)
   (list
    (jetpacs-with-attrs
     (apply
      #'jetpacs-column
      (append
       (list
        (jetpacs-with-attrs
         (jetpacs-row
          (jetpacs-with-attrs (bloom-capture--text "title" "Capture to…" "on-background")
                              :weight 1)
          (jetpacs-with-semantics
           (jetpacs-with-attrs
            (jetpacs-box (bloom-capture--text "manage" "Manage" "primary")
                         :on-tap (jetpacs-action "bloom.capture.manage"))
            :pad '(:start 6 :end 6 :top 6 :bottom 6))
           :name "Manage")
          :align "center" :fill t)
         :pad '(:start 22 :end 22 :top 8 :bottom 8)))
       (mapcar #'bloom-capture--row (bloom-capture-templates))
       (list :fill t)))
     :pad '(:bottom 26)))))

(defun bloom-capture-scaffold-args ()
  "Return the Notebooks scaffold's sheet arguments while the picker is up."
  (when bloom-capture--picker
    (list :sheet (bloom-capture-sheet)
          :sheet-state "partial"
          :on-sheet-change (jetpacs-action "bloom.capture.close"))))

(defun bloom-capture-open-action ()
  "Return the action that starts a capture from inside Bloom."
  (jetpacs-action "bloom.capture.open"))

;;;; The prompt dialog

(defun bloom-capture--field-id (prompt)
  "Return the dialog field id for PROMPT."
  (jetpacs-wire-id "bloom-capf" prompt))

(defun bloom-capture--prompt-dialog (template)
  "Return the app's prompt dialog for TEMPLATE's fields."
  (let ((prompts (plist-get template :prompts)))
    (jetpacs-design-profile-scope
     (bloom-design-dialog-profile)
     (list
      (bloom-design-screen-scope
       (bloom-design-capture-styles)
       (list
        (jetpacs-with-attrs
         (apply
          #'jetpacs-column
          (append
           (list (bloom-capture--text "dialog-title"
                                      (if (cdr prompts) "Fill in" (car prompts))
                                      "on-background")
                 (jetpacs-spacer :height 16))
           (cl-loop
            for prompt in prompts
            append (append
                    (and (cdr prompts)
                         (list (bloom-capture--text "prompt" prompt "muted")))
                    (list (jetpacs-with-attrs
                           (jetpacs-design-scope
                            nil nil
                            (list (jetpacs-text-input (bloom-capture--field-id prompt)
                                                      :single-line t :variant "outlined"))
                            :component-styles
                            (list (jetpacs-design-component-style
                                   "text-field.outlined" '("bloom.metadata.note-field"))
                                  (jetpacs-design-component-style
                                   "text-field.text" '("bloom.t.metadata-note"))))
                           :pad '(:bottom 8)))))
           (list
            (jetpacs-spacer :height 16)
            (jetpacs-row
             (jetpacs-spacer :weight 1)
             (bloom-capture--dialog-button "Cancel" "metadata-cancel" (jetpacs-dialog-dismiss))
             (bloom-capture--dialog-button
              "Continue" "metadata-confirm"
              (jetpacs-dialog-submit :value "continue"
                                     :capture-fields (mapcar #'bloom-capture--field-id prompts)))
             :spacing 8 :align "center")
            :fill t)))
         :pad '(:start 24 :end 24 :top 24 :bottom 24))))))))

(defun bloom-capture--dialog-button (label role action)
  "Return a text button LABEL in text ROLE dispatching dialog ACTION.
ROLE is the full role name, such as \"metadata-confirm\"."
  (jetpacs-design-styled
   '("bloom.metadata.text-button")
   (list (jetpacs-with-semantics
          (jetpacs-box (bloom-read--text role label)
                       :alignment "center" :on-tap action)
          :name label))))

;;;; The editor

(defun bloom-capture--target-bar (template)
  "Return the bar above the editor naming where TEMPLATE's entry lands."
  (pcase-let ((`(,file ,trail ,kind) (bloom-capture--placement template)))
    (bloom-capture--styled
     '("target")
     (jetpacs-row
      (jetpacs-with-attrs
       (if (eq kind 'datetree)
           (let ((today (jetpacs-dates-today (jetpacs-device-time-zone))))
             ;; One line, as the app's: the file name is what shrinks, so
             ;; the day chip always shows.
             (jetpacs-row
              (jetpacs-with-attrs
               (bloom-capture--line "file" (or file "") "primary")
               :weight 1)
              (bloom-capture--line "path"
                                   (format " › %s › %s › "
                                           (substring today 0 4)
                                           (jetpacs-dates-format today "%B"))
                                   "muted")
              (bloom-capture--styled
               '("day")
               (bloom-capture--line "path" (jetpacs-dates-format today "%a %-d")
                                    "on-background"))
              :align "center"))
         (jetpacs-row
          (bloom-capture--text "file" (or file "Emacs decides") "primary")
          (jetpacs-with-attrs
           (jetpacs-design-styled
            '("bloom.t.capture-path" "bloom.fg.muted")
            (list (jetpacs-text (mapconcat (lambda (h) (concat " › " h)) trail "")
                                :max-lines 1)))
           :weight 1)
          :align "center"))
       :weight 1)
      (jetpacs-spacer :width 8)
      (bloom-capture--styled
       (list (if (eq kind 'datetree) "pill-new" "pill"))
       (bloom-capture--text "pill"
                            (if (eq kind 'datetree) "auto-created"
                              (bloom-capture--describe kind))
                            (if (eq kind 'datetree) "success" "primary")))
      :align "center" :fill t))))

(defun bloom-capture--styled (styles node)
  "Return NODE under capture STYLES, named without their prefix."
  (jetpacs-design-styled (mapcar (lambda (s) (concat "bloom.capture." s)) styles)
                         (list node)))

(defun bloom-capture--top-bar (name)
  "Return the editor's bar: the close mark and the template's NAME."
  (jetpacs-with-attrs
   (jetpacs-row
    (jetpacs-with-semantics
     (jetpacs-with-attrs
      (jetpacs-box (bloom-capture--text "close" "×" "on-background")
                   :alignment "center"
                   :on-tap (jetpacs-action "bloom.capture.discard"))
      :pad '(:start 12 :end 12 :top 12 :bottom 12))
     :name "Close")
    (jetpacs-with-attrs (bloom-capture--text "editor-title" name "on-background") :weight 1)
    :align "center" :fill t)
   :height 56 :pad '(:start 6 :end 8)))

(defun bloom-capture-editor-screen (back)
  "Return the capture editor for the current draft, or BACK's empty screen.
A stack re-pushed after the draft ended still names this screen."
  (if (not (buffer-live-p (plist-get bloom-capture--draft :buffer)))
      (jetpacs-scaffold :top-bar (jetpacs-icon-button "arrow_back" (or back (jetpacs-action "bloom.notebooks.open"))
                                                      :content-description "Back")
                        :body (jetpacs-column))
    (bloom-capture--editor-screen)))

(defun bloom-capture--editor-screen ()
  "Return the capture editor for the current draft."
  (let* ((draft bloom-capture--draft)
         (buffer (plist-get draft :buffer))
         (template (bloom-capture--template (plist-get draft :key))))
    (jetpacs-design-profile-scope
     (jetpacs-design-active-profile bloom-design-profile-id)
     (list
      (bloom-design-screen-scope
       (bloom-design-capture-styles)
       (list
        (jetpacs-with-semantics
         (append
          (jetpacs-scaffold
           :top-bar (bloom-capture--top-bar (or (plist-get draft :name) "Capture"))
           :body
           (jetpacs-column
            (bloom-capture--target-bar (or template draft))
            (jetpacs-with-attrs
             (jetpacs-design-scope
              nil nil
              (list
               (jetpacs-with-attrs
                (jetpacs-editor
                 (jetpacs-claim-node-id (buffer-local-value 'bloom-edit--editor-id buffer))
                 :document (buffer-local-value 'bloom-edit--document buffer)
                 :value (with-current-buffer buffer
                          (buffer-substring-no-properties (point-min) (point-max)))
                 :chromeless t
                 :line-numbers :json-false)
                :weight 1))
              :component-styles
              (list (jetpacs-design-component-style "editor.chromeless" '("bloom.edit-surface"))
                    (jetpacs-design-component-style "editor.text" '("bloom.edit-text"))))
             :weight 1)
            (jetpacs-with-attrs
             (jetpacs-row
              (jetpacs-spacer :weight 1)
              (bloom-capture--styled
               '("save")
               (jetpacs-with-semantics
                (jetpacs-box (bloom-capture--text "save" "Save" "on-primary")
                             :alignment "center"
                             :on-tap (jetpacs-action "bloom.capture.save"))
                :name "Save"))
              :fill t)
             :pad '(:end 20 :bottom 12))
            :fill t))
          (list :fab nil))
         :pane-title (or (plist-get draft :name) "Capture"))))))))

(defun bloom-capture--start (template values params)
  "Expand TEMPLATE with prompt VALUES into a fresh editor, for PARAMS."
  (let* ((key (plist-get template :key))
         (expanded (ebp-org-capture-expand key values))
         (text (car expanded))
         (buffer (generate-new-buffer " *bloom-capture*"))
         (seed (format "capture\0%s\0%s" key (float-time))))
    (bloom-capture--finish-buffer)
    (with-current-buffer buffer
      (pcase-let ((`(,keywords . ,done) (bloom-capture--keywords)))
        (setq bloom-edit--keywords keywords bloom-edit--done-keywords done))
      (setq buffer-undo-list t
            bloom-edit--document (concat "doc:" (substring (sha1 seed) 0 16) ".org")
            bloom-edit--editor-id (jetpacs-wire-id "bloom-capture" seed))
      (setq-local buffer-auto-save-file-name nil)
      (setq-local ebp-sync-fontify-function #'bloom-edit-fontify-runs)
      (insert text)
      (when-let* ((client (jetpacs-client)))
        (ebp-sync-attach client bloom-edit--document bloom-edit--editor-id buffer)))
    (setq bloom-capture--draft
          (list :key key :name (plist-get template :name) :initial text :buffer buffer))
    (jetpacs-flow-continue
     (lambda ()
       (jetpacs-chrome-push-screen (or (plist-get params :surface) bloom-app-surface)
                                   bloom-capture--screen-id
                                   #'bloom-capture-editor-screen)))))

(defun bloom-capture--keywords ()
  "Return Org's (TODO-KEYWORDS . DONE-KEYWORDS) as an Org buffer sets them."
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (cons (copy-sequence org-todo-keywords-1) (copy-sequence org-done-keywords))))

(defun bloom-capture--finish-buffer ()
  "Detach and kill the draft's editor buffer, if any."
  (when-let* ((buffer (plist-get bloom-capture--draft :buffer)))
    (when (buffer-live-p buffer)
      (ignore-errors (ebp-sync-detach buffer))
      (kill-buffer buffer)))
  (setq bloom-capture--draft nil))

(defun bloom-capture--text-now ()
  "Return the draft's text as the editor holds it."
  (with-current-buffer (plist-get bloom-capture--draft :buffer)
    (buffer-substring-no-properties (point-min) (point-max))))

;;;; Actions

(defun bloom-capture--on-open (_args params)
  "Raise the picker, or go straight to the only template, for PARAMS."
  (let ((templates (bloom-capture-templates)))
    (cond
     ((null templates)
      (jetpacs-shell-notify "No Org capture templates are configured"
                            (plist-get params :surface)))
     ((null (cdr templates))
      (bloom-capture--pick (car templates) params))
     (t (setq bloom-capture--picker t)
        (jetpacs-app-defer-refresh params)))
    'accepted))

(defun bloom-capture--on-close (_args params)
  "Take the picker down, for PARAMS."
  (setq bloom-capture--picker nil)
  (jetpacs-app-defer-refresh params)
  'accepted)

(defun bloom-capture--pick (template params)
  "Start TEMPLATE, asking for its prompt fields first, for PARAMS."
  (setq bloom-capture--picker nil)
  (jetpacs-app-defer-refresh params)
  (let ((prompts (plist-get template :prompts)))
    (if (null prompts)
        (bloom-capture--start template nil params)
      (jetpacs-flow-continue
       (lambda ()
         (progn
           (bloom-capture--show-dialog
            (jetpacs-wire-id "bloom-capture-prompts" (plist-get template :key))
            (bloom-capture--prompt-dialog template)
            :params params
            :on-submit
            (lambda (fields)
              (bloom-capture--start
               template
               (mapcar (lambda (prompt)
                         (let ((v (plist-get fields
                                             (intern (concat ":" (bloom-capture--field-id prompt))))))
                           (cons prompt (if (stringp v) v ""))))
                       prompts)
               params)))))))))

(defun bloom-capture--on-pick (args params)
  "Start ARGS' template, for PARAMS."
  (let ((template (bloom-capture--template (plist-get args :key))))
    (if (null template)
        'stale
      ;; Read the prompt keys before the conclusion arrives with them.
      (dolist (prompt (plist-get template :prompts))
        (intern (concat ":" (bloom-capture--field-id prompt))))
      (bloom-capture--pick template params)
      'accepted)))

(defun bloom-capture--on-manage (_args params)
  "Say where capture templates are kept, for PARAMS."
  (jetpacs-shell-notify "Capture templates are Emacs's org-capture-templates"
                        (plist-get params :surface))
  'accepted)

(defun bloom-capture--close-editor (params)
  "Leave the editor and forget the draft, for PARAMS."
  (bloom-capture--finish-buffer)
  (jetpacs-flow-continue
   (lambda () (jetpacs-chrome-pop-screen (or (plist-get params :surface) bloom-app-surface)))))

(defun bloom-capture--on-save (_args params)
  "File the editor's text at its template's target, for PARAMS."
  (if (null bloom-capture--draft)
      'stale
    (let ((text (bloom-capture--text-now))
          (surface (plist-get params :surface)))
      (condition-case err
          (progn
            (when (string-match-p "\\`\\*+[ \t]*\\(?:\n\\|\\'\\)" text)
              (signal 'bloom-capture-no-heading nil))
            (ebp-org-capture-file (plist-get bloom-capture--draft :key) text)
            (ebp-org-cache-invalidate)
            (bloom-library-reset-projections)
            (bloom-library-refresh)
            (jetpacs-shell-notify "Captured" surface)
            (bloom-capture--close-editor params)
            'accepted)
        (bloom-capture-no-heading
         (jetpacs-flow-continue
          (lambda ()
            (progn
              (bloom-capture--show-dialog
               "bloom-capture-heading"
               (bloom-capture--alert "Add a heading"
                                     "Please give this note a heading before saving."
                                     `(("OK" "metadata-confirm" ,(jetpacs-dialog-dismiss))))
               :params params))))
         'rejected)
        (user-error
         (jetpacs-shell-notify (error-message-string err) surface)
         'rejected)
        (error
         (message "bloom: capture failed (%s)" (car err))
         (jetpacs-shell-notify "Capture failed" surface)
         'rejected)))))

(cl-defun bloom-capture--show-dialog (id spec &rest keys &key on-conclude &allow-other-keys)
  "Show dialog ID with SPEC through Bloom's slot, passing KEYS.
A dialog the Companion refuses is logged, never silently dropped;
ON-CONCLUDE still sees every conclusion."
  (with-jetpacs-owner bloom-owner
    (apply #'jetpacs-dialog-slot-show id spec
           :on-conclude
           (lambda (status result err)
             (when (and err (not (equal status "submitted")))
               (message "bloom: capture dialog %s refused: %S" id err))
             (when on-conclude (funcall on-conclude status result err)))
           (cl-loop for (k v) on keys by #'cddr
                    unless (eq k :on-conclude) append (list k v)))))

(defun bloom-capture--alert (title body buttons)
  "Return the app's short AlertDialog: TITLE, BODY, then BUTTONS.
BUTTONS is a list of (LABEL ROLE ACTION), laid out from the right."
  (jetpacs-design-profile-scope
   (bloom-design-dialog-profile 280)
   (list
    (bloom-design-screen-scope
     (bloom-design-capture-styles)
     (list
      (jetpacs-with-attrs
       (jetpacs-column
        (bloom-read--text "metadata-dialog-title" title)
        (jetpacs-spacer :height 17.6)
        (bloom-capture--text "dialog-body" body "muted")
        ;; Measured on device: the app's short AlertDialog sets its buttons
        ;; 29.4 dp below the text and 28.4 dp above its edge.
        (jetpacs-spacer :height 29.4)
        (apply #'jetpacs-row
               (append (list (jetpacs-spacer :weight 1))
                       (mapcar (pcase-lambda (`(,label ,role ,action))
                                 (bloom-capture--dialog-button label role action))
                               buttons)
                       (list :spacing 8 :align "center")))
        :fill t)
       :pad '(:start 24 :end 24 :top 25.2 :bottom 28.4)))))))

(defun bloom-capture--discard-dialog ()
  "Return the app's \"Discard note?\" dialog."
  (bloom-capture--alert
   "Discard note?" "Your changes will be lost."
   `(("Discard" "capture-discard" ,(jetpacs-dialog-submit :value "discard"))
     ("Save" "metadata-confirm" ,(jetpacs-dialog-submit :value "save")))))

(defun bloom-capture--on-discard (_args params)
  "Leave the editor, asking first when its text was changed, for PARAMS."
  (cond
   ((null bloom-capture--draft) 'stale)
   ((equal (bloom-capture--text-now) (plist-get bloom-capture--draft :initial))
    (bloom-capture--close-editor params)
    'accepted)
   (t
    (jetpacs-flow-continue
     (lambda ()
       (progn
         (bloom-capture--show-dialog
          "bloom-capture-discard" (bloom-capture--discard-dialog)
          :params params
          :on-conclude
          (lambda (status result _error)
            (when (equal status "submitted")
              (pcase (plist-get result :value)
                ("discard" (bloom-capture--close-editor params))
                ("save" (bloom-capture--on-save nil params)))))))))
    'accepted)))

;;;; Registration

(defun bloom-capture-register ()
  "Register the capture flow's actions idempotently."
  (with-jetpacs-owner bloom-owner
    (jetpacs-defaction "bloom.capture.open" #'bloom-capture--on-open
                       :doc "Start a capture from Bloom")
    (jetpacs-defaction "bloom.capture.close" #'bloom-capture--on-close
                       :doc "Take the capture picker down")
    (jetpacs-defaction "bloom.capture.pick" #'bloom-capture--on-pick
                       :args '((:name key :type "text" :required t))
                       :doc "Start a capture with an Org capture template")
    (jetpacs-defaction "bloom.capture.manage" #'bloom-capture--on-manage
                       :doc "Say where capture templates are kept")
    (jetpacs-defaction "bloom.capture.save" #'bloom-capture--on-save
                       :doc "File the captured text at its template's target")
    (jetpacs-defaction "bloom.capture.discard" #'bloom-capture--on-discard
                       :doc "Leave the capture editor"))
  t)

(defun bloom-capture-unregister ()
  "Unregister the capture flow and drop any draft."
  (dolist (verb bloom-capture--verbs) (jetpacs-undefaction verb))
  (setq bloom-capture--picker nil)
  (bloom-capture--finish-buffer)
  t)

(provide 'bloom-capture)
;;; bloom-capture.el ends here
