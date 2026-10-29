;;; bloom-metadata.el --- The Android app's metadata sheet -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; The metadata sheet as Bloom draws it: the modal bottom sheet the menu
;; button opens over a note in read or edit mode, with the note's TODO state
;; and priority as chips, its tags as a field and a colon row, one pill for
;; both planning dates, and the Add note, Refile and Generate org-id links.
;;
;; The sheet is the document scaffold's modal `sheet' slot (SPEC 17.6), so
;; every tap on it is an ordinary action: Emacs applies the change through
;; Org, refreshes the document, and re-pushes the screen with the sheet
;; still authored, which keeps it open with its new values.  A swipe down
;; or scrim tap reports "hidden", and the next push leaves the sheet out.
;;
;; In edit mode the app changes its in-memory buffer; Bloom saves the edit
;; session first and applies the change to the note, so the field below
;; the sheet shows the saved text afterwards.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-id)
(require 'ebp-org)
(require 'jetpacs-widgets)
(require 'jetpacs-design)
(require 'jetpacs-design-profiles)
(require 'jetpacs-dialog-slot)
(require 'bloom-core)
(require 'bloom-design)
(require 'bloom-library)
(require 'bloom-read)
(require 'bloom-edit)
(require 'bloom-document)

(declare-function bloom-structure--prompt-refile "bloom-structure" (context params &optional screen))
(declare-function jetpacs-org-mode-all-tags "jetpacs-org-reminders")
(declare-function jetpacs-app-defer-refresh "jetpacs-apps" (&optional params))
(declare-function jetpacs-shell-notify "jetpacs-shell" (text &optional surface-or-owner &rest keys))
(declare-function jetpacs-flow-continue "jetpacs-surfaces" (fn))
(declare-function jetpacs-defaction "jetpacs-surfaces")
(declare-function jetpacs-undefaction "jetpacs-surfaces" (name))

(defvar bloom-metadata--open nil
  "The note whose sheet is up, as (:notebook-id ID :heading-id ID), or nil.")

(defvar bloom-metadata--picker nil
  "The State picker that is up, or nil.
A plist of the heading's opaque :notebook-id and :heading-id, its :title
and :todo, its notebook's (KEYWORDS . DONE) as :keywords, and the
:screen it opened over, `outline' or `search'.")

(defconst bloom-metadata--tag-field "bloom-metadata-tag"
  "The id of the sheet's tag field, captured by the tag action.")

(defconst bloom-metadata--tag-key (intern (concat ":" bloom-metadata--tag-field))
  "The captured tag field's key, interned ahead of the event that carries it.")

(defconst bloom-metadata--note-field "bloom-metadata-note"
  "The id of the Add note dialog's text field.")

(defconst bloom-metadata--note-key (intern (concat ":" bloom-metadata--note-field))
  "The captured note field's key, interned ahead of the conclusion.")

(defconst bloom-metadata--tag-re "\\`[[:alnum:]_@#%]+\\'"
  "Org's tag syntax: letters, digits, underscore, at, hash and percent.")

(defconst bloom-metadata--verbs
  '("bloom.metadata.open" "bloom.metadata.sheet" "bloom.metadata.set"
    "bloom.metadata.tag" "bloom.metadata.dates" "bloom.metadata.note"
    "bloom.metadata.refile" "bloom.metadata.org-id"
    "bloom.state.open" "bloom.state.pick" "bloom.state.close"
    "bloom.note.add")
  "Action names owned by the metadata sheet.")

;;;; Identity

(defun bloom-metadata--identity (info)
  "Return document INFO's opaque identity arguments."
  (list :notebook-id (plist-get info :notebook-id)
        :heading-id (plist-get info :heading-id)))

(defun bloom-metadata-open-p (info)
  "Non-nil when the sheet is up over document INFO."
  (and bloom-metadata--open
       (equal (plist-get bloom-metadata--open :notebook-id)
              (plist-get info :notebook-id))
       (equal (plist-get bloom-metadata--open :heading-id)
              (plist-get info :heading-id))))

(defun bloom-metadata--current-p (args)
  "Non-nil when ARGS name the current document and the open sheet."
  (and (stringp (plist-get args :notebook-id))
       (stringp (plist-get args :heading-id))
       (equal bloom-document--current
              (list :notebook-id (plist-get args :notebook-id)
                    :heading-id (plist-get args :heading-id)))
       (bloom-metadata-open-p args)))

(defun bloom-metadata-open-action (info)
  "Return the action that opens the sheet over document INFO."
  (jetpacs-action "bloom.metadata.open" :args (bloom-metadata--identity info)))

(defun bloom-metadata--action (name info &rest args)
  "Return sheet action NAME for document INFO with extra ARGS."
  (jetpacs-action name :args (append (bloom-metadata--identity info) args)))

(defun bloom-metadata--close ()
  "Take the sheet down; the next push of the document leaves it out."
  (setq bloom-metadata--open nil))

;;;; The sheet

(defun bloom-metadata--text (role text &optional ink)
  "Return TEXT in the sheet's text ROLE, optionally in INK."
  (bloom-read--text (concat "metadata-" role) text ink))

(defun bloom-metadata--label (text)
  "Return the app's section label TEXT: 18 dp above, 8 dp below.
The extra third of a dp is the whole-pixel line box the app's text
rounds up to on the device."
  (jetpacs-with-attrs (bloom-metadata--text "label" text)
                      :pad '(:top 18 :bottom 8.33)))

(defun bloom-metadata--chip (label active ink soft action &optional large)
  "Return a state chip LABEL in INK; ACTIVE fills it with SOFT.
A tap dispatches ACTION.  The ink always paints the label, as the app's,
so a done keyword reads green whether or not it is the current state.
LARGE is the State picker's roomier chip."
  (jetpacs-design-styled
   (append
    (list (if active (concat "bloom.metadata.chip-on." soft) "bloom.metadata.chip"))
    (and large '("bloom.metadata.chip-large")))
   (list (jetpacs-with-semantics
          (jetpacs-box (bloom-metadata--text (if active "chip-on" "chip") label ink)
                       :on-tap action)
          :name label))))

(defun bloom-metadata--keywords (info)
  "Return (KEYWORDS . DONE) of document INFO's notebook."
  (bloom-edit--keyword-lists info))

(defun bloom-metadata--priorities (info)
  "Return the priority letters of document INFO's notebook, highest first."
  (let ((buffer (and (plist-get info :buffer) (get-buffer (plist-get info :buffer)))))
    (or (and (buffer-live-p buffer)
             (with-current-buffer buffer (ebp-org-priority-levels)))
        '("A" "B" "C"))))

(defun bloom-metadata--state-chips (info)
  "Return document INFO's State row: none, then its notebook's keywords."
  (let* ((lists (bloom-metadata--keywords info))
         (current (plist-get info :todo)))
    (apply
     #'jetpacs-flow-row
     (append
      (list (bloom-metadata--chip
             "none" (null current) "muted" "surface-raised"
             (bloom-metadata--action "bloom.metadata.set" info
                                     :field "state" :value "")))
      (mapcar (lambda (keyword)
                (let ((done (member keyword (cdr lists))))
                  (bloom-metadata--chip
                   keyword (equal keyword current)
                   (if done "success" "warning")
                   (if done "success-soft" "warning-soft")
                   (bloom-metadata--action "bloom.metadata.set" info
                                           :field "state" :value keyword))))
              (car lists))
      (list :spacing 6 :run-spacing 6)))))

(defun bloom-metadata--priority-ink (letter)
  "Return the urgency ink of priority LETTER: the app's red, amber, green."
  (pcase (upcase letter)
    ("A" "error") ("B" "warning") ("C" "success") (_ "muted")))

(defun bloom-metadata--priority-chips (info)
  "Return document INFO's Priority row: none, then its priority letters."
  (let ((current (plist-get info :priority)))
    (apply
     #'jetpacs-flow-row
     (append
      (list (bloom-metadata--chip
             "none" (null current) "muted" "surface-raised"
             (bloom-metadata--action "bloom.metadata.set" info
                                     :field "priority" :value "")))
      (mapcar (lambda (letter)
                (let ((ink (bloom-metadata--priority-ink letter)))
                  (bloom-metadata--chip
                   (concat "#" letter) (equal letter current)
                   ink (if (equal ink "muted") "surface-raised" (concat ink "-soft"))
                   (bloom-metadata--action "bloom.metadata.set" info
                                           :field "priority" :value letter))))
              (bloom-metadata--priorities info))
      (list :spacing 6 :run-spacing 6)))))

(defun bloom-metadata--all-tags (info)
  "Return the vault's tag vocabulary minus document INFO's own tags."
  (let ((own (plist-get info :tags)))
    (seq-remove (lambda (tag) (or (member tag own)
                                  (string-match-p "[[:space:]]" tag)))
                (or (ignore-errors (jetpacs-org-mode-all-tags)) nil))))

(defun bloom-metadata--tag-field (info)
  "Return document INFO's tag field: it completes vault tags, Done adds one."
  ;; The field's own slots: the app's outlined box, its 14 sp text and the
  ;; placeholder Material draws in the theme's 16 sp body.
  (jetpacs-design-scope
   nil nil
   (list
    (jetpacs-text-input
     bloom-metadata--tag-field
     :value "" :single-line t :max-length 256 :variant "outlined"
     :hint "Search or create tag"
     :suggestions (seq-take (bloom-metadata--all-tags info) 64)
     :clear-on-submit t :hide-keyboard-on-submit t
     :on-submit (jetpacs-action "bloom.metadata.tag"
                                :args (append (bloom-metadata--identity info)
                                              '(:op "add"))
                                :capture-fields (list bloom-metadata--tag-field))))
   :component-styles
   (list (jetpacs-design-component-style
          "text-field.outlined" '("bloom.metadata.field"))
         (jetpacs-design-component-style
          "text-field.text" '("bloom.t.metadata-field"))
         (jetpacs-design-component-style
          "text-field.placeholder" '("bloom.t.metadata-placeholder")))))

(defun bloom-metadata--tag-row (info)
  "Return INFO's tags as one `:a:b:' run; a tap on a tag removes it."
  (let ((tags (plist-get info :tags)))
    (when tags
      (list
       (jetpacs-spacer :height 8)
       (apply #'jetpacs-flow-row
              (append
               (list (jetpacs-with-attrs (bloom-metadata--text "tag" ":")
                                         :pad '(:top 4 :bottom 4)))
               (mapcar (lambda (tag)
                         (jetpacs-with-semantics
                          (jetpacs-with-attrs
                           (jetpacs-box
                            (bloom-metadata--text "tag" (concat tag ":"))
                            :on-tap (bloom-metadata--action
                                     "bloom.metadata.tag" info :op "remove" :tag tag))
                           :pad '(:top 4 :bottom 4))
                          :name (concat "Remove tag " tag)))
                       tags)
               (list :spacing 0)))
       (jetpacs-with-attrs
        (bloom-metadata--text "hint" "tap an existing tag to remove it")
        :pad '(:top 4))))))

(defun bloom-metadata--dates (info)
  "Return the pill summarizing INFO's SCHEDULED and DEADLINE together."
  (let ((scheduled (plist-get info :scheduled))
        (deadline (plist-get info :deadline)))
    (jetpacs-design-styled
     '("bloom.metadata.dates")
     (list
      (jetpacs-with-semantics
       (jetpacs-box
        (if (or scheduled deadline)
            (apply #'jetpacs-column
                   (append
                    (delq nil
                          (list
                           (and scheduled
                                (bloom-metadata--text
                                 "date" (concat "SCHEDULED " scheduled) "info"))
                           (and deadline
                                (bloom-metadata--text
                                 "date" (concat "DEADLINE " deadline) "error"))))
                    (list :spacing 4)))
          (bloom-metadata--text "date-empty" "set date…"))
        :on-tap (bloom-metadata--action "bloom.metadata.dates" info))
       :name "Schedule and deadline")))))

(defun bloom-metadata--link (label action)
  "Return the accent text link LABEL dispatching ACTION."
  (jetpacs-with-semantics
   (jetpacs-with-attrs
    (jetpacs-box (bloom-metadata--text "action" label) :on-tap action)
    :pad '(:top 6 :bottom 6))
   :name label))

(defun bloom-metadata--links (info)
  "Return document INFO's links below the dates: note, refile, org-id."
  (apply
   #'jetpacs-flow-row
   (append
    (list (bloom-metadata--link
           "+ Add note" (bloom-metadata--action "bloom.metadata.note" info))
          (bloom-metadata--link
           "→ Refile" (bloom-metadata--action "bloom.metadata.refile" info)))
    (unless (assoc "ID" (plist-get info :properties))
      (list (bloom-metadata--link
             "+ Generate org-id"
             (bloom-metadata--action "bloom.metadata.org-id" info))))
    (list :spacing 20 :run-spacing 4))))

(defun bloom-metadata-sheet (info)
  "Return the metadata sheet over document INFO."
  (bloom-design-screen-scope
   (bloom-design-metadata-styles)
   (list
    (jetpacs-with-attrs
     (apply
      #'jetpacs-column
      (append
       (list (bloom-metadata--label "State")
             (bloom-metadata--state-chips info)
             (bloom-metadata--label "Priority")
             (bloom-metadata--priority-chips info)
             (bloom-metadata--label "Tags")
             (bloom-metadata--tag-field info))
       (bloom-metadata--tag-row info)
       (list (bloom-metadata--label "Dates")
             (bloom-metadata--dates info)
             (jetpacs-spacer :height 16)
             (bloom-metadata--links info)
             :fill t)))
     :pad '(:start 22 :end 22 :bottom 30)))))

(defun bloom-metadata-scaffold-args (info)
  "Return the scaffold's sheet arguments for document INFO, or nil.
Nil while the sheet is down, so the push leaves the slot out and the
receiver forgets the last dismissal."
  (when (bloom-metadata-open-p info)
    (list :sheet (bloom-metadata-sheet info)
          :sheet-state "expanded"
          :on-sheet-change (bloom-metadata--action "bloom.metadata.sheet" info))))

;;;; The State picker

(defun bloom-metadata-state-action (notebook-id heading-id screen)
  "Return the action opening the State picker for NOTEBOOK-ID's HEADING-ID.
SCREEN is the screen it opens over, `outline' or `search'."
  (jetpacs-action "bloom.state.open"
                  :args (list :notebook-id notebook-id :heading-id heading-id
                              :screen (symbol-name screen))))

(defun bloom-metadata-picker-styles ()
  "Return the metadata styles the State picker draws with."
  (seq-filter (lambda (style)
                (or (member (car style)
                            '("bloom.t.metadata-label" "bloom.t.metadata-picker-title"
                              "bloom.t.metadata-chip" "bloom.t.metadata-chip-on"
                              "bloom.metadata.chip" "bloom.metadata.chip-large"))
                    (string-prefix-p "bloom.metadata.chip-on." (car style))))
              (bloom-design-metadata-styles)))

(defun bloom-metadata-state-sheet (picker)
  "Return the app's State picker sheet for PICKER."
  (let* ((args (list :notebook-id (plist-get picker :notebook-id)
                     :heading-id (plist-get picker :heading-id)))
         (lists (plist-get picker :keywords))
         (current (plist-get picker :todo))
         (pick (lambda (value)
                 (jetpacs-action "bloom.state.pick"
                                 :args (append args (list :value value))))))
    ;; Only the picker's own styles: it opens over Search, whose scope
    ;; already takes most of the receiver's 256 styles in effect.
    (bloom-design-screen-scope
     (bloom-metadata-picker-styles)
     (list
      (jetpacs-with-attrs
       (jetpacs-column
        (bloom-metadata--text "label" "STATE")
        (jetpacs-with-attrs
         (jetpacs-design-styled
          '("bloom.t.metadata-picker-title")
          (list (jetpacs-text (or (plist-get picker :title) "") :max-lines 1)))
         :pad '(:top 4.33 :bottom 13.67))
        (apply
         #'jetpacs-flow-row
         (append
          (list (bloom-metadata--chip "none" (null current) "muted" "surface-raised"
                                      (funcall pick "") t))
          (mapcar (lambda (keyword)
                    (let ((done (member keyword (cdr lists))))
                      (bloom-metadata--chip
                       keyword (equal keyword current)
                       (if done "success" "warning")
                       (if done "success-soft" "warning-soft")
                       (funcall pick keyword) t)))
                  (car lists))
          (list :spacing 8 :run-spacing 8)))
        :fill t)
       ;; Measured on device: the sheet rises from the bottom, and 29.67 dp
       ;; below the chips sets them on the app's pixels.
       :pad '(:start 22 :end 22 :bottom 29.67))))))

(defun bloom-metadata-state-scaffold-args (screen)
  "Return the scaffold's sheet arguments for the picker over SCREEN, or nil."
  (when (and bloom-metadata--picker
             (eq (plist-get bloom-metadata--picker :screen) screen))
    (list :sheet (bloom-metadata-state-sheet bloom-metadata--picker)
          :sheet-state "expanded"
          :on-sheet-change (jetpacs-action "bloom.state.close"))))

;;;; The Add note dialog

(defun bloom-metadata--dialog-button (label role action)
  "Return a text button LABEL in text ROLE dispatching dialog ACTION."
  (jetpacs-design-styled
   '("bloom.metadata.text-button")
   (list (jetpacs-with-semantics
          (jetpacs-box (bloom-metadata--text role label)
                       :alignment "center" :on-tap action)
          :name label))))

(defun bloom-metadata--note-dialog (headline)
  "Return the app's Add note dialog for the note titled HEADLINE."
  (jetpacs-design-profile-scope
   (bloom-design-dialog-profile)
   (list
    (bloom-design-screen-scope
     (bloom-design-metadata-styles)
     (list
      (jetpacs-with-attrs
       (jetpacs-column
        (bloom-metadata--text "dialog-title" "Add note")
        (jetpacs-with-attrs
         (jetpacs-design-styled
          '("bloom.t.metadata-dialog-subtitle")
          (list (jetpacs-text headline :max-lines 1)))
         :pad '(:top 2))
        (jetpacs-spacer :height 16)
        (jetpacs-design-scope
         nil nil
         (list (jetpacs-text-input bloom-metadata--note-field
                                   :hint "Note contents" :min-lines 3 :max-lines 6
                                   :variant "outlined" :keyboard "text"))
         :component-styles
         (list (jetpacs-design-component-style
                "text-field.outlined" '("bloom.metadata.note-field"))
               (jetpacs-design-component-style
                "text-field.text" '("bloom.t.metadata-note"))
               (jetpacs-design-component-style
                "text-field.placeholder" '("bloom.t.metadata-placeholder"))))
        (jetpacs-spacer :height 24)
        (jetpacs-row
         (jetpacs-spacer :weight 1)
         (bloom-metadata--dialog-button "Cancel" "cancel" (jetpacs-dialog-dismiss))
         (bloom-metadata--dialog-button
          "Add" "confirm"
          (jetpacs-dialog-submit :value "add"
                                 :capture-fields (list bloom-metadata--note-field)))
         :spacing 8 :align "center")
        :fill t)
       :pad '(:start 24 :end 24 :top 24 :bottom 24)))))))

;;;; Mutations

(defun bloom-metadata--save-edit-session (notebook-id heading-id)
  "Save and end the edit session over NOTEBOOK-ID's HEADING-ID, if any.
Return the heading's id after the save, which a retitle changes.  An
edit the note on disk refuses stays in its session, and the sheet's
change is refused too, so nothing typed is lost."
  (if (not (eq (bloom-document--mode notebook-id heading-id) 'edit))
      heading-id
    (let ((buffer bloom-edit--buffer))
      (when (buffer-live-p buffer)
        (bloom-edit-save buffer)
        (when (buffer-local-value 'bloom-edit--dirty buffer)
          (signal 'ebp-org-refused (list 'unsaved-edits)))
        ;; The session reseeds from the note on the next build.
        (bloom-edit--finish buffer))
      (if (equal (plist-get bloom-document--current :notebook-id) notebook-id)
          (plist-get bloom-document--current :heading-id)
        heading-id))))

(defun bloom-metadata--follow (notebook-id heading-id new-ref)
  "Move the document from HEADING-ID in NOTEBOOK-ID to NEW-REF's heading.
A new org-id changes the opaque id; the current document, its mode and
the open sheet follow, and Bloom's projections refresh.  Return the id."
  (let ((new-heading-id (bloom-library--heading-id new-ref))
        (mode (bloom-document--mode notebook-id heading-id)))
    (puthash (bloom-library--heading-key notebook-id new-heading-id)
             new-ref bloom-library--heading-refs)
    (when (equal bloom-document--current
                 (list :notebook-id notebook-id :heading-id heading-id))
      (setq bloom-document--current
            (list :notebook-id notebook-id :heading-id new-heading-id)))
    (puthash (bloom-document--key notebook-id new-heading-id)
             mode bloom-document--modes)
    (when (bloom-metadata-open-p
           (list :notebook-id notebook-id :heading-id heading-id))
      (setq bloom-metadata--open
            (list :notebook-id notebook-id :heading-id new-heading-id)))
    (bloom-document--after-mutation notebook-id new-heading-id)
    new-heading-id))

(defun bloom-metadata--mutate (notebook-id heading-id fn)
  "Run FN at NOTEBOOK-ID's HEADING-ID heading as one Org mutation.
An edit session is saved first.  FN runs with point on the heading in
its widened buffer; afterwards the document follows the heading.  Return
the heading's id after the change."
  (let* ((heading-id (bloom-metadata--save-edit-session notebook-id heading-id))
         (ref (or (bloom-library-resolve-heading notebook-id heading-id)
                  (signal 'ebp-org-unresolved nil)))
         new-ref)
    (ebp-org-with-mutation ref 'bloom
      (funcall fn)
      (org-back-to-heading t)
      (setq new-ref (ebp-org-ref-at-point)))
    (bloom-metadata--follow notebook-id heading-id new-ref)))

(defmacro bloom-metadata--handling (label &rest body)
  "Run BODY, a handler's work, answering Org's statuses; LABEL names it."
  (declare (indent 1))
  `(condition-case err
       (progn ,@body 'accepted)
     (ebp-org-unresolved 'stale)
     (ebp-org-refused 'rejected)
     (error
      (message "bloom: %s failed (%s)" ,label (car err))
      'rejected)))

(defun bloom-metadata--set-state (notebook-id heading-id value)
  "Set NOTEBOOK-ID's HEADING-ID TODO state to VALUE, or none when empty.
Org owns the change, its logging and repeaters, through the shared toggle."
  (let* ((heading-id (bloom-metadata--save-edit-session notebook-id heading-id))
         (ref (or (bloom-library-resolve-heading notebook-id heading-id)
                  (signal 'ebp-org-unresolved nil))))
    (unless (string-empty-p value)
      (let ((marker (ebp-org-resolve-ref ref)))
        (unwind-protect
            (with-current-buffer (marker-buffer marker)
              (unless (member value org-todo-keywords-1)
                (signal 'ebp-org-refused (list 'unknown-keyword value))))
          (set-marker marker nil))))
    (ebp-org-toggle-todo ref 'bloom (if (string-empty-p value) 'none value))
    (bloom-metadata--follow notebook-id heading-id ref)))

(defun bloom-metadata--set-priority (notebook-id heading-id value)
  "Set NOTEBOOK-ID's HEADING-ID priority to letter VALUE, or none when empty."
  (bloom-metadata--mutate
   notebook-id heading-id
   (lambda ()
     (if (string-empty-p value)
         (when (nth 3 (org-heading-components))
           (org-priority 'remove))
       (unless (member value (ebp-org-priority-levels))
         (signal 'ebp-org-refused (list 'unknown-priority value)))
       (org-priority (string-to-char value))))))

(defun bloom-metadata--typed-tags (text)
  "Return the tags typed as TEXT, or signal when one is not a tag."
  (let ((tags (split-string (or text "") "[][:space:],:]+" t)))
    (dolist (tag tags)
      (unless (string-match-p bloom-metadata--tag-re tag)
        (signal 'ebp-org-refused (list 'invalid-tag tag))))
    tags))

(defun bloom-metadata--set-tags (notebook-id heading-id fn)
  "Set NOTEBOOK-ID's HEADING-ID tags to FN of the tags it has."
  (bloom-metadata--mutate
   notebook-id heading-id
   (lambda ()
     (let ((tags (funcall fn (org-get-tags nil t))))
       (org-set-tags (delete-dups (copy-sequence tags)))))))

(defun bloom-metadata--add-note (notebook-id heading-id text)
  "Log TEXT in NOTEBOOK-ID's HEADING-ID LOGBOOK, where Org puts a note."
  (bloom-metadata--mutate
   notebook-id heading-id
   (lambda ()
     (let ((org-log-into-drawer t))
       (goto-char (org-log-beginning t))
       (insert (format "- Note taken on %s \\\\\n  %s\n"
                       (format-time-string (org-time-stamp-format t t))
                       (replace-regexp-in-string "\n" "\n  " text)))))))

;;;; Actions

(defun bloom-metadata--on-open (args params)
  "Raise the sheet over ARGS' current document on PARAMS' surface."
  (if (not (and (stringp (plist-get args :notebook-id))
                (stringp (plist-get args :heading-id))
                (equal bloom-document--current
                       (list :notebook-id (plist-get args :notebook-id)
                             :heading-id (plist-get args :heading-id)))))
      'stale
    (setq bloom-metadata--open (bloom-metadata--identity args))
    (jetpacs-app-defer-refresh params)
    'accepted))

(defun bloom-metadata--on-sheet (_args params)
  "Take the sheet down after the device dismissed it, for PARAMS."
  (bloom-metadata--close)
  (jetpacs-app-defer-refresh params)
  'accepted)

(defun bloom-metadata--on-set (args params)
  "Apply ARGS' state or priority chip and refresh PARAMS' surface."
  (let ((field (plist-get args :field))
        (value (plist-get args :value)))
    (if (not (and (bloom-metadata--current-p args)
                  (member field '("state" "priority"))
                  (stringp value)))
        'stale
      (bloom-metadata--handling "metadata change"
        (if (equal field "state")
            (bloom-metadata--set-state (plist-get args :notebook-id)
                                       (plist-get args :heading-id) value)
          (bloom-metadata--set-priority (plist-get args :notebook-id)
                                        (plist-get args :heading-id) value))
        (jetpacs-app-defer-refresh params)))))

(defun bloom-metadata--on-tag (args params)
  "Add the typed tags, or remove ARGS' tag, and refresh PARAMS' surface."
  (let ((op (plist-get args :op))
        (tag (plist-get args :tag))
        (typed (plist-get (plist-get params :fields) bloom-metadata--tag-key)))
    (cond
     ((not (and (bloom-metadata--current-p args) (member op '("add" "remove"))))
      'stale)
     ((and (equal op "add") (string-blank-p (or typed "")))
      'accepted)
     ((and (equal op "remove") (not (stringp tag)))
      'rejected)
     (t
      (bloom-metadata--handling "tag change"
        (condition-case err
            (let ((added (and (equal op "add")
                              (bloom-metadata--typed-tags typed))))
              (bloom-metadata--set-tags
               (plist-get args :notebook-id) (plist-get args :heading-id)
               (lambda (tags)
                 (if (equal op "add")
                     (append tags added)
                   (remove tag tags)))))
          (ebp-org-refused
           (when (eq (cadr err) 'invalid-tag)
             (jetpacs-shell-notify
              "A tag uses letters, digits, _ @ # or %"
              (or (plist-get params :surface) bloom-app-surface)))
           (signal (car err) (cdr err))))
        (jetpacs-app-defer-refresh params))))))

(defun bloom-metadata--on-dates (args params)
  "Close the sheet and open the planning screen for ARGS, on PARAMS."
  (if (not (bloom-metadata--current-p args))
      'stale
    (bloom-metadata--close)
    (let* ((info (condition-case nil (bloom-document--current-info) (error nil)))
           (focus (and info (null (plist-get info :scheduled))
                       (plist-get info :deadline) "deadline")))
      (bloom-document-open-planning (plist-get args :notebook-id)
                                    (plist-get args :heading-id)
                                    params focus))))

(defun bloom-metadata--ask-note (notebook-id heading-id headline params)
  "Ask for a note to log under NOTEBOOK-ID's HEADING-ID, titled HEADLINE.
PARAMS are the opening event's, whose surface the change refreshes."
  (jetpacs-flow-continue
   (lambda ()
     (with-jetpacs-owner bloom-owner
       (jetpacs-dialog-slot-show
        (jetpacs-wire-id "bloom-note" heading-id)
        (bloom-metadata--note-dialog headline)
        :params params
        :on-submit
        (lambda (fields)
          (let ((text (plist-get fields bloom-metadata--note-key)))
            (when (and (stringp text) (not (string-blank-p text)))
              (bloom-metadata--handling "note"
                (bloom-metadata--add-note notebook-id heading-id
                                          (string-trim text))
                (jetpacs-app-defer-refresh params))))))))))

(defun bloom-metadata--on-note (args params)
  "Close the sheet and ask for a note to log under ARGS' heading, on PARAMS."
  (if (not (bloom-metadata--current-p args))
      'stale
    (bloom-metadata--close)
    (jetpacs-app-defer-refresh params)
    (bloom-metadata--ask-note
     (plist-get args :notebook-id) (plist-get args :heading-id)
     (or (ignore-errors (plist-get (bloom-document--current-info) :headline)) "")
     params)
    'accepted))

(defun bloom-metadata--heading-facts (notebook-id heading-id)
  "Return NOTEBOOK-ID's HEADING-ID as (:title T :todo K :keywords (KW . DONE)).
Signal `ebp-org-unresolved' when the heading is gone."
  (let* ((ref (or (bloom-library-resolve-heading notebook-id heading-id)
                  (signal 'ebp-org-unresolved nil)))
         (marker (ebp-org-resolve-ref ref)))
    (unwind-protect
        (with-current-buffer (marker-buffer marker)
          (org-with-wide-buffer
           (goto-char marker)
           (let ((components (org-heading-components)))
             (list :title (or (nth 4 components) "")
                   :todo (nth 2 components)
                   :keywords (cons (copy-sequence org-todo-keywords-1)
                                   (copy-sequence org-done-keywords))))))
      (set-marker marker nil))))

(defun bloom-metadata--on-note-add (args params)
  "Ask for a note to log under ARGS' heading from a row's swipe, on PARAMS."
  (let ((notebook-id (plist-get args :notebook-id))
        (heading-id (plist-get args :heading-id)))
    (if (not (and (stringp notebook-id) (stringp heading-id)))
        'rejected
      (condition-case nil
          (let ((facts (bloom-metadata--heading-facts notebook-id heading-id)))
            (bloom-metadata--ask-note notebook-id heading-id
                                      (plist-get facts :title) params)
            'accepted)
        (ebp-org-unresolved 'stale)))))

(defun bloom-metadata--on-state-open (args params)
  "Raise the State picker for ARGS' heading over its screen, for PARAMS."
  (let ((notebook-id (plist-get args :notebook-id))
        (heading-id (plist-get args :heading-id))
        (screen (plist-get args :screen)))
    (if (not (and (stringp notebook-id) (stringp heading-id)
                  (member screen '("outline" "search"))))
        'rejected
      (condition-case nil
          (progn
            (setq bloom-metadata--picker
                  (append (list :notebook-id notebook-id :heading-id heading-id
                                :screen (intern screen))
                          (bloom-metadata--heading-facts notebook-id heading-id)))
            (jetpacs-app-defer-refresh params)
            'accepted)
        (ebp-org-unresolved 'stale)))))

(defun bloom-metadata--on-state-close (_args params)
  "Take the State picker down after the device dismissed it, for PARAMS."
  (setq bloom-metadata--picker nil)
  (jetpacs-app-defer-refresh params)
  'accepted)

(defun bloom-metadata--on-state-pick (args params)
  "Set ARGS' heading to the picked state and close the picker, for PARAMS."
  (let ((picker bloom-metadata--picker)
        (value (plist-get args :value)))
    (if (not (and picker (stringp value)
                  (equal (plist-get picker :notebook-id) (plist-get args :notebook-id))
                  (equal (plist-get picker :heading-id) (plist-get args :heading-id))))
        'stale
      (setq bloom-metadata--picker nil)
      (bloom-metadata--handling "state pick"
        (bloom-metadata--set-state (plist-get args :notebook-id)
                                   (plist-get args :heading-id) value)
        (jetpacs-app-defer-refresh params)))))

(defun bloom-metadata--on-refile (args params)
  "Close the sheet and run Bloom's refile for ARGS' heading, on PARAMS."
  (if (not (bloom-metadata--current-p args))
      'stale
    (bloom-metadata--close)
    (bloom-metadata--handling "refile"
      (let* ((notebook-id (plist-get args :notebook-id))
             (heading-id (bloom-metadata--save-edit-session
                          notebook-id (plist-get args :heading-id)))
             (ref (or (bloom-library-resolve-heading notebook-id heading-id)
                      (signal 'ebp-org-unresolved nil)))
             (context (list :notebook-id notebook-id :heading-id heading-id
                            :revision (ebp-org-subtree-revision ref)
                            :ref ref)))
        (jetpacs-app-defer-refresh params)
        (jetpacs-flow-continue
         (lambda () (bloom-structure--prompt-refile context params 'document)))))))

(defun bloom-metadata--on-org-id (args params)
  "Give ARGS' heading an ID property and refresh PARAMS' surface."
  (if (not (bloom-metadata--current-p args))
      'stale
    (bloom-metadata--handling "org-id"
      (bloom-metadata--mutate (plist-get args :notebook-id)
                              (plist-get args :heading-id)
                              (lambda () (org-id-get-create)))
      (jetpacs-app-defer-refresh params))))

;;;; Registration

(defun bloom-metadata-register ()
  "Register the metadata sheet's actions idempotently."
  (with-jetpacs-owner bloom-owner
    (jetpacs-defaction "bloom.metadata.open" #'bloom-metadata--on-open
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t))
                       :doc "Open the metadata sheet over the current note")
    (jetpacs-defaction "bloom.metadata.sheet" #'bloom-metadata--on-sheet
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t))
                       :doc "Record that the metadata sheet was dismissed")
    (jetpacs-defaction "bloom.metadata.set" #'bloom-metadata--on-set
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t)
                               (:name field :type "enum" :required t)
                               (:name value :type "text" :required t))
                       :doc "Set the note's TODO state or priority from the sheet")
    (jetpacs-defaction "bloom.metadata.tag" #'bloom-metadata--on-tag
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t)
                               (:name op :type "enum" :required t)
                               (:name tag :type "text"))
                       :doc "Add the typed tags to the note, or remove one")
    (jetpacs-defaction "bloom.metadata.dates" #'bloom-metadata--on-dates
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t))
                       :doc "Open the planning screen from the sheet's dates pill")
    (jetpacs-defaction "bloom.metadata.note" #'bloom-metadata--on-note
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t))
                       :doc "Log a timestamped note in the heading's LOGBOOK")
    (jetpacs-defaction "bloom.metadata.refile" #'bloom-metadata--on-refile
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t))
                       :doc "Refile the open note through Bloom's refile prompt")
    (jetpacs-defaction "bloom.metadata.org-id" #'bloom-metadata--on-org-id
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t))
                       :doc "Give the open note an ID property")
    (jetpacs-defaction "bloom.state.open" #'bloom-metadata--on-state-open
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t)
                               (:name screen :type "enum" :required t))
                       :doc "Open the State picker for a heading")
    (jetpacs-defaction "bloom.state.pick" #'bloom-metadata--on-state-pick
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t)
                               (:name value :type "text" :required t))
                       :doc "Set the picked heading's TODO state, or none")
    (jetpacs-defaction "bloom.state.close" #'bloom-metadata--on-state-close
                       :doc "Record that the State picker was dismissed")
    (jetpacs-defaction "bloom.note.add" #'bloom-metadata--on-note-add
                       :args '((:name notebook-id :type "ref" :required t)
                               (:name heading-id :type "ref" :required t))
                       :doc "Log a timestamped note in a heading's LOGBOOK"))
  t)

(defun bloom-metadata-unregister ()
  "Unregister the sheet's actions and take the sheet down."
  (dolist (verb bloom-metadata--verbs) (jetpacs-undefaction verb))
  (bloom-metadata--close)
  (setq bloom-metadata--picker nil)
  t)

(provide 'bloom-metadata)
;;; bloom-metadata.el ends here
