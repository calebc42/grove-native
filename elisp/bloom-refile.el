;;; bloom-refile.el --- The Android app's refile sheet -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Bloom 1.11's refile sheet, under the design runtime: pick a notebook,
;; then drill down one heading level at a time, and refile under the last
;; heading picked or at the notebook's top level.  When the heading has an
;; ARCHIVE target, an Archive row comes first; once a refile has happened,
;; a Last used location row follows it.
;;
;; The sheet is the modal `sheet' slot of the screen the refile started
;; from, the Outline or the open note.  Every tap re-pushes that screen.
;; The move itself is `bloom-structure-refile-to': the heading is checked
;; against the revision it was shown with, Org moves it, and the platform
;; offers its one-step undo.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-archive)
(require 'ebp-org)
(require 'jetpacs-widgets)
(require 'jetpacs-design)
(require 'bloom-core)
(require 'bloom-design)
(require 'bloom-library)
(require 'bloom-read)
(require 'bloom-structure)

(declare-function jetpacs-app-defer-refresh "jetpacs-apps" (&optional params))
(declare-function jetpacs-flow-continue "jetpacs-surfaces" (fn))
(declare-function jetpacs-defaction "jetpacs-surfaces")
(declare-function jetpacs-undefaction "jetpacs-surfaces" (name))

(defvar bloom-refile--picker nil
  "The refile sheet that is up, or nil.
A plist: the heading's private :context, the :screen it opened over
\(`outline' or `document'), the :notebook picked so far, and the :path
of heading ids drilled into.")

(defconst bloom-refile--verbs
  '("bloom.refile.notebook" "bloom.refile.heading" "bloom.refile.back"
    "bloom.refile.close" "bloom.refile.confirm" "bloom.refile.archive"
    "bloom.refile.last")
  "Action names owned by the refile sheet.")

(defconst bloom-refile--row-height 47.9
  "One row's height in dp: the 23.9 dp label line between 12 dp paddings.")

;;;; Opening

(defun bloom-refile-open (context params &optional screen)
  "Raise the refile sheet for private CONTEXT over SCREEN, for PARAMS.
SCREEN is `document' for the open note, else the Outline."
  (setq bloom-refile--picker
        (list :context context :screen (or screen 'outline) :notebook nil :path nil))
  (jetpacs-app-defer-refresh params))

;;;; Model

(defun bloom-refile--notebooks ()
  "Return every notebook record, sorted by vault path as the app lists them."
  (sort (copy-sequence (plist-get (bloom-library-snapshot) :notebooks))
        (lambda (a b) (string< (or (plist-get a :relative) "")
                               (or (plist-get b :relative) "")))))

(defun bloom-refile--notebook-label (record)
  "Return RECORD's label: its vault path without the .org."
  (string-remove-suffix ".org" (or (plist-get record :relative)
                                   (plist-get record :file-label) "")))

(defun bloom-refile--records (notebook-id)
  "Return NOTEBOOK-ID's heading records, in file order.
Read from the cached snapshot: the sheet's builders run on every push,
and a refresh schedules another push, which would never stop.  The
handler that picks the notebook refreshes it once."
  (plist-get (bloom-library-outline-snapshot notebook-id) :records))

(defun bloom-refile--children (records parent-id)
  "Return RECORDS directly under PARENT-ID, or the top level for nil."
  (seq-filter (lambda (r) (equal (plist-get r :parent-id) parent-id)) records))

(defun bloom-refile--excluded (records)
  "Return the ids in RECORDS of the refiled heading and its subtree."
  (let* ((context (plist-get bloom-refile--picker :context))
         (source (plist-get context :heading-id))
         (ids (list source))
         (changed t))
    (if (not (equal (plist-get context :notebook-id)
                    (plist-get bloom-refile--picker :notebook)))
        nil
      (while changed
        (setq changed nil)
        (dolist (r records)
          (when (and (member (plist-get r :parent-id) ids)
                     (not (member (plist-get r :id) ids)))
            (push (plist-get r :id) ids)
            (setq changed t))))
      ids)))

(defun bloom-refile--count (n noun)
  "Return \"N NOUN\", plural when N is not one."
  (format "%d %s%s" n noun (if (= n 1) "" "s")))

(defun bloom-refile--crumb (records)
  "Return the line under the title for the current step, given RECORDS."
  (let ((notebook (plist-get bloom-refile--picker :notebook))
        (path (plist-get bloom-refile--picker :path)))
    (cond
     ((null notebook) "Choose a destination notebook")
     ((null path)
      (format "%s › top level · or pick a heading"
              (bloom-refile--notebook-label (bloom-library--notebook-record notebook))))
     (t (string-join
         (cons (bloom-refile--notebook-label (bloom-library--notebook-record notebook))
               (mapcar (lambda (id)
                         (or (plist-get (cl-find id records :key (lambda (r) (plist-get r :id))
                                                 :test #'equal)
                                        :title)
                             "?"))
                       path))
         " › ")))))

(defun bloom-refile--archive-target ()
  "Return the crumb of the heading's own ARCHIVE target, or nil.
The app offers Archive only when the note, an ancestor or its file
names an archive location: a property or a #+ARCHIVE keyword."
  (let ((ref (plist-get (plist-get bloom-refile--picker :context) :ref)))
    (ignore-errors
      (let ((marker (ebp-org-resolve-ref ref)))
        (unwind-protect
            (with-current-buffer (marker-buffer marker)
              (org-with-wide-buffer
               (goto-char marker)
               (let ((location (or (org-entry-get nil "ARCHIVE" t)
                                   (and (local-variable-p 'org-archive-location)
                                        org-archive-location))))
                 (when (and (stringp location) (string-match "\\`\\(.*\\)::\\(.*\\)\\'" location))
                   (let* ((file (match-string 1 location))
                          (heading (string-trim
                                    (replace-regexp-in-string "\\`\\*+[ \t]*" ""
                                                              (match-string 2 location))))
                          (label (if (string-empty-p file)
                                     (file-name-base (buffer-file-name))
                                   (file-name-base
                                    (format file (file-name-nondirectory (buffer-file-name)))))))
                     (if (string-empty-p heading)
                         (concat label " › top level")
                       (concat label " › " heading)))))))
          (set-marker marker nil))))))

(defun bloom-refile--last-crumb ()
  "Return the crumb of the last refile destination, or nil when there is none."
  (when (bloom-structure--last-destination-valid-p)
    (let* ((last bloom-structure--last-refile-destination)
           (notebook (plist-get last :notebook-id))
           (heading (plist-get last :heading-id))
           (label (bloom-refile--notebook-label (bloom-library--notebook-record notebook))))
      (if (equal heading "top")
          (concat label " › top level")
        (let* ((records (bloom-refile--records notebook))
               (by-id (lambda (id) (cl-find id records :key (lambda (r) (plist-get r :id))
                                            :test #'equal)))
               (cursor (funcall by-id heading))
               trail)
          (while cursor
            (push (plist-get cursor :title) trail)
            (setq cursor (funcall by-id (plist-get cursor :parent-id))))
          (string-join (cons label trail) " › "))))))

;;;; The sheet

(defun bloom-refile--text (role text &optional ink)
  "Return TEXT in refile text ROLE, optionally in INK."
  (bloom-read--text (concat "refile-" role) text ink))

(defun bloom-refile--styled (styles node)
  "Return NODE under refile STYLES, named without their prefix."
  (jetpacs-design-styled (mapcar (lambda (s) (concat "bloom.refile." s)) styles)
                         (list node)))

(defun bloom-refile--tap (styles action child name &optional alignment)
  "Return CHILD in a box under STYLES dispatching ACTION, called NAME.
ALIGNMENT places CHILD in the box, at its start by default."
  (bloom-refile--styled styles
                        (jetpacs-with-semantics
                         (jetpacs-box child :alignment (or alignment "center_start")
                                      :on-tap action)
                         :name name)))

(defun bloom-refile--pinned (style glyph title sub action)
  "Return a pinned row in STYLE dispatching ACTION: GLYPH, TITLE over SUB, an arrow."
  (bloom-refile--tap
   (list style) action
   (jetpacs-row
    (bloom-refile--text "glyph" glyph "primary")
    (jetpacs-spacer :width 10)
    (jetpacs-with-attrs
     (jetpacs-column (bloom-refile--text "pinned" title "on-background")
                     (bloom-refile--text "sub" sub "muted"))
     :weight 1)
    (bloom-refile--text "arrow" "→" "primary")
    :align "center" :fill t)
   title))

(defun bloom-refile--row (icon label sub action)
  "Return a destination row: ICON or glyph, LABEL, SUB, dispatching ACTION."
  (bloom-refile--tap
   '("row") action
   (apply #'jetpacs-row
          (delq nil
                (list
                 (if (string-prefix-p "glyph:" icon)
                     (bloom-refile--text "glyph" (substring icon 6) "primary")
                   (jetpacs-icon icon :size 15 :color (bloom-design-color "primary")))
                 (jetpacs-spacer :width 10)
                 (jetpacs-with-attrs
                  (jetpacs-design-styled '("bloom.t.refile-label" "bloom.fg.on-background")
                                         (list (jetpacs-text label :max-lines 1)))
                  :weight 1)
                 (and sub (jetpacs-spacer :width 8))
                 (and sub (bloom-refile--text "sub" sub "faint"))
                 :align "center" :fill t)))
   label))

(defun bloom-refile--rows (records)
  "Return the list rows for the current step, given the picked notebook's RECORDS."
  (let ((notebook (plist-get bloom-refile--picker :notebook)))
    (if (null notebook)
        (mapcar (lambda (record)
                  (bloom-refile--row
                   "book" (bloom-refile--notebook-label record)
                   (and (plist-get record :note-count)
                        (bloom-refile--count (plist-get record :note-count) "heading"))
                   (jetpacs-action "bloom.refile.notebook"
                                   :args (list :notebook-id (plist-get record :id)))))
                (bloom-refile--notebooks))
      (let* ((excluded (bloom-refile--excluded records))
             (rows (seq-remove (lambda (r) (member (plist-get r :id) excluded))
                               (bloom-refile--children
                                records (car (last (plist-get bloom-refile--picker :path)))))))
        (or (mapcar (lambda (r)
                      (let ((n (length (bloom-refile--children records (plist-get r :id)))))
                        (bloom-refile--row
                         "glyph:✳" (or (plist-get r :title) "")
                         (and (> n 0) (bloom-refile--count n "heading"))
                         (jetpacs-action "bloom.refile.heading"
                                         :args (list :heading-id (plist-get r :id))))))
                    rows)
            (list (jetpacs-with-attrs (bloom-refile--text "empty" "No sub-headings here" "faint")
                                      :pad '(:top 12 :bottom 12))))))))

(defun bloom-refile-sheet ()
  "Return the app's refile sheet for the open picker."
  (let* ((notebook (plist-get bloom-refile--picker :notebook))
         (records (and notebook (bloom-refile--records notebook)))
         (rows (bloom-refile--rows records))
         (archive (bloom-refile--archive-target))
         (last (bloom-refile--last-crumb))
         (count (length rows)))
    (bloom-design-screen-scope
     (bloom-design-refile-styles)
     (list
      (jetpacs-with-attrs
       (apply
        #'jetpacs-column
        (append
         (and archive
              (list (bloom-refile--pinned "archive" "◆" "Archive" archive
                                          (jetpacs-action "bloom.refile.archive"))
                    (jetpacs-spacer :height 10)))
         (and last
              (list (bloom-refile--pinned "last" "↺" "Last used location" last
                                          (jetpacs-action "bloom.refile.last"))
                    (jetpacs-spacer :height 10)))
         (list
          (jetpacs-row
           (and notebook
                (bloom-refile--tap '("back") (jetpacs-action "bloom.refile.back")
                                   (bloom-refile--text "back" "←" "on-background")
                                   "Back" "center"))
           (and notebook (jetpacs-spacer :width 10))
           (jetpacs-column (bloom-refile--text "title" "Refile 1 note" "on-background")
                           (bloom-refile--text "crumb" (bloom-refile--crumb records) "muted"))
           :align "center")
          (jetpacs-spacer :height 12)
          ;; The app caps the list at 380 dp and scrolls it.
          (jetpacs-with-attrs
           (apply #'jetpacs-lazy-column (append rows (list :spacing 8)))
           :height (min 380 (+ (* count bloom-refile--row-height) (* 8 (max 0 (1- count))))))
          (jetpacs-spacer :height 12)
          (bloom-refile--styled '("divider") (jetpacs-box))
          (jetpacs-with-attrs
           (jetpacs-row
            (bloom-refile--tap '("cancel") (jetpacs-action "bloom.refile.close")
                               (bloom-refile--text "button" "Cancel" "muted") "Cancel")
            (jetpacs-with-attrs
             (bloom-refile--styled
              (list (if notebook "confirm-on" "confirm"))
              (jetpacs-with-semantics
               (jetpacs-box (bloom-refile--text "button" "Refile here"
                                                (if notebook "on-primary" "faint"))
                            :alignment "center"
                            :on-tap (and notebook (jetpacs-action "bloom.refile.confirm")))
               :name "Refile here"))
             :weight 1)
            :spacing 10 :fill t)
           :pad '(:top 12 :bottom 12))
          :fill t)))
       :pad '(:start 14 :end 14))))))

(defun bloom-refile-scaffold-args (screen)
  "Return the scaffold's sheet arguments for the refile sheet over SCREEN."
  (when (and bloom-refile--picker
             (eq (plist-get bloom-refile--picker :screen) screen))
    ;; Half open, as the app's: its sheet does not skip Material's partial
    ;; state, so a long list starts below the screen's edge.
    (list :sheet (bloom-refile-sheet)
          :sheet-state "partial"
          :on-sheet-change (jetpacs-action "bloom.refile.close"))))

;;;; Actions

(defmacro bloom-refile--handler (&rest body)
  "Run BODY against the open sheet, then re-push; `stale' without one."
  (declare (indent 0))
  `(if (null bloom-refile--picker)
       'stale
     (progn ,@body
            (jetpacs-app-defer-refresh params)
            'accepted)))

(defun bloom-refile--on-notebook (args params)
  "Pick ARGS' notebook as the destination, for PARAMS."
  (let ((notebook (plist-get args :notebook-id)))
    (if (not (bloom-library-resolve-notebook notebook))
        'stale
      (bloom-refile--handler
        (ignore-errors (bloom-library-outline-refresh notebook))
        (setq bloom-refile--picker
              (plist-put (plist-put bloom-refile--picker :notebook notebook) :path nil))))))

(defun bloom-refile--on-heading (args params)
  "Drill into ARGS' heading, which also selects it, for PARAMS."
  (let ((heading (plist-get args :heading-id)))
    (if (not (stringp heading))
        'rejected
      (bloom-refile--handler
        (setq bloom-refile--picker
              (plist-put bloom-refile--picker :path
                         (append (plist-get bloom-refile--picker :path) (list heading))))))))

(defun bloom-refile--on-back (_args params)
  "Step back one heading level, or back to the notebooks, for PARAMS."
  (bloom-refile--handler
    (let ((path (plist-get bloom-refile--picker :path)))
      (if path
          (setq bloom-refile--picker (plist-put bloom-refile--picker :path (butlast path)))
        (setq bloom-refile--picker (plist-put bloom-refile--picker :notebook nil))))))

(defun bloom-refile--on-close (_args params)
  "Take the sheet down, for PARAMS."
  (setq bloom-refile--picker nil)
  (jetpacs-app-defer-refresh params)
  'accepted)

(defun bloom-refile--finish (destination params)
  "Close the sheet and refile to DESTINATION after this event, for PARAMS."
  (let ((context (plist-get bloom-refile--picker :context)))
    (setq bloom-refile--picker nil)
    (jetpacs-app-defer-refresh params)
    (jetpacs-flow-continue
     (lambda () (bloom-structure-refile-to context destination params)))
    'accepted))

(defun bloom-refile--on-confirm (_args params)
  "Refile under the last heading picked, or at the notebook's top, for PARAMS."
  (let ((notebook (plist-get bloom-refile--picker :notebook)))
    (if (null notebook)
        'stale
      (bloom-refile--finish
       (list :notebook-id notebook
             :heading-id (or (car (last (plist-get bloom-refile--picker :path))) "top"))
       params))))

(defun bloom-refile--on-archive (_args params)
  "Archive the heading where Org archives it, for PARAMS."
  (if (null bloom-refile--picker) 'stale (bloom-refile--finish 'archive params)))

(defun bloom-refile--on-last (_args params)
  "Refile to the last destination used, for PARAMS."
  (if (not (and bloom-refile--picker (bloom-structure--last-destination-valid-p)))
      'stale
    (bloom-refile--finish (copy-tree bloom-structure--last-refile-destination) params)))

(defun bloom-refile-register ()
  "Register the refile sheet's actions idempotently."
  (with-jetpacs-owner bloom-owner
    (jetpacs-defaction "bloom.refile.notebook" #'bloom-refile--on-notebook
                       :args '((:name notebook-id :type "ref" :required t))
                       :doc "Pick the notebook to refile into")
    (jetpacs-defaction "bloom.refile.heading" #'bloom-refile--on-heading
                       :args '((:name heading-id :type "ref" :required t))
                       :doc "Drill into a heading to refile under it")
    (jetpacs-defaction "bloom.refile.back" #'bloom-refile--on-back
                       :doc "Step back one level in the refile sheet")
    (jetpacs-defaction "bloom.refile.close" #'bloom-refile--on-close
                       :doc "Take the refile sheet down")
    (jetpacs-defaction "bloom.refile.confirm" #'bloom-refile--on-confirm
                       :doc "Refile the heading where the sheet points")
    (jetpacs-defaction "bloom.refile.archive" #'bloom-refile--on-archive
                       :doc "Archive the heading at its ARCHIVE location")
    (jetpacs-defaction "bloom.refile.last" #'bloom-refile--on-last
                       :doc "Refile the heading to the last destination used"))
  t)

(defun bloom-refile-unregister ()
  "Unregister the refile sheet's actions and take the sheet down."
  (dolist (verb bloom-refile--verbs) (jetpacs-undefaction verb))
  (setq bloom-refile--picker nil)
  t)

(provide 'bloom-refile)
;;; bloom-refile.el ends here
