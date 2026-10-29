;;; bloom-planning.el --- The Android app's Dates screen -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Bloom 1.11's Planning Dates screen, under the design runtime: the
;; shorthand box and its quick tokens, the accent calendar, the
;; SCHEDULED / DEADLINE / ACTIVE tabs, the stamp chips, presets, time and
;; repeat editors, and the Org preview footer with Apply.
;;
;; The draft is `bloom-document--planning', the same one the older
;; Material canvas edits, extended with the screen's own keys: `:tab',
;; `:acts' (the note's dedicated active timestamps), `:act-index',
;; `:note' and `:shorthand'.  Every stamp is held as its Org spelling and
;; parsed and composed through `ebp-org-ts-parse' and `ebp-org-ts-compose',
;; so what Apply writes is exactly what the footer shows.  Every tap
;; changes the draft and re-pushes the screen.
;;
;; The active timestamps are the app's "dedicated" line: one line of only
;; active stamps right after the planning line.  Apply rewrites it, adds
;; it, or removes it, in the same revision-checked write as the planning
;; pair.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'calendar)
(require 'org)
(require 'ebp-org)
(require 'jetpacs-widgets)
(require 'jetpacs-design)
(require 'jetpacs-design-profiles)
(require 'jetpacs-dates)
(require 'bloom-core)
(require 'bloom-design)
(require 'bloom-library)
(require 'bloom-read)
(require 'bloom-document)

(declare-function jetpacs-app-defer-refresh "jetpacs-apps" (&optional params))
(declare-function jetpacs-chrome-pop-screen "jetpacs-chrome" (surface-or-owner))
(declare-function jetpacs-flow-continue "jetpacs-surfaces" (fn))
(declare-function jetpacs-shell-notify "jetpacs-shell" (text &optional surface-or-owner &rest keys))
(declare-function jetpacs-defaction "jetpacs-surfaces")
(declare-function jetpacs-undefaction "jetpacs-surfaces" (name))

(defun bloom-planning--shorthand-field ()
  "Return the shorthand field's id, renewed after every applied entry.
A new id is a new, empty field, as the app clears an entry it applied;
one it cannot read keeps its field and its text."
  (format "bloom-plan-shorthand-%d" (or (bloom-planning--get :shorthand-seq) 0)))

(defun bloom-planning--shorthand-key ()
  "Return the captured shorthand field's key.
Building the screen interns it ahead of the event that carries it."
  (intern (concat ":" (bloom-planning--shorthand-field))))

(defconst bloom-planning--hints '("fri" "+2w" "aug 3" "10-11am" "++1w" "a: sat")
  "The quick tokens under the shorthand box, as the app lists them.")

(defconst bloom-planning--verbs
  '("bloom.plan.day" "bloom.plan.month" "bloom.plan.tab" "bloom.plan.clear"
    "bloom.plan.stamp" "bloom.plan.remove" "bloom.plan.time-on"
    "bloom.plan.time" "bloom.plan.duration" "bloom.plan.repeat-on"
    "bloom.plan.repeat" "bloom.plan.shorthand" "bloom.plan.hint"
    "bloom.plan.apply")
  "Action names owned by the Dates screen.")

(defconst bloom-planning--active-line-re
  "\\`[ \t]*\\(?:<[^<>\n]+>\\(?:--<[^<>\n]+>\\)?[ \t]*\\)+\\'"
  "A line of only active timestamps: the app's dedicated active line.")

;;;; Draft

(defun bloom-planning--get (key)
  "Return draft KEY."
  (plist-get bloom-document--planning key))

(defun bloom-planning--put (key value)
  "Set draft KEY to VALUE."
  (setq bloom-document--planning
        (plist-put bloom-document--planning key value)))

(defun bloom-planning--stamp (string)
  "Return STRING's parsed timestamp plist, or nil for none."
  (and (stringp string) (not (string-empty-p string))
       (ebp-org-ts-parse string)))

(defun bloom-planning--spell (parts)
  "Return the Org spelling of timestamp PARTS, active, or \"\" for nil."
  (or (and parts
           (ebp-org-ts-compose
            (append (list :active t)
                    (cl-loop for (k v) on parts by #'cddr
                             unless (memq k '(:active :range-end))
                             append (list k v)))))
      ""))

(defun bloom-planning--tab ()
  "Return the draft's tab, `scheduled', `deadline' or `active'."
  (or (bloom-planning--get :tab) "scheduled"))

(defun bloom-planning--entries ()
  "Return the current tab's stamps, as parsed plists."
  (pcase (bloom-planning--tab)
    ("scheduled" (delq nil (list (bloom-planning--stamp (bloom-planning--get :scheduled)))))
    ("deadline" (delq nil (list (bloom-planning--stamp (bloom-planning--get :deadline)))))
    (_ (delq nil (mapcar #'bloom-planning--stamp (bloom-planning--get :acts))))))

(defun bloom-planning--current ()
  "Return the stamp the editor below the chips edits, or nil."
  (let ((entries (bloom-planning--entries)))
    (if (equal (bloom-planning--tab) "active")
        (nth (min (or (bloom-planning--get :act-index) 0)
                  (max 0 (1- (length entries))))
             entries)
      (car entries))))

(defun bloom-planning--set-current (parts)
  "Replace the current tab's edited stamp with PARTS, or add it."
  (pcase (bloom-planning--tab)
    ("scheduled" (bloom-planning--put :scheduled (bloom-planning--spell parts)))
    ("deadline" (bloom-planning--put :deadline (bloom-planning--spell parts)))
    (_
     (let* ((acts (copy-sequence (bloom-planning--get :acts)))
            (index (or (bloom-planning--get :act-index) 0)))
       (if (null acts)
           (setq acts (list (bloom-planning--spell parts)) index 0)
         (setq index (min index (1- (length acts))))
         (setf (nth index acts) (bloom-planning--spell parts)))
       (bloom-planning--put-acts acts (bloom-planning--spell parts))))))

(defun bloom-planning--put-acts (acts &optional selected)
  "Store ACTS sorted by date, selecting the stamp spelled SELECTED."
  (let ((sorted (sort (copy-sequence acts)
                      (lambda (a b) (string< (ebp-org-ts-date a) (ebp-org-ts-date b))))))
    (bloom-planning--put :acts sorted)
    (bloom-planning--put :act-index
                         (max 0 (or (and selected (cl-position selected sorted :test #'equal))
                                    (min (or (bloom-planning--get :act-index) 0)
                                         (max 0 (1- (length sorted)))))))))

(defun bloom-planning--covers-p (parts day)
  "Non-nil when stamp PARTS falls on ISO DAY."
  (let ((date (plist-get parts :date))
        (end (or (plist-get parts :range-end) (plist-get parts :date))))
    (and date (not (string< day date)) (not (string< end day)))))

(defun bloom-planning--show-month (date)
  "Show DATE's month in the calendar, refreshing its marks when it changes."
  (when (and date (jetpacs-dates-valid-p date))
    (let ((month (substring date 0 7)))
      (unless (equal month (bloom-planning--get :month))
        (bloom-planning--put :month month)
        (bloom-document--planning-refresh-marks)))))

(defun bloom-planning--active-stamps-at (ref)
  "Return the dedicated active timestamps of the heading at REF."
  (let ((marker (ebp-org-resolve-ref ref)))
    (unwind-protect
        (with-current-buffer (marker-buffer marker)
          (org-with-wide-buffer
           (goto-char marker)
           (bloom-planning--goto-active-slot)
           (let ((line (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position)))
                 stamps)
             (when (and (not (org-at-heading-p))
                        (string-match-p bloom-planning--active-line-re line))
               (let ((start 0))
                 (while (string-match "<[^<>\n]+>\\(?:--<[^<>\n]+>\\)?" line start)
                   (push (match-string 0 line) stamps)
                   (setq start (match-end 0)))))
             (nreverse stamps))))
      (set-marker marker nil))))

(defun bloom-planning--goto-active-slot ()
  "Move to the line after the heading at point and its planning line."
  (org-back-to-heading t)
  (forward-line 1)
  (when (looking-at-p org-planning-line-re)
    (forward-line 1)))

(defun bloom-planning-prepare (explicit-focus)
  "Add the Dates screen's own keys to the planning draft just opened.
EXPLICIT-FOCUS is the focus the opener asked for, or nil; without one
the screen opens on the app's choice: DEADLINE when only a deadline is
set, ACTIVE when only active timestamps are, else SCHEDULED."
  (when bloom-document--planning
    (let* ((ref (bloom-library-resolve-heading
                 (bloom-planning--get :notebook-id)
                 (bloom-planning--get :heading-id)))
           (acts (and ref (ignore-errors (bloom-planning--active-stamps-at ref))))
           (scheduled (bloom-planning--get :scheduled))
           (deadline (bloom-planning--get :deadline))
           (tab (cond
                 (explicit-focus explicit-focus)
                 ((and (string-empty-p scheduled) (not (string-empty-p deadline))) "deadline")
                 ((and (string-empty-p scheduled) (string-empty-p deadline) acts) "active")
                 (t "scheduled"))))
      (bloom-planning--put :title
                           (or (ignore-errors (plist-get (bloom-document--current-info) :headline))
                               ""))
      (bloom-planning--put :acts acts)
      (bloom-planning--put :act-index 0)
      (bloom-planning--put :tab tab)
      (bloom-planning--put :note nil)
      (bloom-planning--put :shorthand nil)
      (bloom-planning--put :echo nil)
      (bloom-planning--show-month
       (or (plist-get (bloom-planning--current) :date)
           (bloom-planning--get :today))))))

;;;; Shorthand

(defconst bloom-planning--weekdays
  '(("sun" . 0) ("mon" . 1) ("tue" . 2) ("wed" . 3) ("thu" . 4) ("fri" . 5) ("sat" . 6))
  "Weekday abbreviations by `calendar-day-of-week' number.")

(defconst bloom-planning--months
  '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec")
  "Month abbreviations, January first.")

(defun bloom-planning--next-weekday (today day)
  "Return the first ISO date after TODAY falling on weekday DAY."
  (let* ((now (calendar-day-of-week (jetpacs-dates-parts today)))
         (delta (mod (- day now) 7)))
    (jetpacs-dates-shift today (if (zerop delta) 7 delta) 'day)))

(defun bloom-planning--shift (today n unit)
  "Return ISO TODAY moved N of UNIT, a character among d, w, m and y."
  (pcase unit
    (?w (jetpacs-dates-shift today n 'week))
    (?m (jetpacs-dates-shift today n 'month))
    (?y (jetpacs-dates-shift today (* 12 n) 'month))
    (_ (jetpacs-dates-shift today n 'day))))

(defun bloom-planning--clock (hour minute meridiem)
  "Return HOUR, MINUTE and MERIDIEM strings as HH:MM, or nil."
  (let ((h (and hour (string-to-number hour)))
        (m (if (or (null minute) (string-empty-p minute)) 0 (string-to-number minute))))
    (when h
      (when (and (equal meridiem "pm") (< h 12)) (setq h (+ h 12)))
      (when (and (equal meridiem "am") (= h 12)) (setq h 0))
      (and (< h 24) (< m 60) (format "%02d:%02d" h m)))))

(defun bloom-planning-parse-shorthand (raw today)
  "Parse the app's shorthand RAW relative to ISO TODAY.
Return nil for blank input, the symbol `unrecognised', or a plist of
:target (\"scheduled\", \"deadline\" or \"active\"), :date, :time, :end
and :repeater, each nil when RAW does not give it.  The grammar is the
app's own: a target prefix (d:, s:, a:), a repeater (++1w, .+2d, every
week), a date (ISO, +2w, today, tomorrow, weekend, next week, next
month, a weekday, aug 3), and a time (10-11am, 14:30, 9pm)."
  (let ((s (downcase (string-trim (or raw ""))))
        target date time end repeater)
    (cl-flet ((blank (start stop) (setq s (concat (substring s 0 start) " " (substring s stop)))))
      (unless (string-empty-p s)
        (cond
         ((string-match "\\`\\(?:deadline\\|dead\\|dl\\|d\\)[ \t]*:[ \t]*" s)
          (setq target "deadline") (blank 0 (match-end 0)))
         ((string-match "\\`\\(?:scheduled\\|sched\\|s\\)[ \t]*:[ \t]*" s)
          (setq target "scheduled") (blank 0 (match-end 0)))
         ((string-match "\\`\\(?:active\\|act\\|a\\)[ \t]*:[ \t]*" s)
          (setq target "active") (blank 0 (match-end 0))))
        (cond
         ((string-match "\\(\\+\\+\\|\\.\\+\\)\\([0-9]+\\)[ \t]*\\([dwmyh]\\)" s)
          (setq repeater (concat (match-string 1 s) (match-string 2 s) (match-string 3 s)))
          (blank (match-beginning 0) (match-end 0)))
         ((string-match "every[ \t]*\\([0-9]+\\)?[ \t]*\\(day\\|week\\|month\\|year\\|hour\\|[dwmyh]\\)s?" s)
          (setq repeater (format "+%s%c" (or (match-string 1 s) "1")
                                 (aref (match-string 2 s) 0)))
          (blank (match-beginning 0) (match-end 0))))
        (cond
         ((and (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" s)
               (jetpacs-dates-valid-p (match-string 0 s)))
          (setq date (match-string 0 s))
          (blank (match-beginning 0) (match-end 0)))
         ((string-match "\\(?:\\`\\|[ \t]\\)\\+\\([0-9]+\\)[ \t]*\\([dwmy]\\)" s)
          (setq date (bloom-planning--shift today (string-to-number (match-string 1 s))
                                            (aref (match-string 2 s) 0)))
          (blank (match-beginning 0) (match-end 0)))
         (t
          (cl-loop
           for (re . resolve)
           in `(("today\\|tod\\b" . ,(lambda () today))
                ("tomorrow\\|tmr\\|tom\\b" . ,(lambda () (jetpacs-dates-shift today 1 'day)))
                ("\\(?:this[ \t]*\\)?weekend" . ,(lambda () (bloom-planning--next-weekday today 6)))
                ("next[ \t]*week" . ,(lambda () (bloom-planning--next-weekday today 1)))
                ("next[ \t]*month" . ,(lambda () (jetpacs-dates-shift today 1 'month)))
                ("\\(mon\\|tues\\|tue\\|thurs\\|thur\\|thu\\|wed\\|fri\\|sat\\|sun\\)[a-z]*"
                 . ,(lambda ()
                      (bloom-planning--next-weekday
                       today (cdr (assoc (substring (match-string 1 s) 0 3)
                                         bloom-planning--weekdays)))))
                ("\\(jan\\|feb\\|mar\\|apr\\|may\\|jun\\|jul\\|aug\\|sep\\|oct\\|nov\\|dec\\)[a-z]*\\.?[ \t]*\\([0-9]\\{1,2\\}\\)"
                 . ,(lambda ()
                      (let* ((month (1+ (cl-position (match-string 1 s) bloom-planning--months
                                                     :test #'equal)))
                             (day (string-to-number (match-string 2 s)))
                             (year (string-to-number (substring today 0 4)))
                             (this (format "%04d-%02d-%02d" year month day))
                             (next (format "%04d-%02d-%02d" (1+ year) month day)))
                        (cond ((and (jetpacs-dates-valid-p this) (not (string< this today))) this)
                              ((jetpacs-dates-valid-p next) next))))))
           when (string-match re s)
           do (let ((start (match-beginning 0)) (stop (match-end 0))
                    (resolved (funcall resolve)))
                (when resolved
                  (setq date resolved)
                  (blank start stop)
                  (cl-return))))))
        (cond
         ((string-match "\\([0-9]\\{1,2\\}\\)\\(?::\\([0-9]\\{2\\}\\)\\)?[ \t]*\\(am\\|pm\\)?[ \t]*\\(?:-\\|–\\|to\\)[ \t]*\\([0-9]\\{1,2\\}\\)\\(?::\\([0-9]\\{2\\}\\)\\)?[ \t]*\\(am\\|pm\\)?" s)
          (let* ((shared (or (match-string 6 s) (match-string 3 s)))
                 (start (bloom-planning--clock (match-string 1 s) (match-string 2 s)
                                               (or (match-string 3 s) shared))))
            (when start
              (setq time start
                    end (bloom-planning--clock (match-string 4 s) (match-string 5 s) shared))
              (blank (match-beginning 0) (match-end 0)))))
         ((string-match "\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)[ \t]*\\(am\\|pm\\)?" s)
          (setq time (bloom-planning--clock (match-string 1 s) (match-string 2 s) (match-string 3 s))))
         ((string-match "\\([0-9]\\{1,2\\}\\)[ \t]*\\(am\\|pm\\)" s)
          (setq time (bloom-planning--clock (match-string 1 s) nil (match-string 2 s)))))
        (if (or date time repeater)
            (list :target target :date date :time time :end end :repeater repeater)
          'unrecognised)))))

;;;; Mutations of the draft

(defun bloom-planning--tap-day (day)
  "Apply a calendar tap on ISO DAY to the current tab, as the app does."
  (bloom-planning--put :note nil)
  (pcase (bloom-planning--tab)
    ("active"
     (let* ((acts (bloom-planning--get :acts))
            (hit (cl-position-if (lambda (s) (bloom-planning--covers-p (ebp-org-ts-parse s) day))
                                 acts)))
       (if hit
           (let ((removed (ebp-org-ts-parse (nth hit acts))))
             (bloom-planning--put-acts (append (seq-take acts hit) (nthcdr (1+ hit) acts)))
             (bloom-planning--put :note (concat "Removed " (bloom-planning--human removed))))
         (let ((new (bloom-planning--spell (list :date day))))
           (bloom-planning--put-acts (cons new acts) new)
           (bloom-planning--show-month day)))))
    (tab
     (let* ((key (if (equal tab "scheduled") :scheduled :deadline))
            (old (bloom-planning--stamp (bloom-planning--get key))))
       (if (and old (bloom-planning--covers-p old day))
           (progn (bloom-planning--put key "")
                  (bloom-planning--put :note "Cleared — tap a day to set it again."))
         (bloom-planning--put key (bloom-planning--spell
                                   (plist-put (copy-sequence (or old (list :date day)))
                                              :date day)))
         (bloom-planning--show-month day))))))

(defun bloom-planning--apply-shorthand (raw)
  "Apply shorthand RAW to the draft; return non-nil when it was understood."
  (let ((parse (bloom-planning-parse-shorthand raw (bloom-planning--get :today))))
    (cond
     ((null parse) nil)
     ((eq parse 'unrecognised)
      (bloom-planning--put :shorthand raw)
      (bloom-planning--put :echo "Not understood, try “fri”, “+2w”, “aug 3 10-11am”")
      nil)
     (t
      (let ((kind (or (plist-get parse :target) (bloom-planning--tab))))
        (bloom-planning--put :tab kind)
        (let ((parts (copy-sequence (or (bloom-planning--current)
                                        (list :date (or (plist-get parse :date)
                                                        (bloom-planning--get :today)))))))
          (when (plist-get parse :date) (setq parts (plist-put parts :date (plist-get parse :date))))
          (when (plist-get parse :time)
            (setq parts (plist-put (plist-put parts :time (plist-get parse :time))
                                   :end (plist-get parse :end))))
          (when (plist-get parse :repeater)
            (setq parts (plist-put parts :repeater (plist-get parse :repeater))))
          (bloom-planning--set-current parts)
          (bloom-planning--show-month (plist-get parts :date))))
      (bloom-planning--put :shorthand nil)
      (bloom-planning--put :shorthand-seq (1+ (or (bloom-planning--get :shorthand-seq) 0)))
      (bloom-planning--put :echo nil)
      (bloom-planning--put :note nil)
      t))))

(defun bloom-planning--patch (fn)
  "Replace the current stamp with FN of a copy of it."
  (when-let* ((parts (bloom-planning--current)))
    (bloom-planning--set-current (funcall fn (copy-sequence parts)))))

(defun bloom-planning--minutes (time)
  "Return HH:MM TIME as minutes after midnight."
  (+ (* 60 (string-to-number (substring time 0 2))) (string-to-number (substring time 3 5))))

(defun bloom-planning--repeater (cookie)
  "Return COOKIE as (TYPE N UNIT): TYPE \"+\", \"++\" or \".+\"."
  (when (and (stringp cookie)
             (string-match "\\`\\(\\.\\+\\|\\+\\+\\|\\+\\)\\([0-9]+\\)\\([hdwmy]\\)\\'" cookie))
    (list (match-string 1 cookie) (string-to-number (match-string 2 cookie))
          (aref (match-string 3 cookie) 0))))

;;;; Words

(defun bloom-planning--human (parts)
  "Return PARTS the way the app's chips show a stamp: \"Oct 27 14:00\"."
  (let* ((date (plist-get parts :date))
         (today (or (bloom-planning--get :today) date)))
    (concat
     (jetpacs-dates-format date "%b %-d")
     (unless (equal (substring date 0 4) (substring today 0 4))
       (concat ", " (substring date 0 4)))
     (when-let* ((time (plist-get parts :time)))
       (concat " " time (when-let* ((end (plist-get parts :end))) (concat "-" end))))
     (when-let* ((cookie (plist-get parts :repeater))) (concat " " cookie))
     (when-let* ((warning (plist-get parts :warning))) (concat " " warning)))))

(defun bloom-planning--presets (today)
  "Return the app's four day presets from ISO TODAY as (LABEL . DATE)."
  (mapcar (lambda (pair)
            (cons (format "%s · %s" (car pair) (jetpacs-dates-format (cdr pair) "%b %-d"))
                  (cdr pair)))
          `(("Today" . ,today)
            ("Tomorrow" . ,(jetpacs-dates-shift today 1 'day))
            ("This weekend" . ,(bloom-planning--next-weekday today 6))
            ("Next week" . ,(bloom-planning--next-weekday today 1)))))

(defun bloom-planning--unit-name (unit n)
  "Return repeat UNIT's English name for N of them."
  (concat (pcase unit (?d "day") (?w "week") (?m "month") (?y "year") (?h "hour") (_ "week"))
          (if (= n 1) "" "s")))

(defun bloom-planning--interval (n unit)
  "Return the interval words for N UNITs: \"week\", \"2 weeks\"."
  (if (= n 1) (bloom-planning--unit-name unit 1)
    (format "%d %s" n (bloom-planning--unit-name unit n))))

(defun bloom-planning--kind-words (type)
  "Return repeater TYPE's phrase in the app's sentence."
  (pcase type
    ("++" "skip the ones I missed")
    (".+" "count from when I finish")
    (_ "keep the original rhythm")))

(defun bloom-planning--kind-hint (type n unit)
  "Return the app's explanation of repeater TYPE every N UNITs."
  (let ((interval (if (= n 1) (concat "one " (bloom-planning--unit-name unit 1))
                    (bloom-planning--interval n unit))))
    (pcase type
      ("++" (format "Jumps forward in %s steps until it lands after today. Missed rounds are dropped." interval))
      (".+" (format "Next date is %s after the day you actually mark it DONE." interval))
      (_ (format "Moves on by exactly %s, so if you were late the new date can still be in the past." interval)))))

;;;; Pieces

(defun bloom-planning--text (role text &optional ink)
  "Return TEXT in Dates text ROLE, optionally in INK."
  (bloom-read--text (concat "plan-" role) text ink))

(defun bloom-planning--styled (styles node)
  "Return NODE under STYLES, Dates box names without their prefix."
  (jetpacs-design-styled (mapcar (lambda (s) (concat "bloom.plan." s)) styles)
                         (list node)))

(defun bloom-planning--tap (styles action child &optional name)
  "Return CHILD in a box under STYLES dispatching ACTION, called NAME."
  (bloom-planning--styled
   styles
   (let ((box (jetpacs-box child :alignment "center" :on-tap action)))
     (if (and name (not (string-empty-p name)))
         (jetpacs-with-semantics box :name name)
       box))))

(defun bloom-planning--act (name &rest args)
  "Return Dates action NAME with ARGS."
  (jetpacs-action name :args args))

(defun bloom-planning--accent (tab)
  "Return TAB's ink and soft fill color names."
  (pcase tab
    ("deadline" '("error" . "error-soft"))
    ("active" '("violet" . "violet-soft"))
    (_ '("info" . "info-soft"))))

(defun bloom-planning--switch (on action name)
  "Return the app's 40x23 switch, ON or off, dispatching ACTION, called NAME."
  (bloom-planning--tap
   (list (if on "switch-on" "switch-off"))
   action
   (jetpacs-with-attrs
    (bloom-planning--styled '("thumb") (jetpacs-box))
    :pad (list :start (if on 19.5 2.5) :top 2.5))
   name))

(defun bloom-planning--chip (label selected action)
  "Return a preset or unit chip LABEL, filled when SELECTED, for ACTION."
  ;; One line, as the app's: a chip with no room left is clipped, not wrapped.
  (bloom-planning--tap (list (if selected "chip-on" "chip"))
                       action
                       (jetpacs-design-styled
                        (list "bloom.t.plan-chip"
                              (concat "bloom.fg." (if selected "on-primary" "muted")))
                        (list (jetpacs-text label :max-lines 1)))
                       label))

(defun bloom-planning--mini (label action)
  "Return a duration chip LABEL dispatching ACTION."
  (bloom-planning--tap '("mini") action (bloom-planning--text "mini" label "muted") label))

;;;; The screen

(defun bloom-planning--header (back)
  "Return the header: BACK, the note's title, and Clear."
  (jetpacs-with-attrs
   (jetpacs-row
    (bloom-planning--tap '("back") back
                         (jetpacs-icon "arrow_back" :size 21
                                       :color (bloom-design-color "on-background")
                                       :content-description "Close")
                         "Close")
    (jetpacs-with-attrs
     (jetpacs-design-styled '("bloom.t.plan-title")
                            (list (jetpacs-text (or (bloom-planning--get :title) "")
                                                :max-lines 1)))
     :weight 1)
    (bloom-planning--tap '("clear") (bloom-planning--act "bloom.plan.clear")
                         (bloom-planning--text "clear" "Clear" "muted") "Clear")
    :spacing 4 :align "center" :fill t)
   ;; Measured on device: the app's header is 8 dp below the status bar
   ;; and 40 dp tall; the receiver honours top padding only on a bar with
   ;; an explicit height.
   :height 56 :pad '(:start 10 :end 10 :top 16)))

(defun bloom-planning--shorthand ()
  "Return the shorthand box, its echo and its quick tokens."
  (let* ((field (bloom-planning--shorthand-field))
         (submit (progn (bloom-planning--shorthand-key)
                        (jetpacs-action "bloom.plan.shorthand" :capture-fields (list field))))
         (echo (bloom-planning--get :echo)))
    (append
     (list
      (bloom-planning--styled
       '("shorthand")
       (jetpacs-row
        (bloom-planning--text "input" "›" "faint")
        (jetpacs-with-attrs
         (jetpacs-design-scope
          nil nil
          (list (jetpacs-text-input field
                                    :value (or (bloom-planning--get :shorthand) "")
                                    :hint "d: aug 5 ++1m" :single-line t :max-length 128
                                    :hide-keyboard-on-submit t
                                    :on-submit submit))
          :component-styles
          (list (jetpacs-design-component-style "text-field.outlined" '("bloom.plan.input"))
                (jetpacs-design-component-style "text-field.text" '("bloom.t.plan-input"))
                (jetpacs-design-component-style "text-field.placeholder"
                                                '("bloom.t.plan-input" "bloom.fg.faint"))))
         :weight 1)
        (bloom-planning--tap '("set") submit (bloom-planning--text "set" "Set" "faint") "Set")
        :spacing 8 :align "center" :fill t)))
     (and echo
          (list (jetpacs-with-attrs (bloom-planning--text "hint" echo "error")
                                    :pad '(:start 4 :end 4 :top 7 :bottom 2))))
     (list
      (jetpacs-with-attrs
       (apply #'jetpacs-flow-row
              (append
               (mapcar (lambda (hint)
                         (bloom-planning--tap '("hint") (jetpacs-action "bloom.plan.hint" :args (list :hint hint) :capture-fields (list field))
                                              (bloom-planning--text "hint" hint "faint") hint))
                       bloom-planning--hints)
               (list :spacing 5 :run-spacing 5)))
       :pad '(:top 8))))))

(defun bloom-planning--day-cell (day today entries ring marks)
  "Return the calendar cell for ISO DAY, or a blank one for nil.
TODAY is the device's day, ENTRIES the current tab's stamps, RING the
other tabs' dates as an alist of (DATE . INK), MARKS the planned days."
  (let* ((tab (bloom-planning--tab))
         (hit (and day (cl-position-if (lambda (e) (bloom-planning--covers-p e day)) entries)))
         (selected (and hit (or (not (equal tab "active"))
                                (= hit (or (bloom-planning--get :act-index) 0)))))
         (secondary (and day (not hit) (cdr (assoc day ring))))
         (dot (and day (not hit) (not secondary)
                   (cond ((equal day today) "dot-today")
                         ((assoc day marks) "dot-mark"))))
         (styles (cond (selected '("cell" "cell-on"))
                       (hit '("cell" "cell-soft"))
                       (secondary (list "cell" (concat "ring-" secondary)))
                       ((equal day today) '("cell" "cell-today"))
                       (t '("cell"))))
         (label (if day (number-to-string (string-to-number (substring day 8 10))) ""))
         (text (cond (selected (bloom-read--text "plan-day-on" label "surface"))
                     (hit (bloom-read--text "plan-day-on" label "plan-accent"))
                     (secondary (bloom-read--text "plan-day-on" label secondary))
                     (t (bloom-planning--text "day" label "on-background")))))
    (jetpacs-with-attrs
     (bloom-planning--styled
      styles
      (let ((cell (apply #'jetpacs-box
                         (append
                          (list (jetpacs-box text :alignment "center"))
                          ;; The dot's centre sits 7 dp above the cell's foot.
                          (and dot (list (jetpacs-column
                                          (jetpacs-spacer :height 29)
                                          (bloom-planning--styled (list dot) (jetpacs-box))
                                          (jetpacs-spacer :height 5)
                                          :align "center")))
                          (list :alignment "center")
                          (and day (list :on-tap (bloom-planning--act "bloom.plan.day" :date day)))))))
        (if day (jetpacs-with-semantics cell :name day) cell)))
     :weight 1)))

(defun bloom-planning--calendar ()
  "Return the app's accent calendar for the draft's month."
  (let* ((month (bloom-planning--get :month))
         (first (concat month "-01"))
         (y (string-to-number (substring month 0 4)))
         (m (string-to-number (substring month 5 7)))
         (leading (calendar-day-of-week (list m 1 y)))
         (len (calendar-last-day-of-month m y))
         (today (bloom-planning--get :today))
         (entries (bloom-planning--entries))
         (tab (bloom-planning--tab))
         (ring (append
                (unless (equal tab "active")
                  (mapcar (lambda (s) (cons (ebp-org-ts-date s) "violet")) (bloom-planning--get :acts)))
                (unless (equal tab "scheduled")
                  (when-let* ((d (ebp-org-ts-date (bloom-planning--get :scheduled)))) (list (cons d "info"))))
                (unless (equal tab "deadline")
                  (when-let* ((d (ebp-org-ts-date (bloom-planning--get :deadline)))) (list (cons d "error"))))))
         (marks (bloom-planning--get :marks)))
    (bloom-planning--styled
     '("calendar")
     (apply
      #'jetpacs-column
      (append
       (list
        (jetpacs-with-attrs
         (jetpacs-row
          (bloom-planning--tap '("arrow") (bloom-planning--act "bloom.plan.month" :delta -1)
                               (bloom-planning--text "arrow" "‹" "muted") "Previous month")
          (jetpacs-with-attrs
           (jetpacs-box (bloom-planning--text "month" (jetpacs-dates-format first "%b %Y")
                                              "on-background")
                        :alignment "center")
           :weight 1)
          (bloom-planning--tap '("arrow") (bloom-planning--act "bloom.plan.month" :delta 1)
                               (bloom-planning--text "arrow" "›" "muted") "Next month")
          :spacing 6 :align "center" :fill t)
         :pad '(:bottom 8))
        (apply #'jetpacs-row
               (append
                (mapcar (lambda (d)
                          (jetpacs-with-attrs
                           (jetpacs-box (bloom-planning--text "weekday" d "faint")
                                        :alignment "center")
                           :weight 1 :pad '(:bottom 4)))
                        '("S" "M" "T" "W" "T" "F" "S"))
                (list :spacing 2 :fill t))))
       (cl-loop
        for row below 6
        collect
        (jetpacs-with-attrs
         (apply #'jetpacs-row
                (append
                 (cl-loop for col below 7
                          for n = (1+ (- (+ (* row 7) col) leading))
                          collect (bloom-planning--day-cell
                                   (and (<= 1 n len) (format "%s-%02d" month n))
                                   today entries ring marks))
                 (list :spacing 2 :fill t)))
         :pad '(:bottom 2)))
       (list :fill t))))))

(defun bloom-planning--tabs ()
  "Return the SCHEDULED, DEADLINE and ACTIVE tab buttons."
  (let ((tab (bloom-planning--tab))
        (count (length (bloom-planning--get :acts))))
    (jetpacs-with-attrs
     (apply
      #'jetpacs-row
      (append
       (mapcar
        (pcase-lambda (`(,key ,icon ,label))
          (let ((on (equal key tab)))
            (jetpacs-with-attrs
             (bloom-planning--tap
              (list (if on "tab-on" "tab"))
              (bloom-planning--act "bloom.plan.tab" :tab key)
              (jetpacs-row
               (jetpacs-icon icon :size 14
                             :color (bloom-design-color (if on (car (bloom-planning--accent key)) "faint")))
               (bloom-planning--text "tab" (if (and (equal key "active") (> count 1))
                                               (format "%s %d" label count)
                                             label)
                                     (if on (car (bloom-planning--accent key)) "faint"))
               :spacing 5 :align "center")
              label)
             :weight 1)))
        '(("scheduled" "calendar_month" "SCHEDULED")
          ("deadline" "flag_filled" "DEADLINE")
          ("active" "fiber_manual_record_filled" "ACTIVE")))
       (list :spacing 6 :fill t)))
     :pad '(:top 14))))

(defun bloom-planning--stamps (entries)
  "Return the count line and chips for the current tab's ENTRIES."
  (let* ((tab (bloom-planning--tab))
         (active (equal tab "active"))
         (count (length entries))
         (index (or (bloom-planning--get :act-index) 0)))
    (list
     (jetpacs-with-attrs
      (bloom-planning--text "count" (if (= count 1) "1 timestamp" (format "%d timestamps" count))
                            "plan-accent")
      :pad '(:start 3 :end 3 :top 14))
     (jetpacs-with-attrs
      (apply
       #'jetpacs-flow-row
       (append
        (cl-loop
         for parts in entries for i from 0
         for on = (or (not active) (= i index))
         collect
         (bloom-planning--styled
          (list (if on "stamp-on" "stamp"))
          (jetpacs-row
           (jetpacs-with-semantics
            (jetpacs-box (bloom-planning--text "stamp" (bloom-planning--human parts)
                                               (if on "plan-accent" "muted"))
                         :on-tap (bloom-planning--act "bloom.plan.stamp" :index i))
            :name (bloom-planning--human parts))
           (bloom-planning--tap '("x") (bloom-planning--act "bloom.plan.remove" :index i)
                                (bloom-planning--text "to" "×" "faint") "Remove")
           :spacing 5 :align "center")))
        (list :spacing 6 :run-spacing 6)))
      :pad '(:top 10)))))

(defun bloom-planning--presets-row (selected-date)
  "Return the four day presets, the one on SELECTED-DATE filled."
  (apply #'jetpacs-flow-row
         (append
          (mapcar (pcase-lambda (`(,label . ,date))
                    (bloom-planning--chip label (equal date selected-date)
                                          (bloom-planning--act "bloom.plan.day"
                                                               :date date :preset t)))
                  (bloom-planning--presets (bloom-planning--get :today)))
          (list :spacing 6 :run-spacing 6))))

(defun bloom-planning--time-field (value placeholder which)
  "Return a time field showing VALUE or PLACEHOLDER, picking WHICH end."
  (jetpacs-time-button (or value placeholder)
                       (bloom-planning--act "bloom.plan.time" :which which)
                       :value (or value "09:00")))

(defun bloom-planning--repeat-card (cookie)
  "Return the repeater card for COOKIE."
  (pcase-let* ((`(,type ,n ,unit) (bloom-planning--repeater cookie))
               (accent (bloom-design-opaque-color
                        (car (bloom-planning--accent (bloom-planning--tab))))))
    (jetpacs-with-attrs
     (bloom-planning--styled
      '("card")
      (jetpacs-column
       (jetpacs-design-styled
        '("bloom.t.plan-sentence" "bloom.fg.on-background")
        (list
         (jetpacs-rich-text
          (list (jetpacs-span "Every ")
                (jetpacs-span (bloom-planning--interval n unit) :color accent :font-weight 600
                              :underline t
                              :on-tap (bloom-planning--act "bloom.plan.repeat" :op "unit"))
                (jetpacs-span ", and if I am late, ")
                (jetpacs-span (bloom-planning--kind-words type) :color accent :font-weight 600
                              :underline t
                              :on-tap (bloom-planning--act "bloom.plan.repeat" :op "kind"))
                (jetpacs-span ".")))))
       (jetpacs-with-attrs
        (jetpacs-row
         (bloom-planning--styled '("cookie") (bloom-planning--text "mini" cookie "plan-accent"))
         (jetpacs-with-attrs
          (bloom-planning--text "kind-hint" (bloom-planning--kind-hint type n unit) "muted")
          :weight 1 :pad '(:top 3))
         :spacing 9 :align "top" :fill t)
        :pad '(:top 10))
       (jetpacs-with-attrs
        (jetpacs-row
         (bloom-planning--tap '("step") (bloom-planning--act "bloom.plan.repeat" :op "dec")
                              (bloom-planning--text "step" "−" "muted") "Fewer")
         (jetpacs-with-attrs
          (jetpacs-box (bloom-planning--text "step-value" (number-to-string n) "on-background")
                       :alignment "center")
          :width 22)
         (bloom-planning--tap '("step") (bloom-planning--act "bloom.plan.repeat" :op "inc")
                              (bloom-planning--text "step" "+" "muted") "More")
         (jetpacs-with-attrs
          (apply #'jetpacs-row
                 (append
                  (list (jetpacs-spacer :weight 1))
                  (mapcar (pcase-lambda (`(,u . ,name))
                            (bloom-planning--chip
                             name (eq unit u)
                             (bloom-planning--act "bloom.plan.repeat" :op "set" :unit (string u))))
                          '((?d . "Day") (?w . "Week") (?m . "Month") (?y . "Year")))
                  (list :spacing 5 :align "center")))
          :weight 1)
         :spacing 9 :align "center" :fill t)
        :pad '(:top 11))
       :fill t))
     :pad '(:top 10))))

(defun bloom-planning--editor (parts)
  "Return the presets, time and repeat editors for the current stamp PARTS."
  (let ((time (plist-get parts :time))
        (end (plist-get parts :end))
        (cookie (plist-get parts :repeater)))
    (jetpacs-with-attrs
     (apply
      #'jetpacs-column
      (delq
       nil
       (list
        (bloom-planning--presets-row (plist-get parts :date))
        (jetpacs-with-attrs
         (jetpacs-row
          (jetpacs-with-attrs
           (jetpacs-row (bloom-planning--text "label" "Time" "on-background")
                        (bloom-planning--text "value"
                                              (concat " · " (if time (concat time (if end (concat " – " end) ""))
                                                              "All day"))
                                              "muted"))
           :weight 1)
          (bloom-planning--switch time (bloom-planning--act "bloom.plan.time-on") "Time")
          :spacing 10 :align "center" :fill t)
         :pad '(:start 2 :end 2 :top 14))
        (and time
             (jetpacs-with-attrs
              (jetpacs-design-scope
               nil nil
               (list
                (jetpacs-row
                 (bloom-planning--time-field time "09:00" "start")
                 (bloom-planning--text "to" "to" "faint")
                 (bloom-planning--time-field end "-" "end")
                 (jetpacs-with-attrs
                  (apply #'jetpacs-row
                         (append (list (jetpacs-spacer :weight 1))
                                 (mapcar (pcase-lambda (`(,label . ,minutes))
                                           (bloom-planning--mini
                                            label (bloom-planning--act "bloom.plan.duration"
                                                                       :minutes minutes)))
                                         '(("30m" . 30) ("1h" . 60) ("2h" . 120)))
                                 (list :spacing 5 :align "center")))
                  :weight 1)
                 :spacing 8 :align "center" :fill t))
               :component-styles
               (list (jetpacs-design-component-style "picker.container" '("bloom.plan.time"))
                     (jetpacs-design-component-style "picker.label" '("bloom.t.plan-input"))))
              :pad '(:top 10)))
        (jetpacs-with-attrs
         (jetpacs-row
          (jetpacs-with-attrs (bloom-planning--text "label" "Repeat" "on-background") :weight 1)
          (bloom-planning--switch cookie (bloom-planning--act "bloom.plan.repeat-on") "Repeat")
          :spacing 10 :align "center" :fill t)
         :pad '(:start 2 :end 2 :top 16))
        (and cookie (bloom-planning--repeater cookie) (bloom-planning--repeat-card cookie))
        :fill t)))
     :pad '(:start 2 :end 2 :top 14 :bottom 2))))

(defun bloom-planning--footer ()
  "Return the Org preview lines and the Apply button."
  (let ((scheduled (bloom-planning--get :scheduled))
        (deadline (bloom-planning--get :deadline)))
    (bloom-planning--styled
     '("footer")
     (jetpacs-column
      (jetpacs-with-attrs
       (apply #'jetpacs-column
              (append
               (mapcar (lambda (s) (bloom-planning--text "preview" s "violet"))
                       (bloom-planning--get :acts))
               (list
                (bloom-planning--text "preview" (concat "SCHEDULED: " (if (string-empty-p scheduled) "-" scheduled))
                                      (if (string-empty-p scheduled) "faint" "syn-timestamp"))
                (bloom-planning--text "preview" (concat "DEADLINE:  " (if (string-empty-p deadline) "-" deadline))
                                      (if (string-empty-p deadline) "faint" "error")))))
       :pad '(:start 2 :end 2 :top 1 :bottom 10))
      (bloom-planning--tap '("apply") (bloom-planning--act "bloom.plan.apply")
                           (bloom-planning--text "apply" "Apply dates" "on-primary")
                           "Apply dates")
      :fill t))))

(defun bloom-planning--tokens ()
  "Return the scope tokens: the profile's colors plus the tab's accent pair."
  (let* ((profile (jetpacs-design-active-profile bloom-design-profile-id))
         (colors (seq-filter (lambda (token) (string-prefix-p "color." (car token)))
                             (bloom-design--profile-pairs (plist-get profile :tokens))))
         (accent (bloom-planning--accent (bloom-planning--tab))))
    (append colors
            (list (cons "color.plan-accent" (cdr (assoc (concat "color." (car accent)) colors)))
                  (cons "color.plan-soft" (cdr (assoc (concat "color." (cdr accent)) colors)))))))

(defun bloom-planning-screen (back)
  "Return the app's Dates screen for the current planning draft, with BACK."
  (let* ((entries (bloom-planning--entries))
         (current (bloom-planning--current))
         (active (equal (bloom-planning--tab) "active"))
         (note (bloom-planning--get :note)))
    (jetpacs-design-profile-scope
     (jetpacs-design-active-profile bloom-design-profile-id)
     (list
      (jetpacs-design-scope
       (bloom-planning--tokens) (bloom-design-planning-styles)
       (list
        (jetpacs-with-semantics
         (append
          (jetpacs-scaffold
          :top-bar (bloom-planning--header back)
          :body
          (jetpacs-column
           (jetpacs-with-attrs
            (apply
             #'jetpacs-lazy-column
             (list
              (jetpacs-with-attrs
               (apply
                #'jetpacs-column
                (append
                 (bloom-planning--shorthand)
                 (list (jetpacs-spacer :height 13) (bloom-planning--calendar))
                 (and note (list (jetpacs-with-attrs (bloom-planning--text "note" note "muted")
                                                     :pad '(:start 3 :end 3 :top 10))))
                 (list
                  (bloom-planning--tabs)
                  (jetpacs-with-attrs
                   (bloom-planning--text
                    "note"
                    (if active
                        "Tap days for separate timestamps · tap one again to remove it"
                      "One day only. Tapping another day moves it; tapping it again clears it.")
                    "muted")
                   :pad '(:start 3 :end 3 :top 10)))
                 (if (null entries)
                     (list (jetpacs-with-attrs (bloom-planning--presets-row nil)
                                               :pad '(:start 2 :end 2 :top 14)))
                   (append (bloom-planning--stamps entries)
                           (and current (list (jetpacs-spacer :height 4)
                                              (bloom-planning--editor current)))))
                 (list :fill t)))
               ;; The app's 8 dp above the canvas is inside the header's bar.
               :pad '(:start 14 :end 14 :bottom 14))))
            :weight 1)
           (bloom-planning--styled '("divider") (jetpacs-box))
           (bloom-planning--footer)
           :fill t))
          ;; The screen has no FAB: keep Bloom's app-level one off it.
          (list :fab nil))
         :pane-title "Dates")))))))

;;;; Actions

(defmacro bloom-planning--handler (&rest body)
  "Run BODY against the open draft, then re-push; `stale' without one."
  (declare (indent 0))
  `(if (null bloom-document--planning)
       'stale
     (progn ,@body
            (jetpacs-app-defer-refresh params)
            'accepted)))

(defun bloom-planning--on-day (args params)
  "Apply ARGS' calendar or preset day to the draft, for PARAMS."
  (let ((date (plist-get args :date)))
    (if (not (jetpacs-dates-valid-p date))
        'rejected
      (bloom-planning--handler
        (if (and (plist-get args :preset) (bloom-planning--current))
            (progn (bloom-planning--patch (lambda (p) (plist-put (plist-put p :date date) :range-end nil)))
                   (bloom-planning--show-month date))
          (bloom-planning--tap-day date))))))

(defun bloom-planning--on-month (args params)
  "Move the calendar by ARGS' month delta, for PARAMS."
  (let ((delta (plist-get args :delta)))
    (if (not (memq delta '(-1 1)))
        'rejected
      (bloom-planning--handler
        (bloom-planning--put :month
                             (substring (jetpacs-dates-shift (concat (bloom-planning--get :month) "-01")
                                                             delta 'month)
                                        0 7))
        (bloom-document--planning-refresh-marks)))))

(defun bloom-planning--on-tab (args params)
  "Select ARGS' tab and show its stamp's month, for PARAMS."
  (let ((tab (plist-get args :tab)))
    (if (not (member tab '("scheduled" "deadline" "active")))
        'rejected
      (bloom-planning--handler
        (bloom-planning--put :tab tab)
        (bloom-planning--put :note nil)
        (bloom-planning--show-month (plist-get (bloom-planning--current) :date))))))

(defun bloom-planning--on-clear (_args params)
  "Clear every date of the draft, for PARAMS."
  (bloom-planning--handler
    (bloom-planning--put :scheduled "")
    (bloom-planning--put :deadline "")
    (bloom-planning--put :acts nil)
    (bloom-planning--put :act-index 0)
    (bloom-planning--put :note nil)))

(defun bloom-planning--on-stamp (args params)
  "Select ARGS' active timestamp for the editor, for PARAMS."
  (let ((index (plist-get args :index)))
    (if (not (natnump index))
        'rejected
      (bloom-planning--handler
        (when (equal (bloom-planning--tab) "active")
          (bloom-planning--put :act-index (min index (max 0 (1- (length (bloom-planning--get :acts))))))
          (bloom-planning--show-month (plist-get (bloom-planning--current) :date)))))))

(defun bloom-planning--on-remove (args params)
  "Remove ARGS' stamp from the current tab, for PARAMS."
  (let ((index (plist-get args :index)))
    (if (not (natnump index))
        'rejected
      (bloom-planning--handler
        (pcase (bloom-planning--tab)
          ("scheduled" (bloom-planning--put :scheduled ""))
          ("deadline" (bloom-planning--put :deadline ""))
          (_ (let ((acts (bloom-planning--get :acts)))
               (bloom-planning--put-acts (append (seq-take acts index) (nthcdr (1+ index) acts))))))
        (bloom-planning--put :note nil)))))

(defun bloom-planning--on-time-on (_args params)
  "Toggle the current stamp between all day and 09:00, for PARAMS."
  (bloom-planning--handler
    (bloom-planning--patch
     (lambda (p) (if (plist-get p :time)
                     (plist-put (plist-put p :time nil) :end nil)
                   (plist-put p :time "09:00"))))))

(defun bloom-planning--on-time (args params)
  "Set ARGS' start or end time to the picked value, for PARAMS."
  (let ((which (plist-get args :which))
        (value (plist-get args :value)))
    (if (not (and (member which '("start" "end"))
                  (bloom-document--planning-time-valid-p value)))
        'rejected
      (bloom-planning--handler
        (bloom-planning--patch
         (lambda (p)
           (if (equal which "start")
               (plist-put p :time value)
             (plist-put (plist-put p :time (or (plist-get p :time) "09:00")) :end value))))))))

(defun bloom-planning--on-duration (args params)
  "End the current stamp ARGS' minutes after its start, for PARAMS."
  (let ((minutes (plist-get args :minutes)))
    (if (not (memq minutes '(30 60 120)))
        'rejected
      (bloom-planning--handler
        (bloom-planning--patch
         (lambda (p)
           (let* ((start (or (plist-get p :time) "09:00"))
                  (end (% (+ (bloom-planning--minutes start) minutes) 1440)))
             (plist-put (plist-put p :time start) :end (format "%02d:%02d" (/ end 60) (% end 60))))))))))

(defun bloom-planning--on-repeat-on (_args params)
  "Toggle the current stamp's repeater, +1w when it starts, for PARAMS."
  (bloom-planning--handler
    (bloom-planning--patch
     (lambda (p) (plist-put p :repeater (if (plist-get p :repeater) nil "+1w"))))))

(defun bloom-planning--on-repeat (args params)
  "Edit the current repeater as ARGS' op says, for PARAMS.
`unit' and `kind' cycle the two tappable words; `inc' and `dec' step
the count within 1..30; `set' picks ARGS' unit."
  (let ((op (plist-get args :op))
        (unit (plist-get args :unit)))
    (if (not (or (member op '("unit" "kind" "inc" "dec"))
                 (and (equal op "set") (member unit '("d" "w" "m" "y")))))
        'rejected
      (bloom-planning--handler
        (bloom-planning--patch
         (lambda (p)
           (pcase-let* ((`(,type ,n ,u) (or (bloom-planning--repeater (plist-get p :repeater))
                                           (list "+" 1 ?w)))
                        (units '(?d ?w ?m ?y))
                        (kinds '("+" "++" ".+")))
             (pcase op
               ("unit" (setq u (nth (% (1+ (or (cl-position u units) 0)) 4) units)))
               ("kind" (setq type (nth (% (1+ (or (cl-position type kinds :test #'equal) 0)) 3) kinds)))
               ("inc" (setq n (min 30 (1+ n))))
               ("dec" (setq n (max 1 (1- n))))
               ("set" (setq u (aref unit 0))))
             (plist-put p :repeater (format "%s%d%c" type n u)))))))))

(defun bloom-planning--on-shorthand (_args params)
  "Apply the shorthand captured in PARAMS, or keep it with the echo."
  (let ((raw (plist-get (plist-get params :fields) (bloom-planning--shorthand-key))))
    (bloom-planning--handler
      (bloom-planning--apply-shorthand (or raw "")))))

(defun bloom-planning--on-hint (args params)
  "Add ARGS' quick token to the shorthand captured in PARAMS."
  (let ((hint (plist-get args :hint))
        (raw (or (plist-get (plist-get params :fields) (bloom-planning--shorthand-key))
                 (bloom-planning--get :shorthand) "")))
    (if (not (member hint bloom-planning--hints))
        'rejected
      (bloom-planning--handler
        (bloom-planning--put :shorthand (if (string-blank-p raw) hint (concat raw " " hint)))
        (bloom-planning--put :echo nil)))))

(defun bloom-planning--write-active-line (stamps)
  "Make the heading at point's dedicated active line hold STAMPS.
The line sits right after the planning line; with no STAMPS it goes."
  (bloom-planning--goto-active-slot)
  (let* ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
         (present (and (not (eobp)) (not (org-at-heading-p))
                       (string-match-p bloom-planning--active-line-re line)))
         (indent (if present
                     (progn (string-match "\\`[ \t]*" line) (match-string 0 line))
                   (make-string (if (bound-and-true-p org-adapt-indentation)
                                    (1+ (save-excursion (org-back-to-heading t) (org-current-level)))
                                  0)
                                ?\s)))
         (text (and stamps (concat indent (string-join stamps " ")))))
    (cond
     ((and present text)
      (delete-region (line-beginning-position) (line-end-position))
      (insert text))
     (present
      (delete-region (line-beginning-position) (min (point-max) (1+ (line-end-position)))))
     (text
      (if (and (eobp) (not (bolp))) (insert "\n" text) (insert text "\n"))))))

(defun bloom-planning--on-apply (_args params)
  "Write the draft's planning pair and active line, then close, for PARAMS."
  (let* ((draft bloom-document--planning)
         (notebook-id (plist-get draft :notebook-id))
         (heading-id (plist-get draft :heading-id))
         (scheduled (plist-get draft :scheduled))
         (deadline (plist-get draft :deadline))
         (acts (plist-get draft :acts)))
    (if (null draft)
        'stale
      (condition-case err
          (let ((ref (or (bloom-library-resolve-heading notebook-id heading-id)
                         (signal 'ebp-org-unresolved nil))))
            (if (not (equal (ebp-org-subtree-revision ref) (plist-get draft :revision)))
                (progn (jetpacs-shell-notify "Note changed on disk; dates not applied"
                                             (plist-get params :surface))
                       'stale)
              (dolist (stamp (append (list scheduled deadline) acts))
                (unless (or (string-empty-p stamp) (ebp-org-ts-parse stamp))
                  (signal 'ebp-org-refused (list 'invalid-stamp stamp))))
              (ebp-org-set-planning-stamp ref 'bloom "SCHEDULED" scheduled)
              (ebp-org-set-planning-stamp ref 'bloom "DEADLINE" deadline)
              (unless (equal acts (bloom-planning--active-stamps-at ref))
                (ebp-org-with-mutation ref 'bloom
                  (bloom-planning--write-active-line acts)))
              (bloom-document--after-mutation notebook-id heading-id)
              (setq bloom-document--planning nil)
              (jetpacs-flow-continue
               (lambda ()
                 (jetpacs-chrome-pop-screen (or (plist-get params :surface) bloom-app-surface))))
              'accepted))
        (ebp-org-unresolved 'stale)
        (ebp-org-refused 'rejected)
        (error
         (message "bloom: dates apply failed (%s)" (car err))
         (jetpacs-shell-notify "Dates were not applied" (plist-get params :surface))
         'rejected)))))

;;;; Registration

(defun bloom-planning-register ()
  "Register the Dates screen's actions idempotently."
  (with-jetpacs-owner bloom-owner
    (jetpacs-defaction "bloom.plan.day" #'bloom-planning--on-day
                       :args '((:name date :type "date" :required t) (:name preset :type "boolean"))
                       :doc "Tap a calendar day or a day preset on the Dates screen")
    (jetpacs-defaction "bloom.plan.month" #'bloom-planning--on-month
                       :args '((:name delta :type "integer" :required t))
                       :doc "Show the previous or next month")
    (jetpacs-defaction "bloom.plan.tab" #'bloom-planning--on-tab
                       :args '((:name tab :type "enum" :required t))
                       :doc "Edit SCHEDULED, DEADLINE or the active timestamps")
    (jetpacs-defaction "bloom.plan.clear" #'bloom-planning--on-clear
                       :doc "Clear every date of the draft")
    (jetpacs-defaction "bloom.plan.stamp" #'bloom-planning--on-stamp
                       :args '((:name index :type "integer" :required t))
                       :doc "Select an active timestamp to edit")
    (jetpacs-defaction "bloom.plan.remove" #'bloom-planning--on-remove
                       :args '((:name index :type "integer" :required t))
                       :doc "Remove a timestamp from the current tab")
    (jetpacs-defaction "bloom.plan.time-on" #'bloom-planning--on-time-on
                       :doc "Toggle the timestamp between all day and a time")
    (jetpacs-defaction "bloom.plan.time" #'bloom-planning--on-time
                       :args '((:name which :type "enum" :required t) (:name value :type "text"))
                       :doc "Set the timestamp's start or end time")
    (jetpacs-defaction "bloom.plan.duration" #'bloom-planning--on-duration
                       :args '((:name minutes :type "integer" :required t))
                       :doc "End the timestamp a fixed time after its start")
    (jetpacs-defaction "bloom.plan.repeat-on" #'bloom-planning--on-repeat-on
                       :doc "Toggle the timestamp's repeater")
    (jetpacs-defaction "bloom.plan.repeat" #'bloom-planning--on-repeat
                       :args '((:name op :type "enum" :required t) (:name unit :type "enum"))
                       :doc "Change the repeater's interval, unit or kind")
    (jetpacs-defaction "bloom.plan.shorthand" #'bloom-planning--on-shorthand
                       :doc "Apply the typed date shorthand")
    (jetpacs-defaction "bloom.plan.hint" #'bloom-planning--on-hint
                       :args '((:name hint :type "text" :required t))
                       :doc "Add a quick token to the date shorthand")
    (jetpacs-defaction "bloom.plan.apply" #'bloom-planning--on-apply
                       :doc "Write the draft's dates to the note"))
  t)

(defun bloom-planning-unregister ()
  "Unregister the Dates screen's actions."
  (dolist (verb bloom-planning--verbs) (jetpacs-undefaction verb))
  t)

(provide 'bloom-planning)
;;; bloom-planning.el ends here
