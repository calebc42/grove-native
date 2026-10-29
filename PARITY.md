# Parity with Bloom 1.11

Bloom Native aims to look and behave like the Bloom Android app, version
1.11, screen for screen. "Matched" means a device screenshot of each app,
showing the same fixture vault, differs by at most a pixel or two. The
fixture vault on the test phone is `/sdcard/GroveParity`.

Glyph-level icon differences are accepted. Jetpacs draws Material icons where
the app draws its own glyphs, such as the back arrow and the menu icon.

## Matched

- **Notebooks:** the folder tree, notebook rows, monogram tiles, the dock and
  the drawer. Folders that hold planned notes open on first use.
- **Outline:** folding, the PREFACE band, keyword and priority chips, tags,
  planning chips and preview lines. Finished titles are struck through. Rows
  that wrap drift by about 1 px per extra line.
- **Read mode:** the title block, planning chips, drawers, blocks, lists with
  checkboxes, inline markup and the sub-heading fold carets.
- **Edit mode, keyboard down:** the raw Org field with the app's syntax
  colours, the save mark, autosave five seconds after the last edit, and the
  menu button.
- **Agenda:** the header, the tab switch, the Today and Upcoming tabs, the
  overdue card open and closed, the options panel, and the task rows.
- **Search:** the field row, the result count, the Advanced toggle, the Quick
  Start cards, saved searches, results grouped by notebook with the matched
  words highlighted, and the Filters bar.
- **Metadata sheet:** the menu button in read and edit mode opens it.
  The State and Priority chips, the Tags field and colon row, the Dates
  pill, and the Add note, Refile and Generate org-id links match within
  three pixels. Each tap is an Org edit, and the sheet stays open showing
  the new values. In edit mode the note is saved first. The Add note
  dialog matches the app's AlertDialog and logs into the LOGBOOK where Org
  puts notes.
- **State picker:** a swipe to the right on an Outline row or a Search
  result offers State, and the sheet it opens matches the app's pixel for
  pixel. A pick is Org's own state change. Search runs its query again so
  the row shows the new state.
- **Swipe sides:** the Outline's swipe to the right offers State, Schedule
  and Note, and the swipe to the left the structure actions. Search offers
  Done and State to the right, and Schedule and Reveal to the left. Both
  screens have their actions on the app's sides.
- **Dates screen:** the shorthand box and its quick tokens, the
  calendar with its planned-day dots and today ring, the SCHEDULED,
  DEADLINE and ACTIVE tabs, the stamp chips, presets, the time and repeat
  editors, and the Org preview footer match within three pixels, top and
  bottom. The shorthand reads the app's grammar, such as `d: fri
  10-11am ++1w`. Apply writes both planning stamps and the note's line of
  active timestamps in one revision-checked change.
- **Refile sheet:** the Outline's Refile swipe and the metadata sheet's
  Refile open the app's sheet. It lists notebooks by vault path with
  their heading counts, then drills one heading level at a time, never
  offering the heading's own subtree. Last used location and, for a note
  with an ARCHIVE target, Archive are pinned above. It matches within two
  pixels. The refiled heading becomes the last child of the heading
  picked, and Undo reverses it.
- **Capture:** the dock's Capture opens the app's "Capture to…" sheet over
  Emacs's `org-capture-templates`, with each template's file and where
  entries land. It matches with no offset in its rows. A template with
  `%^{NAME}` fields asks for them in the app's prompt dialog. The capture
  editor shows the template as Org expands it, under the app's target bar
  (file, heading path or datetree, and placement pill), in Bloom's raw Org
  field. Save files the text exactly as typed, through Org, at the
  template's target. The empty-heading alert and the "Discard note?"
  dialog match within two pixels.
- **Settings layout:** the root page's rounded groups and rows, section
  labels, the segmented controls and Material switches on its pages. The
  pages hold Bloom's own options, and Bloom appears beside Jetpacs, Emacs,
  Theme and Glasspane in the Jetpacs Settings hub.

## Partly matched

- **Edit mode, keyboard up:** the app shows a suggestion strip, a smaller menu
  button and scroll-jump buttons. Bloom has none of these.
- **Edit mode, scrolling:** the app's 18 dp top gap scrolls away with the
  text. Bloom's stays fixed.
- **Dates details:** the app echoes the shorthand as you type; Bloom
  reads it when Set or Done is pressed. The ACTIVE tab has no long-press
  drag for a date range. The end-time field can't be cleared once set.
  The repeat sentence's words have a solid underline where the app's is
  dashed.
- **Active timestamps elsewhere:** the Outline and read mode show the
  note's active timestamp line as text, where the app shows a chip.
- **Capture details:** the app's capture editor autosaves the draft into the
  target file and has the ☰ metadata sheet and the Read/Edit switch;
  Bloom's files only on Save and has neither. The template tiles' dashed
  outline is solid and their + badge sits inside the tile, not over its
  corner. The editor's suggestion strip and toolbar are missing, as in
  edit mode. Datetree placement is Org's own, which can differ from the
  app's in a file whose headings don't follow Org's datetree layout.
- **Template editor:** Manage says templates live in Emacs. Bloom has no
  phone editor for `org-capture-templates`; they are edited in Emacs.
- **Swipe panels:** the app's Favorite action needs per-note favorites,
  which Bloom doesn't have yet. The structure panel's icons are Material
  icons where the app draws ↑+, ↓+, ↳ and ➜ glyphs.
- **Refile glyphs:** the Last used row's ↺ falls back to the system font,
  where the app draws it in Plex Mono.
- **Metadata sheet details:** the app's Favorite link pins a note to the
  drawer, and Bloom has no note favorites yet. The app lists a note's
  plain active timestamps under the dates. Tag suggestions use the
  Companion's word completion, not the app's popup above the field. The
  Dates pill and Refile open Bloom's older planning screen and refile
  prompt. In Add note, the placeholder sits in the middle of the field,
  where the app puts it on the first line.
- **Agenda swipes:** the app offers a "Note" cell that logs a note into the
  LOGBOOK, and Bloom doesn't. The app also shows an undo snackbar after each
  change. Bloom shows a plain notice after "Move to today" only.
- **Search queries:** Bloom deliberately doesn't copy the app's query
  language. A Lisp form runs through org-ql when it's installed. Org match
  syntax runs through Org's matcher, and anything else through Org's text
  search. The four Quick Start cards are Org match queries, and they count
  the parity vault exactly as the app does.
- **Search filters:** the app's Filters sheet isn't built. Bloom's Filters
  button opens the operators panel instead.
- **Search as you type:** the app searches on every keystroke. Bloom searches
  when the keyboard's search key is pressed.
- **Search text matches:** the app also lists body-text snippets with the
  matched words highlighted. Bloom lists matching headings only.
- **org-ql text queries:** org-ql's text query syntax, such as `todo:TODO`,
  fails on Emacs 31 with an assertion inside its parser. Bloom passes only
  Lisp-form queries to org-ql.
- **Settings contents:** Bloom's pages are Look and Feel, Notebooks, Notes,
  Agenda, Search and Reminders, over Bloom's own options. The app's Android
  pages, such as Sync, Widget, Backup, Sharing, Roam, Tips and Bug report,
  have no Bloom counterpart.
- **Agenda state chips:** the options panel lists Org's own TODO keywords
  for the vault, not the Android app's keyword settings, so its chips can
  differ.
- **Agenda title spacing:** the app tightens the day title by -0.21 sp.
  Jetpacs design dimensions can't be negative, so Bloom leaves it out.

## Not started

### Present in an older look

These work in Bloom Native today, but in Bloom's earlier Jetpacs-styled
look, not the app's.

- **Home screen widgets:** Bloom's widgets still use the older look.

### No Bloom equivalent yet

- **Sheets:** the link picker and linked references.
- **Dailies:** the daily note screen and its date picker.
- **Read File:** a whole file in read mode.
- **Edit region:** editing part of a note on its own screen.
- **Onboarding** and the **What's new** dialog.
- **Sync screens:** the sync conflict screen and the sync log.
- **Reminder screens:** the reminder resolver and the exact-alarm prompt.

## Receiver gaps

These need Jetpacs or Companion work. Bloom can't fix them alone.

- **Tinted shadows:** the app tints the shadows of its floating button and
  sheets. Jetpacs has no shadow colour.
- **Navigation-bar scrim:** the app draws a white scrim behind the system
  navigation bar. Jetpacs doesn't.
- **Monospace spans:** monospace runs in rich text use the system monospace
  face, not Plex Mono.
- **Negative letter spacing:** design dimensions reject values below zero.
- **Scroll-aware insets:** an editor or list can't let its top padding scroll
  away with its content.
- **Swipe cells:** the Companion draws each label black or white for its
  cell's fill, where the app inks each label in its own color. Its cells
  also stop short of a tall row's full height and have square ends.
- **Modal sheet surface:** the app's sheets have 24 dp corners on the
  surface color. The Companion's modal sheet keeps Material's corners and
  container, because no design slot reaches it.
- **Undo snackbar:** a Bloom-authored snackbar with an Undo action needs a
  timed, dismissible receiver presentation.
