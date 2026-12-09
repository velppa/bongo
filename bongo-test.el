;;; bongo-test.el --- Tests for Bongo  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L . -l bongo-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'bongo)

(ert-deftest bongo-test-metadata-infoset-album ()
  (should (equal (bongo-metadata-infoset-from-tags
                  '(("title" . "Joan of Arc")
                    ("artist" . "Arcade Fire")
                    ("album_artist" . "Arcade Fire")
                    ("album" . "Reflektor")
                    ("date" . "2013-10-28T12:00:00Z")
                    ("track" . "7/7")
                    ("disc" . "1/2")))
                 '((artist (name . "Arcade Fire"))
                   (album (year . "2013") (title . "Reflektor"))
                   (track (index . "1-07") (title . "Joan of Arc"))))))

(ert-deftest bongo-test-metadata-infoset-single-disc ()
  (should (equal (bongo-metadata-infoset-from-tags
                  '(("title" . "Song") ("artist" . "A") ("album" . "B")
                    ("tracknumber" . "3") ("discnumber" . "1/1")))
                 '((artist (name . "A"))
                   (album (title . "B"))
                   (track (index . "03") (title . "Song"))))))

(ert-deftest bongo-test-metadata-infoset-compilation ()
  (should (equal (bongo-metadata-infoset-from-tags
                  '(("title" . "Song") ("artist" . "Solo")
                    ("album_artist" . "Various Artists") ("album" . "Hits")))
                 '((artist (name . "Various Artists"))
                   (album (title . "Hits"))
                   (track (title . "Solo – Song"))))))

(ert-deftest bongo-test-metadata-infoset-partial ()
  (should (equal (bongo-metadata-infoset-from-tags '(("title" . "Lone")))
                 '((artist . unknown) (album . unknown)
                   (track (title . "Lone")))))
  (should (null (bongo-metadata-infoset-from-tags '(("artist" . "A")))))
  (should (null (bongo-metadata-infoset-from-tags nil))))

(ert-deftest bongo-test-metadata-falls-back-to-file-name ()
  (let ((bongo-metadata-cache-file nil)
        (bongo-metadata-cache nil)
        (file "/nonexistent/Artist - Title.mp3"))
    (should (equal (bongo-metadata-infoset-from-file-name file)
                   (bongo-default-infoset-from-file-name file)))))

(ert-deftest bongo-test-metadata-cache-keyed-by-mtime ()
  (let ((bongo-metadata-cache-file nil)
        (bongo-metadata-cache nil)
        (calls 0)
        (file (make-temp-file "bongo-test" nil ".mp3")))
    (unwind-protect
        (cl-letf (((symbol-function 'bongo-metadata-read-tags)
                   (lambda (_)
                     (cl-incf calls)
                     '(("title" . "T")))))
          (bongo-metadata-infoset-from-file-name file)
          (bongo-metadata-infoset-from-file-name file)
          (should (= calls 1))
          (set-file-times file (time-add (current-time) 10))
          (bongo-metadata-infoset-from-file-name file)
          (should (= calls 2)))
      (delete-file file))))

(ert-deftest bongo-test-metadata-cue-sheet ()
  (let* ((dir (make-temp-file "bongo-test" t))
         (audio (expand-file-name "Band - 1994 - Album.flac" dir))
         (bongo-metadata-cache-file nil)
         (bongo-metadata-cache nil))
    (unwind-protect
        (progn
          (write-region "" nil audio)
          (write-region (concat "REM DATE 1994\r\nPERFORMER \"Band\"\r\n"
                                "TITLE \"Album\"\r\n"
                                "FILE \"Band - 1994 - Album.flac\" WAVE\r\n"
                                "  TRACK 01 AUDIO\r\n    TITLE \"First\"\r\n")
                        nil (expand-file-name "Band.cue" dir))
          (cl-letf (((symbol-function 'bongo-metadata-read-tags)
                     (lambda (_)
                       '(("title" . "Album") ("album" . "Band - 1994 - Album")
                         ("track" . "1994")))))
            (should (equal (bongo-metadata-infoset-from-file-name audio)
                           '((artist (name . "Band"))
                             (album (year . "1994") (title . "Album"))
                             (track (title . "Album")))))))
      (delete-directory dir t))))

(ert-deftest bongo-test-join-nests-albums-in-artist ()
  (with-temp-buffer
    (bongo-library-mode)
    (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
               (lambda (name)
                 (let ((parts (split-string (file-name-base name) "_")))
                   `((artist (name . ,(nth 0 parts)))
                     (album (title . ,(nth 1 parts)))
                     (track (title . ,(nth 2 parts))))))))
      (let ((bongo-join-inserted-tracks t)
            (beg (point)))
        (dolist (name '("A_X_1" "A_X_2" "A_Y_1" "A_Y_2"))
          (bongo-insert-line 'bongo-file-name (concat "/music/" name ".mp3")))
        (bongo-maybe-join-inserted-tracks beg (point-max))
        (goto-char (point-min))
        (let (shape)
          (while (not (eobp))
            (when (bongo-object-line-p)
              (push (list (bongo-line-indentation) (bongo-header-line-p)) shape))
            (forward-line 1))
          (should (equal (nreverse shape)
                         '((0 t) (1 t) (2 nil) (2 nil)
                           (1 t) (2 nil) (2 nil)))))))))

(ert-deftest bongo-test-insert-starts-from-last-directory ()
  (let* ((root (file-name-as-directory (make-temp-file "bongo-test" t)))
         (album (expand-file-name "Album" root))
         (bongo-last-insert-directory nil)
         (prompted nil))
    (unwind-protect
        (progn
          (make-directory album)
          (with-temp-buffer
            (bongo-library-mode)
            (setq default-directory "/")
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (_prompt dir &rest _)
                         (push dir prompted)
                         album)))
              (dotimes (_ 2)
                (advice-eval-interactive-spec
                 (cadr (interactive-form 'bongo-insert-file))))))
          (should (equal (nreverse prompted) (list "/" root))))
      (delete-directory root t))))

(defmacro bongo-test-as-command (&rest body)
  "Run BODY the way the command loop runs a command."
  `(progn (run-hooks 'pre-command-hook)
          ,@body
          (run-hooks 'post-command-hook)))

(defun bongo-test-fake-infoset (name)
  (let ((parts (split-string (file-name-base name) "_")))
    `((artist (name . ,(nth 0 parts)))
      (album (title . ,(nth 1 parts)))
      (track (title . ,(nth 2 parts))))))

(ert-deftest bongo-test-undo-insertion-and-redo ()
  (with-temp-buffer
    (bongo-library-mode)
    (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
               #'bongo-test-fake-infoset))
      (let ((inhibit-read-only t) before after current)
        (bongo-test-as-command
         (dolist (name '("A_X_1" "A_X_2"))
           (bongo-insert-line 'bongo-file-name (concat "/m/" name ".mp3"))))
        (setq before (buffer-string))
        (goto-char (point-min))
        (forward-line 1)
        (setq current (point-marker))
        (goto-char (point-min))
        (bongo-test-as-command
         (let ((beg (point)))
           (dolist (name '("B_Y_1" "B_Y_2"))
             (bongo-insert-line 'bongo-file-name (concat "/m/" name ".mp3")))
           (bongo-maybe-join-inserted-tracks beg (point))))
        (setq after (buffer-string))
        (should-not (string= before after))
        (bongo-test-as-command (bongo-undo))
        (should (equal-including-properties (buffer-string) before))
        (should (equal (bongo-line-file-name current) "/m/A_X_2.mp3"))
        (bongo-test-as-command (bongo-redo))
        (should (string= (buffer-string) after))
        (bongo-test-as-command (bongo-undo))
        (bongo-test-as-command (bongo-undo))
        (should (string= (buffer-string) ""))
        (should-error (bongo-undo) :type 'user-error)))))

(ert-deftest bongo-test-undo-ignores-property-only-changes ()
  (with-temp-buffer
    (bongo-library-mode)
    (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
               #'bongo-test-fake-infoset))
      (bongo-test-as-command
       (bongo-insert-line 'bongo-file-name "/m/A_X_1.mp3"))
      (goto-char (point-min))
      (bongo-test-as-command
       (let ((inhibit-read-only t))
         (put-text-property (point-min) (point-max) 'bongo-test t)))
      (should (= (length bongo-undo-snapshots) 1)))))

(defconst bongo-test-cue-sheet
  (concat "REM DATE 1994\r\n"
          "PERFORMER \"Band\"\r\n"
          "TITLE \"Album\"\r\n"
          "FILE \"other.flac\" WAVE\r\n"
          "  TRACK 01 AUDIO\r\n"
          "    TITLE \"Elsewhere\"\r\n"
          "    INDEX 01 00:00:00\r\n"
          "FILE \"album.flac\" WAVE\r\n"
          "  TRACK 02 AUDIO\r\n"
          "    TITLE \"First\"\r\n"
          "    INDEX 00 00:00:00\r\n"
          "    INDEX 01 00:00:30\r\n"
          "  TRACK 03 AUDIO\r\n"
          "    TITLE \"Second\"\r\n"
          "    PERFORMER \"Guest\"\r\n"
          "    INDEX 01 01:02:00\r\n"))

(ert-deftest bongo-test-cue-parse ()
  (with-temp-buffer
    (insert bongo-test-cue-sheet)
    (let ((sheet (bongo-cue-parse "album.flac")))
      (should (equal (plist-get sheet :performer) "Band"))
      (should (equal (plist-get sheet :title) "Album"))
      (should (equal (plist-get sheet :date) "1994"))
      (should (equal (plist-get sheet :tracks)
                     '((:number 2 :title "First" :start 0.4)
                       (:number 3 :title "Second" :performer "Guest"
                                :start 62.0)))))
    (should (null (bongo-cue-parse "missing.flac")))))

(ert-deftest bongo-test-insert-cue-file-as-tracks ()
  (let* ((dir (make-temp-file "bongo-test" t))
         (audio (expand-file-name "album.flac" dir))
         (bongo-metadata-cache-file nil)
         (bongo-metadata-cache nil))
    (unwind-protect
        (progn
          (write-region "" nil audio)
          (write-region bongo-test-cue-sheet nil
                        (expand-file-name "album.cue" dir))
          (with-temp-buffer
            (bongo-library-mode)
            (bongo-insert-file audio)
            (goto-char (point-min))
            (let (lines)
              (while (not (eobp))
                (when (bongo-track-line-p)
                  (push (list (bongo-line-file-name)
                              (bongo-line-get-property 'bongo-cue-start)
                              (bongo-line-get-property 'bongo-cue-end)
                              (bongo-line-infoset))
                        lines))
                (forward-line 1))
              (should (equal
                       (nreverse lines)
                       `((,audio 0.4 62.0
                                 ((artist (name . "Band"))
                                  (album (year . "1994") (title . "Album"))
                                  (track (index . "02") (title . "First")
                                         (length . 61.6))))
                         (,audio 62.0 nil
                                 ((artist (name . "Band"))
                                  (album (year . "1994") (title . "Album"))
                                  (track (index . "03")
                                         (title . "Guest – Second"))))))))))
      (delete-directory dir t))))

(ert-deftest bongo-test-segment-player-times ()
  (should (equal (bongo-segment-arguments 'mpv 1.5 9.0)
                 '("--start=1.5" "--end=9.0")))
  (should (equal (bongo-segment-arguments 'mpv 1.5 nil) '("--start=1.5")))
  (should-error (bongo-segment-arguments 'ogg123 1 2))
  (let ((player (list 'mpv (cons 'elapsed-time 70.0) (cons 'total-time 300.0)
                      (cons 'segment-start 60.0) (cons 'segment-end 100.0))))
    (should (= (bongo-player-elapsed-time player) 10.0))
    (should (= (bongo-player-total-time player) 40.0))
    (bongo-player-put player 'segment-end nil)
    (should (= (bongo-player-total-time player) 240.0))))

(ert-deftest bongo-test-metadata-disc-total-without-number ()
  (should (equal (bongo-metadata-infoset-from-tags
                  '(("title" . "T") ("track" . "3") ("disc" . "0/2")))
                 '((artist . unknown) (album . unknown)
                   (track (index . "03") (title . "T"))))))

(ert-deftest bongo-test-cue-parse-gapped-and-unquoted ()
  (with-temp-buffer
    (insert "FILE a.flac WAVE\n"
            "  TRACK 01 AUDIO\n    TITLE \"One\"\n    INDEX 01 00:00:00\n"
            "  TRACK 02 AUDIO\n    TITLE \"Two\"\n    INDEX 00 05:00:00\n"
            "FILE \"b.flac\" WAVE\n"
            "    INDEX 01 00:00:00\n"
            "  TRACK 03 AUDIO\n    TITLE \"Three\"\n    INDEX 01 03:00:00\n")
    (should (equal (plist-get (bongo-cue-parse "a.flac") :tracks)
                   '((:number 1 :title "One" :start 0.0))))
    (should (equal (plist-get (bongo-cue-parse "b.flac") :tracks)
                   '((:number 2 :title "Two" :start 0.0)
                     (:number 3 :title "Three" :start 180.0))))))

(ert-deftest bongo-test-metadata-cache-follows-cue-edits ()
  (let* ((dir (make-temp-file "bongo-test" t))
         (audio (expand-file-name "album.flac" dir))
         (cue (expand-file-name "album.cue" dir))
         (bongo-metadata-cache-file nil)
         (bongo-metadata-cache nil))
    (unwind-protect
        (cl-letf (((symbol-function 'bongo-metadata-read-tags) #'ignore))
          (write-region "" nil audio)
          (write-region "TITLE \"Old\"\nFILE \"album.flac\" WAVE\n" nil cue)
          (should (equal (bongo-infoset-track-title
                          (bongo-metadata-infoset-from-file-name audio))
                         "Old"))
          (write-region "TITLE \"New\"\nFILE \"album.flac\" WAVE\n" nil cue)
          (set-file-times cue (time-add (current-time) 10))
          (should (equal (bongo-infoset-track-title
                          (bongo-metadata-infoset-from-file-name audio))
                         "New")))
      (delete-directory dir t))))

(ert-deftest bongo-test-segment-seek-offset ()
  (let (sought)
    (let ((player (list 'mplayer (cons 'segment-start 60.0)
                        (cons 'seek-to (lambda (_player n) (setq sought n))))))
      (bongo-player-seek-to player 30)
      (should (= sought 90.0)))))

(ert-deftest bongo-test-undo-records-changes-from-other-buffers ()
  (let ((playlist (generate-new-buffer " *bongo-test-playlist*")))
    (unwind-protect
        (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
                   #'bongo-test-fake-infoset))
          (with-current-buffer playlist (bongo-playlist-mode))
          (with-temp-buffer
            (bongo-library-mode)
            ;; A command run in another buffer inserts into the playlist.
            (bongo-test-as-command
             (with-current-buffer playlist
               (bongo-insert-line 'bongo-file-name "/m/A_X_1.mp3"))))
          (with-current-buffer playlist
            (should (= (length bongo-undo-snapshots) 1))
            (bongo-test-as-command (bongo-undo))
            (should (string= (buffer-string) ""))))
      (kill-buffer playlist))))

(ert-deftest bongo-test-inserted-albums-start-collapsed ()
  (with-temp-buffer
    (bongo-library-mode)
    (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
               #'bongo-test-fake-infoset))
      (let ((bongo-join-inserted-tracks t)
            (bongo-collapse-inserted-albums t)
            (line-move-ignore-invisible nil)
            (beg (point)))
        (dolist (name '("A_X_1" "A_X_2" "A_Y_1" "A_Y_2"))
          (bongo-insert-line 'bongo-file-name (concat "/m/" name ".mp3")))
        (bongo-maybe-join-inserted-tracks beg (point-max))
        (cl-flet ((shape ()
                    (let (lines)
                      (goto-char (point-min))
                      (while (not (eobp))
                        (when (bongo-object-line-p)
                          (push (list (bongo-line-indentation)
                                      (bongo-header-line-p)
                                      (bongo-collapsed-header-line-p)
                                      (and (invisible-p (bongo-point-at-eol)) t))
                                lines))
                        (forward-line 1))
                      (nreverse lines))))
          (should (equal (shape)
                         '((0 t nil nil)
                           (1 t t nil) (2 nil nil t) (2 nil nil t)
                           (1 t t nil) (2 nil nil t) (2 nil nil t))))
          ;; TAB on the first album header opens it.
          (goto-char (point-min))
          (forward-line 1)
          (should (eq (key-binding (kbd "TAB")) 'bongo-toggle-collapsed))
          (bongo-toggle-collapsed)
          (should (equal (shape)
                         '((0 t nil nil)
                           (1 t nil nil) (2 nil nil nil) (2 nil nil nil)
                           (1 t t nil) (2 nil nil t) (2 nil nil t)))))))))

(ert-deftest bongo-test-collection-for-file ()
  (let ((bongo-insert-root "/music/"))
    (should (equal (bongo-collection-for-file
                    "/music/Band/Extras/Live/01.flac" "Band")
                   "Extras"))
    (should (null (bongo-collection-for-file "/music/Band/Album/01.flac" "Band")))
    (should (equal (bongo-collection-for-file
                    "/music/Short/Albums/Album/01.flac" "Long Name")
                   "Short / Albums")))
  (let ((bongo-insert-root "/music/Short"))
    (should (equal (bongo-collection-for-file
                    "/music/Short/Albums/Album/01.flac" "Long Name")
                   "Albums")))
  (let ((bongo-insert-root nil))
    (should (null (bongo-collection-for-file "/music/Band/X/Y/01.flac" "Band")))))

(ert-deftest bongo-test-join-nests-collections ()
  (with-temp-buffer
    (bongo-library-mode)
    (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
               #'bongo-test-fake-infoset))
      (let ((bongo-join-inserted-tracks t)
            (bongo-collapse-inserted-albums nil)
            (beg (point)))
        (dolist (track '(("A_X_1" nil) ("A_X_2" nil)
                         ("A_Y_1" "Extras") ("A_Y_2" "Extras")
                         ("A_Z_1" "Extras") ("A_Z_2" "Extras")))
          (bongo-insert-line 'bongo-file-name (concat "/m/" (car track) ".mp3")
                             'bongo-collection (cadr track)))
        (bongo-maybe-join-inserted-tracks beg (point-max))
        (goto-char (point-min))
        (let (shape)
          (while (not (eobp))
            (when (bongo-header-line-p)
              (push (list (bongo-line-indentation)
                          (bongo-line-internal-fields))
                    shape))
            (forward-line 1))
          (should (equal (nreverse shape)
                         '((0 (artist))
                           (1 (album))
                           (1 (collection))
                           (2 (album))
                           (2 (album))))))))))

(ert-deftest bongo-test-artwork-file-in-directory ()
  (let ((dir (make-temp-file "bongo-test" t)))
    (unwind-protect
        (progn
          (should (null (bongo-artwork-file-in-directory dir)))
          (write-region "" nil (expand-file-name "notes.txt" dir))
          (write-region "" nil (expand-file-name "Artwork.PNG" dir))
          (should (equal (file-name-nondirectory
                          (bongo-artwork-file-in-directory dir))
                         "Artwork.PNG")))
      (delete-directory dir t))))

(ert-deftest bongo-test-playlist-artwork-replaces-logo ()
  (let ((buffer (generate-new-buffer " *bongo-test-playlist*"))
        (bongo-playlist-artwork t)
        (window-system 'test)
        (bongo-logo '(image :file "logo")))
    (unwind-protect
        (with-current-buffer buffer
          (bongo-playlist-mode)
          (let ((inhibit-read-only t))
            (insert (bongo-artwork-area-string bongo-logo) "  comment\n"))
          (cl-letf (((symbol-function 'bongo-track-artwork)
                     (lambda (file) (and file `(image :file ,file))))
                    ((symbol-function 'bongo-player-running-p)
                     (lambda (player) (cdr (assq 'running player)))))
            (cl-flet ((shown ()
                        (save-excursion
                          (goto-char (point-min))
                          (let (files)
                            (while (not (eobp))
                              (let ((display (get-text-property (point) 'display)))
                                (when (eq (car-safe display) 'image)
                                  (push (plist-get (cdr display) :file) files)))
                              (forward-char 1))
                            files))))
              (setq bongo-player '(mpv (running . t) (file-name . "/a.flac")))
              (bongo-playlist-update-artwork)
              (should (equal (shown) '("/a.flac")))
              (should (string-suffix-p "  comment\n" (buffer-string)))
              (setq bongo-player '(mpv (running . nil) (file-name . "/a.flac")))
              (bongo-playlist-update-artwork)
              (should (equal (shown) '("logo"))))))
      (with-current-buffer buffer (setq bongo-player nil))
      (kill-buffer buffer))))

(ert-deftest bongo-test-copy-file-name ()
  (with-temp-buffer
    (bongo-playlist-mode)
    (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
               #'bongo-test-fake-infoset))
      (let ((kill-ring nil))
        (bongo-insert-line 'bongo-file-name "/m/A_X_1.mp3")
        (goto-char (point-min))
        (should (eq (key-binding "W") 'bongo-copy-file-name))
        (should (equal (bongo-copy-file-name) "/m/A_X_1.mp3"))
        (should (equal (car kill-ring) "/m/A_X_1.mp3"))
        (goto-char (point-max))
        (should-error (bongo-copy-file-name) :type 'user-error)))))

(ert-deftest bongo-test-dired-jump ()
  (let* ((dir (make-temp-file "bongo-test" t))
         (file (expand-file-name "A_X_1.mp3" dir)))
    (unwind-protect
        (progn
          (write-region "" nil file)
          (with-temp-buffer
            (bongo-playlist-mode)
            (should (eq (key-binding "J") 'bongo-dired-jump))
            (cl-letf (((symbol-function 'bongo-infoset-from-file-name)
                       #'bongo-test-fake-infoset))
              (bongo-insert-line 'bongo-file-name file))
            (goto-char (point-min))
            (save-window-excursion
              (bongo-dired-jump)
              (should (derived-mode-p 'dired-mode))
              (should (equal (dired-get-filename) file))
              (kill-buffer))))
      (delete-directory dir t))))

(ert-deftest bongo-test-lyrics-parse ()
  (let ((dir (make-temp-file "bongo-test" t)))
    (unwind-protect
        (let ((track (expand-file-name "02 Maroon.flac" dir))
              (lrc (expand-file-name "02 Maroon.lrc" dir)))
          (should (null (bongo-lyrics-file track)))
          (write-region "[ti:Maroon]\n[00:09.69]When the morning came\n[01:02.28][00:30.50]Chorus\nno time\n[00:11.01]We were cleaning\n"
                        nil lrc)
          (should (equal (bongo-lyrics-file track) lrc))
          (let ((lyrics (bongo-lyrics-parse lrc)))
            (should (equal (append lyrics nil)
                           '((9.69 . "When the morning came")
                             (11.01 . "We were cleaning")
                             (30.5 . "Chorus")
                             (62.28 . "Chorus"))))
            (should (= (bongo-lyrics-index lyrics 0) -1))
            (should (= (bongo-lyrics-index lyrics 9.69) 0))
            (should (= (bongo-lyrics-index lyrics 40) 2))
            (should (= (bongo-lyrics-index lyrics 999) 3))))
      (delete-directory dir t))))

(ert-deftest bongo-test-lyrics-window-centres-current-line ()
  (let ((lyrics [(1 . "a") (2 . "b") (3 . "c") (4 . "d") (5 . "e")]))
    (should (equal (mapcar #'substring-no-properties
                           (bongo-lyrics-window lyrics 2 5))
                   '("a" "b" "c" "d" "e")))
    (should (equal (mapcar #'substring-no-properties
                           (bongo-lyrics-window lyrics -1 4))
                   '("" "" "" "a")))
    (let ((window (bongo-lyrics-window lyrics 4 3)))
      (should (equal (mapcar #'substring-no-properties window)
                     '("d" "e" "")))
      (should (eq (get-text-property 0 'face (nth 1 window))
                  'bongo-lyrics-current))
      (should (eq (get-text-property 0 'face (nth 0 window))
                  'bongo-lyrics)))))

(provide 'bongo-test)
;;; bongo-test.el ends here
