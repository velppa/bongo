;;; bongo-cue.el --- Bongo setup with CUE sheet support  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pavel Popov

;; Author: Pavel Popov <hotter-plazas-0x@icloud.com>
;; URL: https://github.com/velppa/bongo/blob/master/bongo-cue.el
;; Version: 0.1-pre
;; Package-Requires: ((emacs "29.1") (bongo "1.1"))
;; Keywords: multimedia

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Bongo configuration: mpv backend fixes and CUE sheet navigation.
;;
;; `cue-mode' turns a CUE file into a read-only track index: RET plays
;; the track at point, and imenu lists every track on the sheet.

;;; Code:

(require 'bongo)
(require 'imenu)

(setq bongo-display-track-icons nil)
(setq bongo-enabled-backends '(mpv))
(setq bongo-custom-backend-matchers '((mpv local-file "m4a")))
(setq bongo-collapse-inserted-albums t)
(setq bongo-playlist-artwork t)
(setq bongo-field-separator " ⨳ ")
(when (fboundp 'bongo-metadata-infoset-from-file-name)
  (setq bongo-infoset-from-file-name-function
        'bongo-metadata-infoset-from-file-name))

(define-advice bongo-compose-remote-option (:override (socket-file) fix-mpv-eq)
  "mpv requires --input-ipc-server=SOCKET as a single argument."
  (list (format "--input-ipc-server=%s" socket-file)))

(define-advice bongo-mpv-player-tick (:around (fn player) wait-for-socket)
  "Do not poll mpv before its IPC socket accepts connections.
The socket file may be missing or stale while mpv starts up; the
timer retries soon enough."
  (condition-case nil
      (funcall fn player)
    (file-error nil)))

(defun bongo-jump-to-cue-file ()
  "Jump to a cue file corresponding to current flac file at point."
  (interactive)
  (find-file (file-name-with-extension (bongo-line-file-name) "cue")))

(defun bongo-dired-add-files ()
  "Add marked files in Dired to Bongo library.

URL: https://www.emacswiki.org/emacs/BongoHacks"
  (interactive)
  (let ((files '()))
    (dired-map-over-marks
     (setq files (append files `(,(dired-get-filename))))
     nil t)
    (with-current-buffer bongo-default-library-buffer-name
      (mapc #'bongo-insert-file files))))

(defun bongo-cue--file-name ()
  "Return the audio file named by the FILE line governing point."
  (save-excursion
    (when (re-search-backward
           (rx bol (* blank) "FILE" (+ blank)
               "\"" (group (* (not (any "\"")))) "\"")
           nil t)
      (expand-file-name (match-string-no-properties 1)
                        (if buffer-file-name
                            (file-name-directory buffer-file-name)
                          default-directory)))))

(defun bongo-cue--playlist-line (file position)
  "Return the playlist line playing FILE from POSITION, or nil.
A line of the whole FILE matches any POSITION."
  (with-current-buffer (bongo-playlist-buffer)
    (save-excursion
      (goto-char (point-min))
      (catch 'found
        (while (not (eobp))
          (when (and (bongo-track-line-p)
                     (string= (expand-file-name (bongo-line-file-name))
                              (expand-file-name file))
                     (let ((start (bongo-line-get-property 'bongo-cue-start)))
                       (or (null start) (< (abs (- start position)) 0.5))))
            (throw 'found (point)))
          (forward-line 1))))))

(defun bongo-cue--play (file position)
  "Start playing FILE at POSITION in the Bongo playlist.
Reuses the playlist line for FILE when there is one, and appends FILE
otherwise.  Return non-nil when the line plays from POSITION."
  (with-current-buffer (bongo-playlist-buffer)
    (let ((line (or (bongo-cue--playlist-line file position)
                    (progn
                      (save-excursion
                        (goto-char (point-max))
                        (bongo-insert-file file))
                      (bongo-cue--playlist-line file position)))))
      (bongo-play-line line)
      (bongo-line-get-property 'bongo-cue-start line))))

(defun bongo-cue--seek-when-ready (position &optional attempts)
  "Seek to POSITION once the player has its file loaded.
A player that is still starting up silently drops the seek, so wait
for the total time to be known.  Give up after ATTEMPTS tries, 40 by
default."
  (let ((player (with-bongo-playlist-buffer bongo-player))
        (attempts (or attempts 40)))
    (if (and player
             (bongo-player-running-p player)
             (bongo-player-total-time player)
             (ignore-errors (bongo-seek-to position) t))
        position
      (when (> attempts 0)
        (run-at-time 0.25 nil #'bongo-cue--seek-when-ready
                     position (1- attempts))))))

(defun bongo-cue-seek-to ()
  "Play the track at point in a CUE file.
Seeks the file the sheet describes to that track, starting playback
first when that file is not already playing, and resuming it when
it is paused."
  (interactive)
  (let* ((file (bongo-cue--file-name))
         (position
          (save-excursion
            (end-of-line)
            (let ((bound (save-excursion
                           (if (re-search-forward "^[ \t]*TRACK " nil t)
                               (match-beginning 0)
                             (point-max)))))
              (beginning-of-line)
              (unless (or (looking-at "^[ \t]*TRACK ")
                          (re-search-backward "^[ \t]*TRACK " nil t))
                (user-error "No track at point"))
              (unless (re-search-forward
                       "INDEX 01 +\\([0-9]+:[0-9]+:[0-9]+\\)" bound t)
                (user-error "Track has no INDEX 01"))
              (bongo-cue-time-seconds (match-string-no-properties 1)))))
         (player (with-bongo-playlist-buffer bongo-player)))
    (if (and player
             (bongo-player-running-p player)
             (equal (bongo-player-file-name player) file)
             (null (bongo-player-get player 'segment-start)))
        (progn
          (bongo-seek-to position)
          (when (bongo-player-paused-p player)
            (bongo-player-pause/resume player)))
      (unless (bongo-cue--play file position)
        (bongo-cue--seek-when-ready position)))))

(defun bongo-cue--imenu-goto (_name position &rest _)
  "Move to POSITION and play the track there."
  (goto-char position)
  (bongo-cue-seek-to))

(defun bongo-cue--imenu-create-index ()
  "Return an imenu index of the tracks in the current CUE buffer.
Entries are named \"NN Title\" in sheet order, and selecting one seeks
to that track.  A track without a TITLE is named after its number alone."
  (goto-char (point-min))
  (let ((track-re (rx bol (* blank) "TRACK" (+ blank) (group (+ digit))
                      (+ blank) "AUDIO"))
        (index '()))
    (while (re-search-forward track-re nil t)
      (let ((number (match-string-no-properties 1))
            (start (match-beginning 0))
            (bound (save-excursion
                     (if (re-search-forward track-re nil t)
                         (match-beginning 0)
                       (point-max))))
            (title nil))
        (save-excursion
          (when (re-search-forward
                 (rx bol (* blank) "TITLE" (+ blank)
                     "\"" (group (* (not (any "\"")))) "\"")
                 bound t)
            (setq title (match-string-no-properties 1))))
        (push (list (if title (format "%s %s" number title) number)
                    start #'bongo-cue--imenu-goto)
              index)))
    (nreverse index)))

(defvar cue-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "o" #'bongo-cue-seek-to)
    (keymap-set map "RET" #'bongo-cue-seek-to)
    (keymap-set map "h" #'bongo-playlist)
    (keymap-set map "l" #'bongo-library)
    map)
  "Keymap for `cue-mode'.")

(define-derived-mode cue-mode nil "CUE"
  "Major mode for navigating CUE files.

The main functionality is to seek to a song under cursor assuming the current
file is played in Bongo."
  (setq-local imenu-create-index-function #'bongo-cue--imenu-create-index)
  (read-only-mode 1))

(add-to-list 'auto-mode-alist '("\\.cue\\'" . cue-mode))

(keymap-set bongo-playlist-mode-map "c" #'bongo-jump-to-cue-file)
(keymap-set bongo-library-mode-map "c" #'bongo-jump-to-cue-file)

(provide 'bongo-cue)
;;; bongo-cue.el ends here
