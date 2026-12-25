;;; dired-lsi.el --- Show directory descriptions in Dired  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/conao3/dired-lsi.el

;; This program is free software: you can redistribute it and/or modify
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

;; Show directory descriptions in Dired.

;; To use this package, simply add this to your init.el:
;;   (add-hook 'dired-mode-hook 'dired-lsi-mode)

;; If you use `dired-git', I suggest below customize.
;;   (setq dired-lsi-create-spacer-fn
;;         (lambda () (when all-the-icons-dired-mode "  \t")))


;;; Code:

(require 'cl-lib)
(require 'dired)
(require 'subr-x)

(defgroup dired-lsi nil
  "Show directory descriptions in Dired."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/dired-lsi.el"))

(defcustom dired-lsi-separator " / "
  "Separator between item and description."
  :group 'dired-lsi
  :type 'string)

(define-obsolete-variable-alias 'dired-lsi--create-spacer-fn
  'dired-lsi-create-spacer-fn "1.0.2")

(defcustom dired-lsi-create-spacer-fn #'ignore
  "Function to return extra indentation for description continuations.
Call it with no arguments.  It should return a string or nil."
  :group 'dired-lsi
  :type 'function)

(defcustom dired-lsi-single-line nil
  "Whether to show only the first line of each description.
This affects display only; the description file is left unchanged."
  :group 'dired-lsi
  :type 'boolean)

(defface dired-lsi-default-face
  '((t (:inherit font-lock-warning-face)))
  "Face for directory descriptions."
  :group 'dired-lsi)


;;; Functions

(defvar dired-lsi-mode)

(defvar-local dired-lsi--listing-tick nil
  "Character modification tick of the last refreshed listing.")

(defun dired-lsi--add-overlay (pos string)
  "Add overlay to display STRING at POS."
  (let ((ov (make-overlay (1- pos) pos)))
    (overlay-put ov 'dired-lsi-overlay t)
    (overlay-put ov 'evaporate t)
    (overlay-put ov 'after-string string)))

(defun dired-lsi--overlays-in (beg end)
  "Get all dired-lsi overlays between BEG and END."
  (cl-remove-if-not
   (lambda (ov)
     (overlay-get ov 'dired-lsi-overlay))
   (overlays-in beg end)))

(defun dired-lsi--remove-all-overlays ()
  "Remove all `dired-lsi' overlays."
  (save-restriction
    (widen)
    (mapc #'delete-overlay
          (dired-lsi--overlays-in (point-min) (point-max)))))

(defconst dired-lsi--description-file ".description.lsi"
  "Name of the file containing a directory's description.")

(defun dired-lsi--plain-text-p (description)
  "Return non-nil when DESCRIPTION has no control characters but tab and LF."
  (not (string-match-p "[\0-\10\13-\37\177-\237]" description)))

(defun dired-lsi--read-description (dir)
  "Read the description for directory DIR, or return nil if unavailable."
  (condition-case nil
      (when (file-directory-p dir)
        (let ((file (expand-file-name dired-lsi--description-file dir)))
          (when (and (file-regular-p file) (file-readable-p file))
            (with-temp-buffer
              (insert-file-contents file)
              (let ((description (buffer-string)))
                (when (dired-lsi--plain-text-p description)
                  description))))))
    (file-error nil)))

(defun dired-lsi--modify-description (desc)
  "Format DESC to display at point at the end of a Dired line."
  (when desc
    (when (and dired-lsi-single-line (string-match "\n" desc))
      (setq desc (substring desc 0 (match-beginning 0))))
    (setq desc (string-trim-right desc))
    (unless (string-empty-p desc)
      (when (string-match-p "\n" desc)
        (setq desc
              (replace-regexp-in-string
               "\n" (concat "\n"
                            ;; Count a spacer tab as one column.
                            (subst-char-in-string
                             ?\t ?\s
                             (or (funcall dired-lsi-create-spacer-fn) ""))
                            (make-string (+ (current-column)
                                            (string-width dired-lsi-separator))
                                         ?\s))
               desc t t)))
      (concat dired-lsi-separator
              (propertize desc 'face 'dired-lsi-default-face)))))

(defun dired-lsi--refresh ()
  "Refresh directory descriptions in the current Dired buffer."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (dired-lsi--remove-all-overlays)
        (goto-char (point-min))
        (while (not (eobp))
          ;; Dired can move point when it reads a hidden subdirectory row.
          (when-let* ((item (save-excursion (dired-get-filename nil t)))
                      (desc (dired-lsi--read-description item)))
            ;; Anchor to visible text when Dired hides the symlink target.
            (unless (and dired-hide-details-mode
                         dired-hide-details-hide-symlink-targets
                         (dired-move-to-filename)
                         (dired-move-to-end-of-filename t)
                         (looking-at-p "@? -> "))
              (end-of-line))
            (when-let* ((display (dired-lsi--modify-description desc)))
              (dired-lsi--add-overlay (point) display)))
          (forward-line 1))
        (setq dired-lsi--listing-tick (buffer-chars-modified-tick))))))

(defun dired-lsi--refresh-if-changed ()
  "Refresh descriptions after a command changes the listing."
  (unless (eql dired-lsi--listing-tick (buffer-chars-modified-tick))
    (dired-lsi--refresh)))


;;; Main

(defvar dired-lsi-description-history nil
  "Minibuffer history for directory descriptions.")

;;;###autoload
(defun dired-lsi-refresh ()
  "Reload the descriptions in the current Dired buffer.
Unlike reverting the buffer, leave the directory listing itself unchanged."
  (interactive)
  (unless (and dired-lsi-mode (derived-mode-p 'dired-mode))
    (user-error "Enable dired-lsi-mode in this Dired buffer first"))
  (dired-lsi--refresh))

(defun dired-lsi--check-description (description)
  "Signal a user error if DESCRIPTION contains invalid control characters."
  (unless (dired-lsi--plain-text-p description)
    (user-error "Descriptions must be plain text (tabs and newlines are allowed)")))

(defun dired-lsi--write-description (dir description)
  "Write DESCRIPTION to directory DIR, or remove the file if empty."
  (let ((file (expand-file-name dired-lsi--description-file dir)))
    (cond
     ((string-empty-p description)
      (when (or (file-exists-p file) (file-symlink-p file))
        (delete-file file)))
     ((and (or (file-exists-p file) (file-symlink-p file))
           (not (file-regular-p file)))
      (user-error "Not a regular description file: %s" file))
     (t
      (with-temp-file file
        (insert description))))))

;;;###autoload
(defun dired-lsi-add-description (dir desc)
  "Set the description of directory DIR to DESC.
Remove the description file when DESC is empty."
  (interactive
   (let ((dir (and (derived-mode-p 'dired-mode)
                   (dired-get-filename nil t))))
     (unless (and dir (file-directory-p dir))
       (user-error "Select a directory to describe"))
     (list dir (read-string "Description: "
                            (dired-lsi--read-description dir)
                            'dired-lsi-description-history))))
  (unless (file-directory-p dir)
    (user-error "Not a directory: %s" dir))
  (dired-lsi--check-description desc)
  (dired-lsi--write-description dir desc)
  (when dired-lsi-mode
    (dired-lsi--refresh)))

;;;###autoload
(defun dired-lsi-mkdir-with-description (name desc)
  "Make directory NAME and store its description DESC.
When called interactively in Dired, default to the subdirectory at point."
  (interactive
   (let* ((parent (if (derived-mode-p 'dired-mode)
                      (dired-current-directory)
                    default-directory))
          (name (read-file-name "Create directory: " parent)))
     (list (expand-file-name name parent)
           (read-string "Description: " nil 'dired-lsi-description-history))))
  (let ((dir (directory-file-name (expand-file-name name))))
    (when (or (file-exists-p dir) (file-symlink-p dir))
      (user-error "Directory entry already exists: %s" dir))
    (dired-lsi--check-description desc)
    (make-directory dir)
    (dired-lsi--write-description dir desc)
    (when (derived-mode-p 'dired-mode)
      (dired-revert))))


;;; Minor-mode

(defun dired-lsi--setup ()
  "Start displaying descriptions in the current buffer."
  (add-hook 'dired-after-readin-hook #'dired-lsi--refresh t t)
  (add-hook 'dired-hide-details-mode-hook #'dired-lsi--refresh t t)
  (add-hook 'post-command-hook #'dired-lsi--refresh-if-changed nil t)
  (add-hook 'change-major-mode-hook #'dired-lsi--teardown nil t)
  (dired-lsi--refresh))

(defun dired-lsi--teardown ()
  "Remove descriptions and refresh hooks from the current buffer."
  (remove-hook 'dired-after-readin-hook #'dired-lsi--refresh t)
  (remove-hook 'dired-hide-details-mode-hook #'dired-lsi--refresh t)
  (remove-hook 'post-command-hook #'dired-lsi--refresh-if-changed t)
  (remove-hook 'change-major-mode-hook #'dired-lsi--teardown t)
  (dired-lsi--remove-all-overlays)
  (kill-local-variable 'dired-lsi--listing-tick))

;;;###autoload
(define-minor-mode dired-lsi-mode
  "Display directory descriptions inline in Dired."
  :lighter " dired-lsi"
  (cond
   ((not dired-lsi-mode) (dired-lsi--teardown))
   ((derived-mode-p 'dired-mode) (dired-lsi--setup))
   (t (setq dired-lsi-mode nil))))

(provide 'dired-lsi)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; dired-lsi.el ends here
