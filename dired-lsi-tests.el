;;; dired-lsi-tests.el --- Test definitions for dired-lsi  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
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

;; Test definitions for `dired-lsi'.


;;; Code:

(require 'cort)
(require 'dired-lsi)
(require 'dired-aux)

(defmacro dired-lsi-tests--with-listing (dir &rest body)
  "Create a Dired listing of temporary directory DIR and run BODY."
  (declare (indent 1))
  `(let* ((,dir (file-name-as-directory (make-temp-file "dired-lsi-" t)))
          (dired-listing-switches "-al")
          (buffer (dired-noselect ,dir)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (kill-buffer buffer)
       (delete-directory ,dir t))))

(defun dired-lsi-tests--descriptions ()
  "Return rendered descriptions in listing order."
  (mapcar (lambda (overlay)
            (substring-no-properties (overlay-get overlay 'after-string)))
          (sort (dired-lsi--overlays-in (point-min) (point-max))
                (lambda (left right)
                  (< (overlay-start left) (overlay-start right))))))

(cort-deftest dired-lsi-mode-restores-dired
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "docs" "Read me")
       (dired-lsi-mkdir-with-description "extra" "More")
       (let ((listing (buffer-string))
             (invisibility (copy-tree buffer-invisibility-spec))
             (width tab-width)
             (local-width (local-variable-p 'tab-width))
             (other-overlay (make-overlay (point-min) (1+ (point-min)))))
         (dired-lsi-mode 1)
         (dired-lsi-mode 1)
         (dired-goto-file (expand-file-name "docs" dir))
         (let ((descriptions (dired-lsi-tests--descriptions))
               (position (point)))
           (dired-lsi--refresh-if-changed)
           (narrow-to-region (line-beginning-position) (line-end-position))
           (dired-lsi-mode -1)
           (widen)
           (list descriptions
                 (= position (point))
                 (equal-including-properties listing (buffer-string))
                 (equal invisibility buffer-invisibility-spec)
                 (= width tab-width)
                 (eq local-width (local-variable-p 'tab-width))
                 (null (dired-lsi-tests--descriptions))
                 (eq (overlay-buffer other-overlay) (current-buffer))))))
     '((" / Read me" " / More") t t t t t t t))))

(cort-deftest dired-lsi-mode-refreshes-each-buffer
  '((:equal
     (dired-lsi-tests--with-listing first
       (dired-lsi-mode 1)
       (dired-lsi-tests--with-listing second
         (dired-lsi-mkdir-with-description "docs" "Old")
         (dired-lsi-mode 1)
         (with-current-buffer (dired-noselect first)
           (dired-lsi-mode -1))
         (with-temp-file (expand-file-name "docs/.description.lsi" second)
           (insert "New"))
         (dired-revert)
         (let ((updated (dired-lsi-tests--descriptions)))
           (delete-file (expand-file-name "docs/.description.lsi" second))
           (dired-revert)
           (list updated (dired-lsi-tests--descriptions)))))
     '((" / New") nil))))

(cort-deftest dired-lsi-mode-ignores-invalid-description-files
  '((:equal
     (dired-lsi-tests--with-listing dir
       (mkdir (expand-file-name "bad/.description.lsi" dir) t)
       (write-region "" nil (expand-file-name "plain-file" dir) nil 'silent)
       (dired-lsi-mkdir-with-description "empty" "")
       (dired-lsi-mkdir-with-description "spaces" "   \n")
       (dired-lsi-mkdir-with-description "valid" "Visible")
       (dired-lsi-mode 1)
       (dired-lsi-tests--descriptions))
     '(" / Visible"))))

(cort-deftest dired-lsi-mode-updates-after-listing-edits
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "first" "First")
       (dired-lsi-mode 1)
       (dired-lsi--refresh-if-changed)
       (let* ((overlay (car (dired-lsi--overlays-in (point-min) (point-max))))
              (present (and overlay (eq (overlay-buffer overlay) (current-buffer)))))
         (dired-next-line 1)
         (dired-lsi--refresh-if-changed)
         (let ((same-overlay (eq overlay (car (dired-lsi--overlays-in
                                               (point-min) (point-max))))))
           (mkdir (expand-file-name "second" dir))
           (with-temp-file (expand-file-name "second/.description.lsi" dir)
             (insert "Second"))
           (dired-add-entry (expand-file-name "second" dir))
           (dired-lsi--refresh-if-changed)
           (let ((both (dired-lsi-tests--descriptions)))
             (dired-goto-file (expand-file-name "first" dir))
             (dired-do-kill-lines 1)
             (dired-lsi--refresh-if-changed)
             (list present same-overlay (length both)
                   (dired-lsi-tests--descriptions))))))
     '(t t 2 (" / Second")))))

(cort-deftest dired-lsi-mode-aligns-literal-multiline-descriptions
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "docs" "First\nSecond\n")
       (let ((dired-lsi-separator " 界 ")
             (dired-lsi-create-spacer-fn (lambda () "\\&")))
         (dired-lsi-mode 1)
         (dired-hide-details-mode 1)
         (dired-goto-file (expand-file-name "docs" dir))
         (let ((indent (make-string (+ (save-excursion
                                         (end-of-line)
                                         (current-column))
                                       (string-width dired-lsi-separator))
                                    ?\s)))
           (equal (dired-lsi-tests--descriptions)
                  (list (concat " 界 First\n\\&" indent "Second"))))))
     t)))

(cort-deftest dired-lsi-mode-counts-spacer-tabs-as-one-column
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "docs" "First\nSecond")
       (let ((dired-lsi-create-spacer-fn (lambda () "  \t")))
         (setq-local tab-width 8)
         (dired-lsi-mode 1)
         (dired-goto-file (expand-file-name "docs" dir))
         (end-of-line)
         (let ((column (+ (current-column)
                          (string-width dired-lsi-separator)))
               (description (car (dired-lsi-tests--descriptions))))
           (with-temp-buffer
             (setq-local tab-width 8)
             (insert description)
             (search-backward "Second")
             (- (current-column) column)))))
     3)))

(cort-deftest dired-lsi-mode-runs-from-dired-mode-hook
  '((:equal
     (let ((dired-mode-hook (list #'dired-lsi-mode)))
       (dired-lsi-tests--with-listing dir
         (dired-lsi-mkdir-with-description "docs" "Automatic")
         (list dired-lsi-mode (dired-lsi-tests--descriptions))))
     '(t (" / Automatic")))))

(defun dired-lsi-tests--overlay-for (file)
  "Return the description overlay on the Dired row for FILE."
  (save-excursion
    (when (dired-goto-file file)
      (car (dired-lsi--overlays-in (line-beginning-position)
                                  (line-end-position))))))

(cort-deftest dired-lsi-mode-matches-inserted-subdirectory-rows
  '((:equal
     (dired-lsi-tests--with-listing dir
       (let* ((branch (expand-file-name "branch" dir))
              (root (expand-file-name "two words" dir))
              (nested (expand-file-name "two words" branch)))
         (mkdir branch)
         (dired-lsi-mkdir-with-description root "Root")
         (dired-lsi-mkdir-with-description nested "Nested")
         (dired-insert-subdir branch)
         (dired-lsi-mode 1)
         (dired-goto-subdir (file-name-as-directory branch))
         (dired-hide-subdir 1)
         (dired-lsi-refresh)
         (let ((still-hidden
                (dired-subdir-hidden-p (file-name-as-directory branch))))
           (dired-goto-subdir (file-name-as-directory branch))
           (dired-hide-subdir 1)
           (run-hooks 'post-command-hook)
           (list still-hidden
                 (substring-no-properties
                  (overlay-get (dired-lsi-tests--overlay-for root)
                               'after-string))
                 (substring-no-properties
                  (overlay-get (dired-lsi-tests--overlay-for nested)
                               'after-string))))))
     '(t " / Root" " / Nested"))))

(cort-deftest dired-lsi-mode-anchors-before-hidden-symlink-target
  '((:equal
     (dired-lsi-tests--with-listing dir
       (let ((link (expand-file-name "alias" dir))
             (broken (expand-file-name "broken" dir))
             (dired-hide-details-hide-symlink-targets t))
         (dired-lsi-mkdir-with-description "target" "Link target")
         (make-symbolic-link "target" link)
         (make-symbolic-link "missing" broken)
         (dired-revert)
         (dired-lsi-mode 1)
         (dired-goto-file link)
         (let ((full-line (= (overlay-end (dired-lsi-tests--overlay-for link))
                             (line-end-position))))
           (dired-hide-details-mode 1)
           (let ((overlay (dired-lsi-tests--overlay-for link)))
             (list full-line
                   (= (overlay-end overlay)
                      (save-excursion (dired-move-to-end-of-filename t)))
                   (substring-no-properties (overlay-get overlay 'after-string))
                   (null (dired-lsi-tests--overlay-for broken)))))))
     '(t t " / Link target" t))))

(cort-deftest dired-lsi-mode-rejects-control-bytes-but-accepts-text
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dolist (fixture '(("binary" . "Before\0after")
                          ("control" . "Escape\33code")
                          ("windows" . "Café\tmemo\r\nSecond line\r\n")))
         (let ((folder (expand-file-name (car fixture) dir))
               (coding-system-for-write 'utf-8-unix))
           (mkdir folder)
           (with-temp-file (expand-file-name ".description.lsi" folder)
             (insert (cdr fixture)))))
       (dired-revert)
       (dired-lsi-mode 1)
       (list (dired-lsi--read-description (expand-file-name "binary" dir))
             (dired-lsi--read-description (expand-file-name "control" dir))
             (dired-lsi--read-description (expand-file-name "windows" dir))
             (length (dired-lsi-tests--descriptions))))
     '(nil nil "Café\tmemo\nSecond line\n" 1))))

(cort-deftest dired-lsi-refresh-reads-files-without-reverting
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "docs" "Old")
       (dired-lsi-mode 1)
       (let ((file (expand-file-name "docs" dir)))
         (dired-goto-file file)
         (dired-mark 1)
         (dired-goto-file file)
         (let ((position (point))
               (listing (buffer-string))
               (old-overlay (dired-lsi-tests--overlay-for file)))
           (with-temp-file (expand-file-name ".description.lsi" file)
             (insert "New\n"))
           (dired-lsi-refresh)
           (list (= position (point))
                 (equal-including-properties listing (buffer-string))
                 (null (overlay-buffer old-overlay))
                 (dired-lsi-tests--descriptions)))))
     '(t t t (" / New")))))

(cort-deftest dired-lsi-single-line-is-display-only
  '((:equal
     (dired-lsi-tests--with-listing dir
       (let ((description "Summary  \nMore details\n")
             (folder (expand-file-name "docs" dir))
             (dired-lsi-single-line t))
         (dired-lsi-mkdir-with-description folder description)
         (dired-lsi-mode 1)
         (let ((compact (dired-lsi-tests--descriptions))
               (stored (dired-lsi--read-description folder)))
           (let ((dired-lsi-single-line nil))
             (dired-lsi-refresh)
             (list compact
                   (equal description stored)
                   (string-suffix-p "More details"
                                    (car (dired-lsi-tests--descriptions))))))))
     '((" / Summary") t t))))

(cort-deftest dired-lsi-commands-respect-directory-context
  '((:equal
     (dired-lsi-tests--with-listing dir
       (let* ((branch (expand-file-name "branch" dir))
              (folder (expand-file-name "new folder" branch))
              prompt-directory header-error)
         (mkdir branch)
         (dired-revert)
         (dired-insert-subdir branch)
         (dired-lsi-mode 1)
         (dired-goto-subdir (file-name-as-directory branch))
         (condition-case err
             (call-interactively #'dired-lsi-add-description)
           (user-error (setq header-error (error-message-string err))))
         (cl-letf (((symbol-function 'read-file-name)
                    (lambda (_prompt parent &rest _args)
                      (setq prompt-directory parent)
                      "new folder"))
                   ((symbol-function 'read-string)
                    (lambda (&rest _args) "New description")))
           (call-interactively #'dired-lsi-mkdir-with-description))
         (list header-error
               (equal prompt-directory (file-name-as-directory branch))
               (file-exists-p (expand-file-name "new folder" dir))
               (dired-lsi--read-description folder)
               (dired-lsi-tests--descriptions))))
     '("Select a directory to describe" t nil "New description"
       (" / New description")))))

(cort-deftest dired-lsi-commands-reject-invalid-writes
  '((:equal
     (dired-lsi-tests--with-listing dir
       (let ((folder (expand-file-name "docs" dir))
             (broken (expand-file-name "broken" dir)))
         (dired-lsi-mkdir-with-description folder "Original")
         (make-symbolic-link "missing" broken)
         (list
          (condition-case nil
              (dired-lsi-add-description folder "Invalid\0memo")
            (user-error t))
          (dired-lsi--read-description folder)
          (condition-case nil
              (dired-lsi-mkdir-with-description "invalid" "Invalid\0memo")
            (user-error (not (file-exists-p (expand-file-name "invalid" dir)))))
          (condition-case nil
              (dired-lsi-mkdir-with-description (file-name-as-directory broken)
                                                "Broken")
            (user-error (file-symlink-p broken)))
          (progn
            (dired-lsi-add-description folder "")
            (dired-lsi-add-description folder "")
            (file-exists-p (expand-file-name ".description.lsi" folder))))))
     '(t "Original" t "missing" nil))))

(cort-deftest dired-lsi-mode-cleans-up-on-major-mode-change
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "docs" "Original")
       (dired-lsi-mode 1)
       (let ((package-overlay
              (dired-lsi-tests--overlay-for (expand-file-name "docs" dir)))
             (other-overlay (make-overlay (point-min) (1+ (point-min)))))
         (fundamental-mode)
         (list (null (overlay-buffer package-overlay))
               (eq (overlay-buffer other-overlay) (current-buffer))
               (memq #'dired-lsi--refresh-if-changed post-command-hook)
               (local-variable-p 'dired-lsi--listing-tick))))
     '(t t nil nil))))

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; dired-lsi-tests.el ends here
