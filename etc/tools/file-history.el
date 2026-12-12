;;; file-history.el --- Track files closed during an Emacs session -*- lexical-binding: t; -*-

;; Author: SpringHan
;; Maintainer: SpringHan
;; Version: 1.0

;; This file is not part of GNU Emacs

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Record the files whose buffers are killed during the current Emacs
;; session, and browse them in a Buffer-Menu-like tabulated list.

;;; Code:

(require 'tabulated-list)

(defgroup file-history nil
  "File history."
  :group 'applications)

(defcustom file-history-alist nil
  "Files closed during this Emacs session, newest first.
Each element has the form (FILE . CLOSE-TIME), where FILE is an
absolute file name and CLOSE-TIME is a `float-time' value."
  :type '(alist :key-type string :value-type number)
  :group 'file-history)

(defcustom file-history-max-history 30
  "Maximum number of files kept in `file-history-alist'."
  :type 'natnum
  :group 'file-history)

(defvar-local file-history-list--marked nil
  "Files marked for removal in the current file history list.")

(defface file-history-file
  '((t :weight bold))
  "Face used for file names in the file history list."
  :group 'file-history)

(defface file-history-directory
  '((t :inherit shadow))
  "Face used for directories in the file history list."
  :group 'file-history)

(defface file-history-missing
  '((t :inherit error))
  "Face used for files that no longer exist."
  :group 'file-history)

(defconst file-history-buffer-name "*File History*"
  "Buffer name used by `file-history-file-list'.")

(defun file-history--record ()
  "Record the file visited by the buffer being killed."
  (when buffer-file-name
    (setq file-history-alist
          (cons (cons buffer-file-name (float-time))
                (assoc-delete-all buffer-file-name file-history-alist)))
    ;; `setcdr' trims the list in place instead of rebuilding it.
    (let ((limit (max 0 file-history-max-history)))
      (cond ((zerop limit)
             (setq file-history-alist nil))
            ((> (length file-history-alist) limit)
             (setcdr (nthcdr (1- limit) file-history-alist) nil))))))

(add-hook 'kill-buffer-hook #'file-history--record)

(defun file-history-list--size (attrs)
  "Return a human-readable size string for ATTRS."
  (if attrs
      (let ((size (or (file-attribute-size attrs) 0)))
        (propertize (file-size-human-readable size)
                    'file-history-size size))
    (propertize "?" 'file-history-size -1)))

(defun file-history-list--modified (attrs)
  "Return ATTRS's modification time as a display string."
  (let ((time (and attrs (file-attribute-modification-time attrs))))
    (if time
        (format-time-string "%Y-%m-%d %H:%M" time)
      "?")))

(defun file-history-list--directory (file)
  "Return FILE's directory, abbreviated for display."
  (let ((dir (file-name-directory file)))
    (if dir
        (directory-file-name (abbreviate-file-name dir))
      "")))

(defun file-history-list--size-sort (left right)
  "Sort entries LEFT and RIGHT by their raw file size."
  ;; The displayed sizes are human-readable, so compare the raw byte counts
  ;; stored in the column's text property.
  (< (or (get-text-property 0 'file-history-size
                            (aref (cadr left) 2))
         -1)
     (or (get-text-property 0 'file-history-size
                            (aref (cadr right) 2))
         -1)))

(defun file-history-list--entries ()
  "Return `tabulated-list' entries for `file-history-alist'."
  (mapcar
   (lambda (entry)
     (let* ((file (car entry))
            (closed (cdr entry))
            (attrs (ignore-errors (file-attributes file))))
       (list file
             (vector
              (if (member file file-history-list--marked) "D" " ")
              (propertize (file-name-nondirectory file)
                          'face (if attrs
                                    'file-history-file
                                  'file-history-missing)
                          'mouse-face 'highlight
                          'help-echo
                          (concat file
                                  (when closed
                                    (concat "\nLast closed: "
                                            (format-time-string
                                             "%Y-%m-%d %H:%M:%S"
                                             closed)))))
              (file-history-list--size attrs)
              (file-history-list--modified attrs)
              (propertize (file-history-list--directory file)
                          'face 'file-history-directory)))))
   file-history-alist))

(defun file-history-list--file-at-point ()
  "Return the file on the current line, or signal a user error."
  (or (tabulated-list-get-id)
      (user-error "No file on this line")))

(defun file-history-list--existing-file ()
  "Return an existing file at point, or signal a user error."
  (let ((file (file-history-list--file-at-point)))
    (unless (file-exists-p file)
      (user-error "File no longer exists: %s" file))
    file))

(defun file-history-list-visit ()
  "Visit the file on the current line and kill the history buffer."
  (interactive)
  (let ((history-buffer (current-buffer))
        (file (file-history-list--existing-file)))
    (find-file file)
    (when (buffer-live-p history-buffer)
      (kill-buffer history-buffer))))

(defun file-history-list-visit-other-window ()
  "Visit the file on the current line in another window."
  (interactive)
  (find-file-other-window (file-history-list--existing-file)))

(defun file-history-list-delete ()
  "Mark the file on the current line for removal from the history.
Remove marked files with `file-history-list-execute'."
  (interactive)
  (let ((file (file-history-list--file-at-point)))
    (unless (member file file-history-list--marked)
      (push file file-history-list--marked))
    (tabulated-list-set-col 0 "D" t)
    (forward-line 1)))

(defun file-history-list-unmark ()
  "Remove the removal mark from the file on the current line."
  (interactive)
  (let ((file (file-history-list--file-at-point)))
    (setq file-history-list--marked (delete file file-history-list--marked))
    (tabulated-list-set-col 0 " " t)
    (forward-line 1)))

(defun file-history-list-unmark-all ()
  "Remove all removal marks from the history list."
  (interactive)
  (setq file-history-list--marked nil)
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (when (tabulated-list-get-entry)
        (tabulated-list-set-col 0 " " t))
      (forward-line 1))))

(defun file-history-list-execute ()
  "Remove all files marked in the history list."
  (interactive)
  (let ((files file-history-list--marked))
    (unless files
      (user-error "No files marked for removal"))
    (dolist (file files)
      (setq file-history-alist (assoc-delete-all file file-history-alist)))
    (setq file-history-list--marked nil)
    (tabulated-list-print t)
    (message "Removed %d file%s from the history"
             (length files)
             (if (= (length files) 1) "" "s"))))

(defun file-history-list-quit ()
  "Quit the window and kill the file history buffer."
  (interactive)
  (unless (derived-mode-p 'file-history-list-mode)
    (user-error "Not in a file history buffer"))
  (quit-window t))

(defvar file-history-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'file-history-list-visit)
    (define-key map (kbd "f") #'file-history-list-visit)
    (define-key map (kbd "e") #'file-history-list-visit)
    (define-key map (kbd "o") #'file-history-list-visit-other-window)
    (define-key map (kbd "d") #'file-history-list-delete)
    (define-key map (kbd "x") #'file-history-list-execute)
    (define-key map (kbd "u") #'file-history-list-unmark)
    (define-key map (kbd "U") #'file-history-list-unmark-all)
    (define-key map (kbd "q") #'file-history-list-quit)
    map)
  "Keymap for `file-history-list-mode'.")

(define-derived-mode file-history-list-mode tabulated-list-mode "File History"
  "Major mode for browsing files closed in this Emacs session.
\\<file-history-list-mode-map>
\\[file-history-list-visit] visits the file at point,
\\[file-history-list-visit-other-window] visits it in another window,
\\[file-history-list-delete] marks it for removal, and
\\[file-history-list-execute] removes all marked entries.
\\[revert-buffer] refreshes the displayed file information.
\\[file-history-list-quit] quits the window and kills this buffer."
  :interactive nil
  (setq-local tabulated-list-format
              [("D" 1 nil)
               ("File" 32 t)
               ("Size" 8 file-history-list--size-sort :right-align t)
               ("Modified" 16 t)
               ("Directory" 1 t)])
  ;; `tabulated-list-sort-key' is permanent-local, so reset it when the
  ;; command reuses an existing buffer.
  (setq-local tabulated-list-sort-key nil)
  (setq-local tabulated-list-entries #'file-history-list--entries)
  (setq-local buffer-stale-function
              (lambda (&optional _noconfirm) 'fast))
  (tabulated-list-init-header))

;;;###autoload
(defun file-history-file-list ()
  "Display files closed during this Emacs session.
The list is shown in a `file-history-list-mode' buffer."
  (interactive)
  (let ((buffer (get-buffer-create file-history-buffer-name)))
    (with-current-buffer buffer
      (file-history-list-mode)
      (tabulated-list-print))
    (switch-to-buffer buffer)))

(provide 'file-history)

;;; file-history.el ends here
