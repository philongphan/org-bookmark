;;; org-bookmark.el --- Capture and retrieve URL bookmarks in Org Mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: Phi-Long Phan
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (transient "0.3.0"))
;; Keywords: convenience, org, bookmarks
;; URL: https://github.com/philongphan/org-bookmark

;;; Commentary:
;; Simple package to capture URL bookmarks into an Org file with hierarchical
;; organization. Retrieval via completing-read with transient menu for actions.

;;; Code:

(require 'org)
(require 'url)
(require 'transient)

;;; Customization

(defgroup org-bookmark nil
  "Capture and retrieve URL bookmarks in Org Mode."
  :group 'org
  :prefix "org-bookmark-")

(defcustom org-bookmark-file "~/bookmarks.org"
  "File where bookmarks are stored."
  :type 'file
  :group 'org-bookmark)

;;; Helper Functions

(defun org-bookmark--url-p (string)
  "Return non-nil if STRING looks like a URL."
  (and (stringp string)
       (string-match-p "^https?://" string)))

(defun org-bookmark--get-clipboard-url ()
  "Return URL from clipboard if present, otherwise nil."
  (let ((clip (current-kill 0 t)))
    (when (org-bookmark--url-p clip)
      clip)))

(defun org-bookmark--get-outline-paths ()
  "Return alist of (display-path . marker) for all headings." 
  (let ((paths nil))
    (with-current-buffer (find-file-noselect org-bookmark-file)
      (org-map-entries
       (lambda ()
         (let* ((heading (org-get-heading t t t t))
                (path (org-format-outline-path
                       (append (org-get-outline-path) (list heading))
                       most-positive-fixnum nil "/"))
                (marker (point-marker)))
           (push (cons path marker) paths)))))
    (nreverse paths)))

(defun org-bookmark--get-all-bookmarks ()
  "Return list of plists with bookmark data."
  (let ((bookmarks nil))
    (with-current-buffer (find-file-noselect org-bookmark-file)
      (org-element-map (org-element-parse-buffer) 'link
        (lambda (link)
          (when (string= (org-element-property :type link) "https")
            (let* ((url (concat "https:" (org-element-property :path link)))
                   (parent (org-element-property :parent link))
                   (title (org-element-interpret-data
                           (org-element-contents parent)))
                   (pos (org-element-property :begin parent))
                   (path (save-excursion
                           (goto-char pos)
                           (org-format-outline-path
                            (org-get-outline-path t)
                            most-positive-fixnum nil "/"))))
              (push (list :title (string-trim title)
                          :url url
                          :path path
                          :marker (set-marker (make-marker) pos))
                    bookmarks))))))
    (nreverse bookmarks)))

;;; Capture

;;;###autoload
(defun org-bookmark-capture ()
  "Capture a new bookmark to org-bookmark-file." 
  (interactive)
  (let* ((url-from-clip (org-bookmark--get-clipboard-url))
         (url (read-string "URL: " url-from-clip))
         (title-final (read-string "Title: " ))
         (paths (org-bookmark--get-outline-paths))
         (path-choice (completing-read "Save under: " 
                                       (mapcar #'car paths)
                                       nil nil))
         (marker (cdr (assoc path-choice paths))))
    (with-current-buffer (find-file-noselect org-bookmark-file)
      (goto-char marker)
      (org-end-of-subtree t t)
      (insert (format "** [[%s][%s]]\n" url title-final))
      (save-buffer))
    (message "Bookmark saved: %s" title-final)))

;;; Retrieve and Actions

(defvar org-bookmark--current-selection nil
  "Currently selected bookmark data for transient menu.")

(defun org-bookmark--visit ()
  "Visit the URL in browser."
  (interactive)
  (when org-bookmark--current-selection
    (browse-url (plist-get org-bookmark--current-selection :url))
    (message "Opening: %s" (plist-get org-bookmark--current-selection :title))))

(defun org-bookmark--copy-url ()
  "Copy URL to clipboard."
  (interactive)
  (when org-bookmark--current-selection
    (kill-new (plist-get org-bookmark--current-selection :url))
    (message "Copied to clipboard: %s" 
             (plist-get org-bookmark--current-selection :url))))

(defun org-bookmark--goto ()
  "Go to bookmark location in org file."
  (interactive)
  (when org-bookmark--current-selection
    (let ((marker (plist-get org-bookmark--current-selection :marker)))
      (switch-to-buffer (marker-buffer marker))
      (goto-char marker)
      (org-show-context)
      (recenter))))

(transient-define-prefix org-bookmark-transient ()
  "Actions for selected bookmark." 
  ["Actions"
   [("RET" "Visit in browser" org-bookmark--visit)]
   [("c" "Copy URL to clipboard" org-bookmark--copy-url)
    ("g" "Go to location in org file" org-bookmark--goto)]]
  ["Other"
   [("q" "Quit" transient-quit-one)]])

;;;###autoload
(defun org-bookmark-retrieve ()
  "Retrieve and act on a bookmark."
  (interactive)
  (let* ((bookmarks (org-bookmark--get-all-bookmarks))
         (candidates (mapcar 
                      (lambda (bm)
                        (cons (format "%s — %s"
                                      (plist-get bm :title)
                                      (plist-get bm :path))
                              bm))
                      bookmarks))
         (choice (completing-read "Bookmark: " candidates nil t))
         (selected (cdr (assoc choice candidates))))
    (setq org-bookmark--current-selection selected)
    (org-bookmark-transient)))

;;; Keymap

(defvar org-bookmark-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "c") #'org-bookmark-capture)
    (define-key map (kbd "r") #'org-bookmark-retrieve)
    (define-key map (kbd "b") #'org-bookmark-retrieve)
    map)
  "Keymap for org-bookmark commands.")

;;;###autoload
(define-prefix-command 'org-bookmark-command-map)
(fset 'org-bookmark-command-map org-bookmark-map)

;; Suggested binding: (global-set-key (kbd "C-c b") 'org-bookmark-command-map)

(provide 'org-bookmark)
;;; org-bookmark.el ends here
