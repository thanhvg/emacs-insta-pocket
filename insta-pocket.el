;;; insta-pocket.el --- Instapaper client    -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Thanh Vuong

;; Author: Thanh Vuong <thanhvg@gmail.com>
;; URL: https://github.com/thanhvg/emacs-insta-pocket
;; Package-Requires: ((emacs "29.1") (tablist "1.0"))
;; Version: 0.1.0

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

;; `insta-pocket.el` is an Emacs client for interacting with the
;; Instapaper API, allowing users to manage their bookmarks, folders,
;; and reading content directly from Emacs.

;; This package provides functionalities such as:
;; - Authenticating with a personal access token.
;; - Retrieving a list of bookmarks along with their metadata, including
;;   starred status and tags.
;; - Adding new URLs to the user's Instapaper account.
;; - Archiving or unarchiving bookmarks.
;; - Moving bookmarks between different folders.
;; - Starring or unstarring bookmarks to mark them for later reference.
;; - Viewing standard lists and selecting custom folders by ID.

;; The user interface is built around `tabulated-list-mode`, making it easy
;; to view and interact with bookmarks in a structured format.
;; The package authenticates requests to Instapaper API v2 with a bearer
;; token generated for the user's own account.

;; To start using `insta-pocket`, generate a personal access token from the
;; Instapaper Applications page and set it with
;; `insta-pocket-set-access-token'.

;; Usage:
;; - Use `M-x insta-pocket` to launch the Insta Pocket interface.
;; - Use the key bindings within the mode to interact with bookmarks. For
;;   instance, "o" to read, "a" to archive, and more.

;; This package is licensed under the GNU General Public License v3.

;;; Code:


(require 'tabulated-list)
(require 'tablist)
(require 'url-http)
(require 'url)
(require 'cl-lib)
(require 'json)
(require 'url-util)
(require 'browse-url)
(require 'seq)
(require 'subr-x)

;; Dynamically bound.
(defvar url-http-end-of-headers)
(defvar url-http-response-status)

(defconst insta-pocket-base-url
  "https://www.instapaper.com/api/2"
  "Base URL for the Insta Pocket API.")

(defgroup insta-pocket nil
  "Instapaper client."
  :group 'applications)

(defvar insta-pocket-access-token nil
  "Personal access token for the authenticated Instapaper account.")

(defcustom insta-pocket-token-file
  (expand-file-name "insta-pocket-token" user-emacs-directory)
  "File used to store the Instapaper personal access token."
  :type 'file
  :group 'insta-pocket)

(cl-defstruct (insta-pocket-folder
               (:constructor insta-pocket-folder-create))
  "A cl-defstruct representing a standard list or custom folder."
  folder-id section title)

(defconst insta-pocket--unread-folder
  (insta-pocket-folder-create :folder-id "home" :section "home" :title "home")
  "Folder representing the home list.")

(defconst insta-pocket--starred-folder
  (insta-pocket-folder-create :folder-id "liked" :section "liked" :title "liked")
  "Folder representing liked items.")

(defconst insta-pocket--archive-folder
  (insta-pocket-folder-create :folder-id "archive" :section "archive" :title "archive")
  "Folder representing archived items.")

(defvar insta-pocket--active-folder insta-pocket--unread-folder
  "The currently active folder in the Insta Pocket.")

(defvar insta-pocket--bookmarks (make-hash-table :test 'equal :size 500)
  "Hash table to store bookmarks indexed by their ID.")

(defvar insta-pocket--default-folders
  (list insta-pocket--unread-folder
    insta-pocket--starred-folder
    insta-pocket--archive-folder)
  "List of default folders provided by Insta Pocket.")

(defvar insta-pocket--folders
  nil
  "List of custom folders selected by their numeric IDs.")

;;;###autoload
(defun insta-pocket-set-access-token (token)
  "Save personal access TOKEN for API v2."
  (interactive (list (read-passwd "Instapaper personal access token: ")))
  (unless (and (stringp token) (not (string-empty-p token)))
    (user-error "The access token cannot be empty"))
  (setq insta-pocket-access-token token)
  (make-directory (file-name-directory insta-pocket-token-file) t)
  (with-temp-file insta-pocket-token-file
    (insert token "\n"))
  (set-file-modes insta-pocket-token-file #o600)
  (message "Instapaper access token saved"))

(defun insta-pocket--load-tokens ()
  "Load the personal access token from `insta-pocket-token-file'."
  (if (file-readable-p insta-pocket-token-file)
      (setq insta-pocket-access-token
            (string-trim
             (with-temp-buffer
               (insert-file-contents insta-pocket-token-file)
               (buffer-string))))
    (user-error "No access token found; run `insta-pocket-set-access-token' first"))
  (when (string-empty-p insta-pocket-access-token)
    (user-error "The access token file is empty; run `insta-pocket-set-access-token'"))
  insta-pocket-access-token)

(define-derived-mode insta-pocket-mode tabulated-list-mode "Insta Pocket Mode"
  "Major mode for Instat Pocket."
  :interactive nil
  (setq tabulated-list-format '[("date" 10 t ) ("folder" 10 t) ("tags" 10 t) ("starred" 10 t) ("title" 10 t)])
  (setq tabulated-list-sort-key (cons "date" nil))
  (tabulated-list-init-header)
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook #'insta-pocket--bookmarks-refresh nil t)
  ;; (add-hook 'jira-issues-changed-hook #'tablist-revert)
  (tabulated-list-init-header)
  (tablist-minor-mode))

(defun insta-pocket--bookmarks-refresh (&optional use-cache)
  "Refresh the bookmarks list.
Optionally using cached data if USE-CACHE is non-nil."
  (let ((bookmarks (unless use-cache (insta-pocket--get-bookmarks))))
    (unless use-cache
      (clrhash insta-pocket--bookmarks))
    (mapc
     (lambda (bookmark)
       (puthash (gethash "id" bookmark)
                bookmark
                insta-pocket--bookmarks))
     bookmarks)
    ;; will replace in place make any sense?
    (setq tabulated-list-entries
          (let ((entries nil))
            (maphash
             (lambda (_key it)
               (push
                `(,(gethash "id" it)
                  [,(format-time-string "%F" (gethash "time" it))
                   ,(insta-pocket-folder-title insta-pocket--active-folder)
                   ,(mapconcat (lambda (tags) (gethash "name" tags)) (gethash "tags" it) ",")
                   ,(if (gethash "liked" it) "x" "")
                   (,(gethash "title" it)
                    face link help-echo ,(gethash "url" it))])
                entries))
             insta-pocket--bookmarks)
            entries))))

;;;###autoload
(defun insta-pocket ()
  "Main entry point for Insta Pocket.
Checks for required keys and tokens, and initializes the buffer."
  (interactive)
  (unless insta-pocket-access-token
    (insta-pocket--load-tokens))

  (switch-to-buffer (get-buffer-create "*insta-pocket*"))
  (insta-pocket-mode)
  (tablist-revert))

(defun insta-pocket--parse-json-buffer ()
  "Read json from buffer."
  (if (fboundp 'json-parse-buffer)
      (json-parse-buffer
       :object-type 'hash-table
       :null-object nil
       :false-object nil)
    (let ((json-array-type 'vector)
          (json-object-type 'hash-table)
          (json-false nil))
      (json-read))))

(defun insta-pocket--request (path &optional method params body)
  "Send an API v2 request to PATH using METHOD, query PARAMS, and JSON BODY."
  (unless insta-pocket-access-token
    (insta-pocket--load-tokens))
  (let* ((query (when params
                  (mapconcat
                   (lambda (param)
                     (format "%s=%s"
                             (url-hexify-string (format "%s" (car param)))
                             (url-hexify-string (format "%s" (cdr param)))))
                   params
                   "&")))
         (url (concat insta-pocket-base-url path
                      (when query (concat "?" query))))
         (url-request-method (or method "GET"))
         (url-request-extra-headers
          `(("Authorization" . ,(concat "Bearer " insta-pocket-access-token))
            ("Accept" . "application/json")
            ,@(when body
                '(("Content-Type" . "application/json")))))
         (url-request-data (when body
                             (encode-coding-string (json-encode body) 'utf-8)))
         (response-buffer (url-retrieve-synchronously url t)))
    (unless response-buffer
      (error "No response from Instapaper API"))
    (with-current-buffer response-buffer
      (unwind-protect
          (let* ((status url-http-response-status)
                 (_headers-end (goto-char url-http-end-of-headers))
                 (response-body
                  (buffer-substring-no-properties (point) (point-max)))
                 (data (unless (string-empty-p response-body)
                         (insta-pocket--parse-json-buffer))))
            (unless (and status (<= 200 status) (< status 300))
              (error "Instapaper API request failed (%s): %s"
                     (or status "unknown")
                     (or (and (hash-table-p data)
                              (hash-table-p (gethash "error" data))
                              (gethash "message" (gethash "error" data)))
                         (and (not (string-empty-p response-body)) response-body)
                         "empty response")))
            data)
        (kill-buffer response-buffer)))))

(defun insta-pocket--get-bookmarks ()
  "Get every bookmark in the currently selected section."
  (let ((offset 0)
        (bookmarks nil)
        page)
    (while (or (null page) (= (length page) 500))
      (setq page
            (gethash
             "bookmarks"
             (insta-pocket--request
              "/bookmarks"
              "GET"
              (append
               `(("limit" . 500)
                 ("offset" . ,offset))
               (if (string= (insta-pocket-folder-section insta-pocket--active-folder) "folder")
                   `(("section" . "folder")
                     ("folder_id" . ,(insta-pocket-folder-folder-id insta-pocket--active-folder)))
                 `(("section" . ,(insta-pocket-folder-section insta-pocket--active-folder))))))))
      (setq bookmarks (nconc bookmarks (append page nil))
            offset (+ offset (length page))))
    bookmarks))

(defun insta-pocket--get-text (bookmark-id)
  "Retrieve parsed article content for BOOKMARK-ID."
  (gethash "body"
           (gethash "content"
                    (insta-pocket--request
                     (format "/bookmarks/%s/parse" bookmark-id)
                     "POST"
                     nil
                     (make-hash-table :test 'equal)))))

(defun insta-pocket--get-folders ()
  "Return built-in folders and custom folders selected by numeric ID."
  (append insta-pocket--default-folders insta-pocket--folders))

(defun insta-pocket--folder-by-title (title)
  "Return the folder named TITLE, creating a numeric custom folder if needed."
  (or (seq-find (lambda (folder)
                  (string= title (insta-pocket-folder-title folder)))
                (insta-pocket--get-folders))
      (when (string-match "\\`Folder \\([0-9]+\\)\\'" title)
        (let ((folder (insta-pocket-folder-create
                       :folder-id (match-string 1 title)
                       :section "folder"
                       :title title)))
          (push folder insta-pocket--folders)
          folder))))

(defun insta-pocket-select-folder (folder-title)
  "Select FOLDER-TITLE or a custom folder identified by its numeric ID."
  (interactive
   (let ((choice (completing-read
                  "Select list or custom folder: "
                  (append
                   (mapcar #'insta-pocket-folder-title
                           (append insta-pocket--default-folders insta-pocket--folders))
                   '("Custom folder ID...")))))
     (list (if (equal choice "Custom folder ID...")
               (format "Folder %s" (read-string "Folder ID: "))
             choice))))
  (unless (string= folder-title (insta-pocket-folder-title insta-pocket--active-folder))
    (clrhash insta-pocket--bookmarks)
    (setq insta-pocket--active-folder
          (or (insta-pocket--folder-by-title folder-title)
              (user-error "Unknown folder: %s" folder-title)))
    (tablist-revert)))

(defun insta-pocket-get-url-under-point ()
  "Attempt to locate a URL under the current point.
Returns nil if no URL found."
  (let ((url (get-text-property (point) 'shr-url)))
    (if url
        url
      (browse-url-url-at-point))))

(defun insta-pocket--add-url (url)
  "Add the specified URL to Insta Pocket."
  (let ((body (make-hash-table :test 'equal)))
    (puthash "url" url body)
    (insta-pocket--request "/bookmarks" "POST" nil body)
    (message "Insta Pocket %s added" url)))

;;;###autoload
(defun insta-pocket-add (url)
  "Prompt for a URL to add to Insta Pocket."
  (interactive
   (let* ((url (insta-pocket-get-url-under-point))
          (prompt (if url
                      (format "URL (default: %s): " url)
                    "URL: ")))
     (list
      (read-string prompt nil nil url))))
  (insta-pocket--add-url url))

(defun insta-pocket-read (bookmark-id)
  "Read the content of the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (let ((text (insta-pocket--get-text bookmark-id)  )
        (buffer (get-buffer-create "*insta-pocket-read*")))

    (with-current-buffer buffer
      (special-mode)
      (let (buffer-read-only)
        (erase-buffer)
        (insert text)
        (shr-render-region (point-min) (point-max))
        (goto-char (point-min))))
    (switch-to-buffer buffer)))

(defun insta-pocket--archive (bookmark-id)
  "Archive the bookmark identified by BOOKMARK-ID."
  (insta-pocket--move bookmark-id "archive"))

(defun insta-pocket--unarchive (bookmark-id)
  "Unarchive the bookmark identified by BOOKMARK-ID."
  (insta-pocket--move bookmark-id "home"))

(defun insta-pocket--star (bookmark-id)
  "Star the bookmark identified by BOOKMARK-ID."
  (insta-pocket--request (format "/bookmarks/%s/like" bookmark-id) "POST"))

(defun insta-pocket--unstar (bookmark-id)
  "Unstar the bookmark identified by BOOKMARK-ID."
  (insta-pocket--request (format "/bookmarks/%s/like" bookmark-id) "DELETE"))

(defun insta-pocket--move (bookmark-id folder-id)
  "Move the bookmark.
Identified by BOOKMARK-ID to the folder identified by FOLDER-ID."
  (let ((body (make-hash-table :test 'equal)))
    (puthash "section" folder-id body)
    (insta-pocket--request
     (format "/bookmarks/%s/move" bookmark-id)
     "POST" nil body)))

(defun insta-pocket-move (bookmark-id folder-title)
  "Move the bookmark.
Identified by BOOKMARK-ID to the folder with the specified FOLDER-TITLE."
  (interactive
   (list (tabulated-list-get-id)
         (let ((choice
                (completing-read
                 "Move to home, archive, or custom folder: "
                 (append
                  (mapcar #'insta-pocket-folder-title
                          (list insta-pocket--unread-folder insta-pocket--archive-folder))
                  (mapcar #'insta-pocket-folder-title insta-pocket--folders)
                  '("Custom folder ID...")))))
           (if (equal choice "Custom folder ID...")
               (format "Folder %s" (read-string "Folder ID: "))
             choice))))

  (let* ((folder (or (insta-pocket--folder-by-title folder-title)
                     (user-error "Unknown folder: %s" folder-title)))
         (folder-id (insta-pocket-folder-folder-id folder)))
    (unless (or (member folder-id '("home" "archive"))
                (string-match-p "\\`[0-9]+\\'" folder-id))
      (user-error "This list cannot be used as a move destination"))
    (insta-pocket--move (number-to-string bookmark-id) folder-id))

  (tabulated-list-delete-entry)
  (message "Move `%s` to folder %s."
           (gethash "title" (gethash bookmark-id insta-pocket--bookmarks))
           folder-title)
  (remhash bookmark-id insta-pocket--bookmarks))

(defun insta-pocket--modify-entry (idx val)
  "Modify the column IDX with VAL.
IDX start from 0. This deletes the entry and put it back"
  ;; manualy delete and add modify entry
  (when-let* ((point-org (point))
              (entry (tabulated-list-delete-entry)))
    (tabulated-list-print-entry (car entry)
                                (let ((cols (cadr entry)))
                                  (aset cols idx val)
                                  cols))
    (goto-char point-org)))

(defun insta-pocket-star (bookmark-id)
  "Star the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (insta-pocket--star (number-to-string bookmark-id))
  (let ((bookmark (gethash bookmark-id insta-pocket--bookmarks)))
    (puthash "liked" t bookmark))

  ;; (insta-pocket--bookmarks-refresh t)
  ;; (tabulated-list-print t)
  (insta-pocket--modify-entry 3 "x"))

(defun insta-pocket-unstar (bookmark-id)
  "Unstar the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (insta-pocket--unstar (number-to-string bookmark-id))
  (let ((bookmark (gethash bookmark-id insta-pocket--bookmarks)))
    (puthash "liked" nil bookmark))
  (if (equal insta-pocket--active-folder insta-pocket--starred-folder)
      (progn
        (remhash bookmark-id insta-pocket--bookmarks)
        (tabulated-list-delete-entry))
    ;; (insta-pocket--bookmarks-refresh t)
    ;; (tabulated-list-print t)
    (insta-pocket--modify-entry 3 "")))

(defun insta-pocket-archive (bookmark-id)
  "Archive the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (unless (equal insta-pocket--active-folder insta-pocket--archive-folder)
    (insta-pocket--archive (number-to-string bookmark-id))
    (message "Archive `%s`."
             (gethash "title" (gethash bookmark-id insta-pocket--bookmarks)))
    (remhash bookmark-id insta-pocket--bookmarks)
    (tabulated-list-delete-entry)))

(defun insta-pocket-unarchive (bookmark-id)
  "Unarchive the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (when (equal insta-pocket--active-folder insta-pocket--archive-folder)
    (message "Unarchive `%s`."
           (gethash "title" (gethash bookmark-id insta-pocket--bookmarks)))
    (insta-pocket--unarchive (number-to-string bookmark-id))
    (remhash bookmark-id insta-pocket--bookmarks)
    (tabulated-list-delete-entry)))

(defvar insta-pocket-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "o" 'insta-pocket-read)
    (define-key map "c" 'insta-pocket-move)
    (define-key map "f" 'insta-pocket-select-folder)
    (define-key map "a" 'insta-pocket-archive)
    (define-key map "A" 'insta-pocket-unarchive)
    (define-key map "x" 'insta-pocket-star)
    (define-key map "X" 'insta-pocket-unstar)
    map)
  "Keymap for `insta-pocket-mode'.")

(provide 'insta-pocket)
;;; insta-pocket.el ends here

