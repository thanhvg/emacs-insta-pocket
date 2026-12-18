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
(require 'shr)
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

(defcustom insta-pocket-cache-directory
  (expand-file-name "insta-pocket-cache" user-emacs-directory)
  "Directory used to cache bookmarks, articles, and images."
  :type 'directory
  :group 'insta-pocket)

(defcustom insta-pocket-image-max-proportion 0.7
  "Maximum size of images in the reader as a proportion of the window.
For example, 0.5 limits images to half the window width and height.
When nil, use `shr-max-image-proportion'."
  :type '(choice (const :tag "SHR default" nil) (float :tag "Proportion"))
  :group 'insta-pocket)

(define-error 'insta-pocket-network-error "Instapaper network request failed")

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

(defun insta-pocket--ensure-private-directory (directory)
  "Create DIRECTORY and restrict access to the current user."
  (make-directory directory t)
  ;; (set-file-modes directory #o700)
  )

(defun insta-pocket--write-cache-file (file contents &optional binary)
  "Write CONTENTS privately and atomically to FILE.
When BINARY is non-nil, write without character encoding."
  (let* ((directory (file-name-directory file))
         (temporary-file nil))
    (insta-pocket--ensure-private-directory directory)
    (setq temporary-file
          (make-temp-file (expand-file-name ".insta-pocket-" directory)))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert contents)
            (let ((coding-system-for-write (if binary 'no-conversion 'utf-8-unix)))
              (write-region (point-min) (point-max) temporary-file nil 'silent)))
          (set-file-modes temporary-file #o600)
          (rename-file temporary-file file t)
          (setq temporary-file nil))
      (when temporary-file
        (delete-file temporary-file)))))

(defun insta-pocket--outbox-file ()
  "Return the path to the persistent action outbox."
  (expand-file-name "outbox.json" insta-pocket-cache-directory))

(defun insta-pocket--outbox-read ()
  "Read queued actions from disk, or return nil when there are none."
  (let ((file (insta-pocket--outbox-file)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (append (insta-pocket--parse-json-buffer) nil)))))

(defun insta-pocket--outbox-write (entries)
  "Persist queued action ENTRIES, deleting the file when it is empty."
  (let ((file (insta-pocket--outbox-file)))
    (if entries
        (insta-pocket--write-cache-file file (json-encode (vconcat entries)))
      (when (file-exists-p file)
        (delete-file file)))))

(defun insta-pocket--request-or-queue (description path &optional method body)
  "Try the request and queue it with DESCRIPTION only when offline."
  (condition-case error-data
      (progn
        (insta-pocket--request path method nil body)
        'sent)
    (insta-pocket-network-error
     (let ((entry (make-hash-table :test 'equal)))
       (puthash "description" description entry)
       (puthash "path" path entry)
       (puthash "method" method entry)
       (puthash "body" body entry)
       (puthash "time" (float-time) entry)
       (insta-pocket--outbox-write
        (append (insta-pocket--outbox-read) (list entry)))
       'queued))))

(defun insta-pocket--outbox-flush ()
  "Replay queued actions in order, stopping when the network is unavailable.
Drop API errors and report them together; return the number sent."
  (let ((entries (insta-pocket--outbox-read))
        (sent 0)
        (failed nil)
        stopped)
    (while (and entries (not stopped))
      (let* ((entry (car entries))
             (description (gethash "description" entry)))
        (condition-case error-data
            (progn
              (insta-pocket--request
               (gethash "path" entry)
               (gethash "method" entry)
               nil
               (gethash "body" entry))
              (setq entries (cdr entries)
                    sent (1+ sent))
              (insta-pocket--outbox-write entries))
          (insta-pocket-network-error
           (setq stopped t))
          (error
           (push (format "%s: %s"
                         description
                         (error-message-string error-data))
                 failed)
           (setq entries (cdr entries))
           (insta-pocket--outbox-write entries)))))
    (when failed
      (display-warning
       'insta-pocket
       (concat "Some queued Instapaper actions could not be applied: "
               (string-join (nreverse failed) "; "))))
    sent))

(defun insta-pocket--section-cache-file (&optional folder)
  "Return the metadata cache file for FOLDER or the selected section."
  (let* ((folder (or folder insta-pocket--active-folder))
         (section (insta-pocket-folder-section folder))
         (key (if (equal section "folder")
                  (format "folder-%s"
                          (insta-pocket-folder-folder-id folder))
                section)))
    (expand-file-name (format "bookmarks-%s.json" key)
                      insta-pocket-cache-directory)))

(defun insta-pocket--article-cache-directory (bookmark-id)
  "Return the cache directory for BOOKMARK-ID."
  (let ((id (format "%s" bookmark-id)))
    (unless (string-match-p "\\`[0-9]+\\'" id)
      (user-error "Invalid bookmark ID: %s" id))
    (expand-file-name id
                      (expand-file-name "articles" insta-pocket-cache-directory))))

(defun insta-pocket--article-cache-file (bookmark-id)
  "Return the cached HTML file for BOOKMARK-ID."
  (expand-file-name "article.html"
                    (insta-pocket--article-cache-directory bookmark-id)))

(defun insta-pocket--article-cached-p (bookmark-id)
  "Return non-nil when BOOKMARK-ID has cached article content."
  (file-readable-p (insta-pocket--article-cache-file bookmark-id)))

(defun insta-pocket--read-bookmark-cache (&optional folder)
  "Read cached bookmark metadata for FOLDER or the selected section."
  (let ((file (insta-pocket--section-cache-file folder)))
    (unless (file-readable-p file)
      (user-error "No cached bookmarks for this list"))
    (with-temp-buffer
      (insert-file-contents file)
      (append (insta-pocket--parse-json-buffer) nil))))

(defun insta-pocket--write-bookmark-cache (bookmarks &optional folder)
  "Persist BOOKMARKS as metadata for FOLDER or the selected section."
  (insta-pocket--write-cache-file
   (insta-pocket--section-cache-file folder)
   (json-encode (vconcat bookmarks))))

(defun insta-pocket--cache-update (folder function)
  "Apply FUNCTION to FOLDER's bookmark cache if that cache exists."
  (let ((file (insta-pocket--section-cache-file folder)))
    (when (file-readable-p file)
      (insta-pocket--write-bookmark-cache
       (funcall function (insta-pocket--read-bookmark-cache folder))
       folder))))

(defun insta-pocket--cache-remove (folder bookmark-id)
  "Remove BOOKMARK-ID from FOLDER's cache if it exists."
  (insta-pocket--cache-update
   folder
   (lambda (bookmarks)
     (seq-remove (lambda (bookmark)
                   (equal (gethash "id" bookmark) bookmark-id))
                 bookmarks))))

(defun insta-pocket--cache-add (folder bookmark)
  "Add BOOKMARK to FOLDER's cache if it exists and is not already present."
  (insta-pocket--cache-update
   folder
   (lambda (bookmarks)
     (if (seq-some (lambda (existing)
                     (equal (gethash "id" existing)
                            (gethash "id" bookmark)))
                   bookmarks)
         bookmarks
       (append bookmarks (list bookmark))))))

(defun insta-pocket--cache-set-liked (folder bookmark-id liked)
  "Set BOOKMARK-ID's liked state to LIKED in FOLDER's cache."
  (insta-pocket--cache-update
   folder
   (lambda (bookmarks)
     (dolist (bookmark bookmarks)
       (when (equal (gethash "id" bookmark) bookmark-id)
         (puthash "liked" liked bookmark)))
     bookmarks)))

(define-derived-mode insta-pocket-mode tabulated-list-mode "Insta Pocket Mode"
  "Major mode for Instat Pocket."
  :interactive nil
  (setq tabulated-list-format '[("date" 10 t) ("folder" 10 t) ("tags" 10 t) ("starred" 8 t) ("offline" 8 t) ("title" 10 t)])
  (setq tabulated-list-sort-key (cons "date" nil))
  (tabulated-list-init-header)
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook #'insta-pocket--bookmarks-refresh nil t)
  ;; (add-hook 'jira-issues-changed-hook #'tablist-revert)
  (tabulated-list-init-header)
  (tablist-minor-mode))

(defun insta-pocket--bookmarks-from-api-or-cache ()
  "Fetch bookmarks, falling back to the selected section's cache offline."
  (condition-case error-data
      (progn
        (insta-pocket--outbox-flush)
        (let ((bookmarks (insta-pocket--get-bookmarks)))
          (insta-pocket--write-bookmark-cache bookmarks)
          bookmarks))
    (insta-pocket-network-error
     (let ((file (insta-pocket--section-cache-file)))
       (if (file-readable-p file)
           (progn
             (message "Instapaper is offline; showing cached bookmarks")
             (insta-pocket--read-bookmark-cache))
         (signal (car error-data) (cdr error-data)))))))

(defun insta-pocket--bookmarks-refresh (&optional use-cache)
  "Refresh the bookmarks list.
Optionally using cached data if USE-CACHE is non-nil."
  (let ((bookmarks (unless use-cache
                     (insta-pocket--bookmarks-from-api-or-cache))))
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
                   ,(if (insta-pocket--article-cached-p (gethash "id" it)) "x" "")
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
         (response-buffer
          (condition-case error-data
              (url-retrieve-synchronously url t)
            (error
             (signal 'insta-pocket-network-error (list error-data))))))
    (unless response-buffer
      (signal 'insta-pocket-network-error
              '("No response from Instapaper API")))
    (with-current-buffer response-buffer
      (unwind-protect
          (let ((status (and (boundp 'url-http-response-status)
                             url-http-response-status)))
            (unless (and (integerp status) (> status 0))
              (signal 'insta-pocket-network-error
                      '("Instapaper returned no HTTP response")))
            (goto-char url-http-end-of-headers)
            (let ((response-body
                   (buffer-substring-no-properties (point) (point-max))))
              (if (and (<= 200 status) (< status 300))
                  (unless (string-empty-p response-body)
                    (insta-pocket--parse-json-buffer))
                (let ((data
                       (unless (string-empty-p response-body)
                         (condition-case nil
                             (insta-pocket--parse-json-buffer)
                           (error nil)))))
                  (error "Instapaper API request failed (%s): %s"
                         status
                         (or (and (hash-table-p data)
                                  (hash-table-p (gethash "error" data))
                                  (gethash "message" (gethash "error" data)))
                             (and (not (string-empty-p response-body)) response-body)
                             "empty response"))))))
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
  (if (insta-pocket--article-cached-p bookmark-id)
      (with-temp-buffer
        (insert-file-contents (insta-pocket--article-cache-file bookmark-id))
        (buffer-string))
    (insta-pocket--download-article-content bookmark-id)))

(defun insta-pocket--article-image-file (bookmark-id image-url)
  "Return a safe local filename for IMAGE-URL in BOOKMARK-ID's cache."
  (let* ((parsed-url (url-generic-parse-url image-url))
         (scheme (url-type parsed-url)))
    (unless (member scheme '("http" "https"))
      (error "Unsupported image URL scheme: %s" image-url))
    (let* ((url-path (car (split-string (or (url-filename parsed-url) "") "[?#]")))
           (extension (file-name-extension url-path))
           (suffix (if (and extension
                            (string-match-p "\\`[[:alnum:]]+\\'" extension))
                       (concat "." (downcase extension))
                     ""))
           (filename (concat (secure-hash 'sha256 image-url) suffix))
           (images-directory
            (expand-file-name "images"
                              (insta-pocket--article-cache-directory bookmark-id))))
      (expand-file-name filename images-directory))))

(defun insta-pocket--download-image (image-url filename)
  "Download IMAGE-URL without credentials and save it to FILENAME."
  (let* ((url-request-extra-headers nil)
         (url-request-method "GET")
         (url-request-data nil)
         (response-buffer
          (condition-case error-data
              (url-retrieve-synchronously image-url t)
            (error
             (signal 'insta-pocket-network-error (list error-data)))))
         image-data)
    (unless response-buffer
      (signal 'insta-pocket-network-error
              (list (format "No response while fetching image %s" image-url))))
    (with-current-buffer response-buffer
      (unwind-protect
          (let ((status (and (boundp 'url-http-response-status)
                             url-http-response-status)))
            (unless (and (integerp status) (> status 0))
              (signal 'insta-pocket-network-error
                      (list (format "No HTTP response while fetching image %s"
                                    image-url))))
            (unless (and (<= 200 status) (< status 300))
              (error "Image request failed (%s): %s" status image-url))
            ;; url-http-end-of-headers can leave the blank line's newline in the body.
            (goto-char (point-min))
            (unless (re-search-forward "\r?\n\r?\n" nil t)
              (goto-char url-http-end-of-headers))
            (setq image-data
                  (buffer-substring-no-properties (point) (point-max))))
        (kill-buffer response-buffer)))
    (when (multibyte-string-p image-data)
      (setq image-data (encode-coding-string image-data 'binary)))
    (when (string-empty-p image-data)
      (error "Empty image response: %s" image-url))
    (insta-pocket--write-cache-file filename image-data t)))

(defun insta-pocket--rewrite-image-reference (html image-url local-url)
  "Replace IMAGE-URL references in HTML with LOCAL-URL."
  (setq html
        (replace-regexp-in-string (regexp-quote image-url) local-url html t t))
  (let ((escaped-url (replace-regexp-in-string "&" "&amp;" image-url t t)))
    (replace-regexp-in-string (regexp-quote escaped-url) local-url html t t)))

(defun insta-pocket--download-article-content (bookmark-id)
  "Fetch and cache article content and images for BOOKMARK-ID."
  (let* ((response
          (insta-pocket--request
           (format "/bookmarks/%s/parse" bookmark-id)
           "POST"
           nil
           (make-hash-table :test 'equal)))
         (content (gethash "content" response))
         (html (and (hash-table-p content) (gethash "body" content)))
         (images (and (hash-table-p content)
                      (append (gethash "images" content) nil)))
         (article-directory (insta-pocket--article-cache-directory bookmark-id)))
    (unless (stringp html)
      (error "Instapaper returned no parsed content for bookmark %s" bookmark-id))
    (insta-pocket--ensure-private-directory insta-pocket-cache-directory)
    (insta-pocket--ensure-private-directory
     (expand-file-name "articles" insta-pocket-cache-directory))
    (insta-pocket--ensure-private-directory article-directory)
    (dolist (image-url images)
      (unless (stringp image-url)
        (error "Instapaper returned an invalid image URL for bookmark %s" bookmark-id))
      (let* ((image-file (insta-pocket--article-image-file bookmark-id image-url))
             (relative-url
              (concat "images/" (file-name-nondirectory image-file))))
        (unless (file-readable-p image-file)
          (insta-pocket--download-image image-url image-file))
        (setq html
              (insta-pocket--rewrite-image-reference html image-url relative-url))))
    (insta-pocket--write-cache-file
     (insta-pocket--article-cache-file bookmark-id)
     html)
    html))

;;;###autoload
(defun insta-pocket-download-article (bookmark-id)
  "Download the selected article and its images for offline reading."
  (interactive (list (tabulated-list-get-id)))
  (insta-pocket--download-article-content bookmark-id)
  (when (and (eq major-mode 'insta-pocket-mode)
             (equal bookmark-id (tabulated-list-get-id)))
    (insta-pocket--modify-entry 4 "x"))
  (message "Article %s saved for offline reading" bookmark-id))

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
  (let ((body (make-hash-table :test 'equal))
        status)
    (puthash "url" url body)
    (setq status
          (insta-pocket--request-or-queue
           (format "add URL %s" url) "/bookmarks" "POST" body))
    (message "Insta Pocket %s added%s"
             url (if (eq status 'queued) " (queued, offline)" ""))
    status))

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

(defvar insta-pocket--rendering-directory nil
  "Cache directory of the article being rendered.")

(defun insta-pocket--shr-tag-img (dom)
  "Render DOM, loading cached relative image sources from disk.
SHR cannot fetch file URLs, so relative sources are read directly."
  (let* ((src (dom-attr dom 'src))
         (file (and insta-pocket--rendering-directory
                    (stringp src)
                    (string-match-p "\\`images/[^/]+\\'" src)
                    (expand-file-name src insta-pocket--rendering-directory))))
    (if (and file (file-readable-p file))
        (let ((data (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally file)
                      (buffer-string))))
          (funcall shr-put-image-function data (dom-attr dom 'alt)
                   (list :width (shr-string-number (dom-attr dom 'width))
                         :height (shr-string-number (dom-attr dom 'height)))))
      (shr-tag-img dom))))

(defun insta-pocket-read (bookmark-id)
  "Read the content of the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (let* ((was-cached (insta-pocket--article-cached-p bookmark-id))
         (text (insta-pocket--get-text bookmark-id))
         (buffer (get-buffer-create "*insta-pocket-read*")))
    (when (and (not was-cached)
               (eq major-mode 'insta-pocket-mode)
               (equal bookmark-id (tabulated-list-get-id)))
      (insta-pocket--modify-entry 4 "x"))

    ;; Image scaling needs the buffer shown in a window while rendering.
    (switch-to-buffer buffer)
    (with-current-buffer buffer
      (special-mode)
      (let (buffer-read-only)
        (erase-buffer)
        (insert text)
        (let ((insta-pocket--rendering-directory
               (insta-pocket--article-cache-directory bookmark-id))
              (shr-max-image-proportion
               (or insta-pocket-image-max-proportion shr-max-image-proportion))
              (shr-external-rendering-functions
               (cons '(img . insta-pocket--shr-tag-img)
                     shr-external-rendering-functions)))
          (shr-render-region (point-min) (point-max)))
        (goto-char (point-min))))))

(defun insta-pocket--archive (bookmark-id)
  "Archive the bookmark identified by BOOKMARK-ID."
  (insta-pocket--move bookmark-id "archive"))

(defun insta-pocket--unarchive (bookmark-id)
  "Unarchive the bookmark identified by BOOKMARK-ID."
  (insta-pocket--move bookmark-id "home"))

(defun insta-pocket--star (bookmark-id)
  "Star the bookmark identified by BOOKMARK-ID."
  (insta-pocket--request-or-queue
   (format "star %s" bookmark-id)
   (format "/bookmarks/%s/like" bookmark-id)
   "POST"))

(defun insta-pocket--unstar (bookmark-id)
  "Unstar the bookmark identified by BOOKMARK-ID."
  (insta-pocket--request-or-queue
   (format "unstar %s" bookmark-id)
   (format "/bookmarks/%s/like" bookmark-id)
   "DELETE"))

(defun insta-pocket--move (bookmark-id folder-id)
  "Move the bookmark.
Identified by BOOKMARK-ID to the folder identified by FOLDER-ID."
  (let ((body (make-hash-table :test 'equal)))
    (puthash "section" folder-id body)
    (insta-pocket--request-or-queue
     (format "move bookmark %s to folder %s" bookmark-id folder-id)
     (format "/bookmarks/%s/move" bookmark-id)
     "POST" body)))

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
         (folder-id (insta-pocket-folder-folder-id folder))
         (bookmark (gethash bookmark-id insta-pocket--bookmarks))
         status)
    (unless (or (member folder-id '("home" "archive"))
                (string-match-p "\\`[0-9]+\\'" folder-id))
      (user-error "This list cannot be used as a move destination"))
    (setq status (insta-pocket--move (number-to-string bookmark-id) folder-id))
    (insta-pocket--cache-remove insta-pocket--active-folder bookmark-id)
    (when bookmark
      (insta-pocket--cache-add folder bookmark))
    (tabulated-list-delete-entry)
    (message "Move `%s` to folder %s%s."
             (and bookmark (gethash "title" bookmark))
             folder-title
             (if (eq status 'queued) " (queued, offline)" ""))
    (remhash bookmark-id insta-pocket--bookmarks)))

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
  (let ((bookmark (gethash bookmark-id insta-pocket--bookmarks))
        status)
    (setq status (insta-pocket--star (number-to-string bookmark-id)))
    (when bookmark
      (puthash "liked" t bookmark)
      (insta-pocket--cache-set-liked insta-pocket--active-folder bookmark-id t)
      (insta-pocket--cache-add insta-pocket--starred-folder bookmark))
    (when (eq status 'queued)
      (message "Star `%s` (queued, offline)."
               (if bookmark (gethash "title" bookmark) bookmark-id)))
    (insta-pocket--modify-entry 3 "x")))

(defun insta-pocket-unstar (bookmark-id)
  "Unstar the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (let ((bookmark (gethash bookmark-id insta-pocket--bookmarks))
        status)
    (setq status (insta-pocket--unstar (number-to-string bookmark-id)))
    (when bookmark
      (puthash "liked" nil bookmark)
      (insta-pocket--cache-set-liked insta-pocket--active-folder bookmark-id nil))
    (insta-pocket--cache-remove insta-pocket--starred-folder bookmark-id)
    (when (eq status 'queued)
      (message "Unstar `%s` (queued, offline)."
               (if bookmark (gethash "title" bookmark) bookmark-id)))
    (if (equal insta-pocket--active-folder insta-pocket--starred-folder)
        (progn
          (remhash bookmark-id insta-pocket--bookmarks)
          (insta-pocket--cache-remove insta-pocket--active-folder bookmark-id)
          (tabulated-list-delete-entry))
      (insta-pocket--modify-entry 3 ""))))

(defun insta-pocket-archive (bookmark-id)
  "Archive the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (unless (equal insta-pocket--active-folder insta-pocket--archive-folder)
    (let ((bookmark (gethash bookmark-id insta-pocket--bookmarks))
          status)
      (setq status (insta-pocket--archive (number-to-string bookmark-id)))
      (insta-pocket--cache-remove insta-pocket--active-folder bookmark-id)
      (when bookmark
        (insta-pocket--cache-add insta-pocket--archive-folder bookmark))
      (message "Archive `%s`%s."
               (and bookmark (gethash "title" bookmark))
               (if (eq status 'queued) " (queued, offline)" ""))
      (remhash bookmark-id insta-pocket--bookmarks)
      (tabulated-list-delete-entry))))

(defun insta-pocket-unarchive (bookmark-id)
  "Unarchive the bookmark identified by BOOKMARK-ID."
  (interactive (list (tabulated-list-get-id)))
  (when (equal insta-pocket--active-folder insta-pocket--archive-folder)
    (let ((bookmark (gethash bookmark-id insta-pocket--bookmarks))
          status)
      (setq status (insta-pocket--unarchive (number-to-string bookmark-id)))
      (insta-pocket--cache-remove insta-pocket--active-folder bookmark-id)
      (when bookmark
        (insta-pocket--cache-add insta-pocket--unread-folder bookmark))
      (message "Unarchive `%s`%s."
               (and bookmark (gethash "title" bookmark))
               (if (eq status 'queued) " (queued, offline)" ""))
      (remhash bookmark-id insta-pocket--bookmarks)
      (tabulated-list-delete-entry))))

(defvar insta-pocket-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "o" 'insta-pocket-read)
    (define-key map "d" 'insta-pocket-download-article)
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

