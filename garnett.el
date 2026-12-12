;;; garnett.el --- Configurable settings for the web export.  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Maximilian Kueffner

;; Author: Maximilian Kueffner <poverobuosodonati@gmail.com>
;; Keywords: lisp, convenience

;; This program is free software; you can redistribute it and/or modify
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

;; 

;;; Code:

(require 'dom)
(require 'org-element)
(require 'ox-publish)

(defgroup garnett nil
  "Static site generator."
  :group 'web
  :version "0.0.1"
  :prefix "garnett-")

(defcustom garnett-project-root-directory nil
  "Indicates the root directory of the project."
  :type 'directory
  :group 'garnett)

(defcustom garnett-project-publish-directory nil
  "The root directory where to publish to."
  :type 'directory
  :group 'garnett)

(defcustom garnett-image-source-dir nil
  "The base directory where to find images to publish."
  :type 'directory
  :group 'garnett)

(defcustom garnett-image-publish-dir nil
  "This should be used when `garnett-image-source-dir' is pointing to an arbitrary location
for the image sources where the published files do not have access (or relative
paths are differing). Whenever any of the content documents wants to reference something
from the `garnett-image-source-dir', they should really be using this because that should
point to the relative image directory of the published project."
  :type 'string
  :group 'garnett)

(defcustom garnett-image-db-name nil
  "Filename for the image metadata database."
  :type 'file
  :group 'garnett)

(defcustom garnett-image-db nil
  "The image metadata database. This is an alist."
  :type 'list
  :group 'garnett)

(defcustom garnett-static-dir ""
  "The base directory for static assets like css and js files."
  :type 'string
  :group 'garnett)

(defcustom garnett-socials-list nil
  "A list of plist elements describing the social links for the site."
  :type 'list
  :group 'garnett)

(defcustom garnett-preamble-dom nil
  "Dom rendered in the preamble."
  :type 'list
  :group 'garnett)

(defcustom garnett-postamble-dom nil
  "Dom rendered in the postamble."
  :type 'list
  :group 'garnett)

(defcustom garnett-html-render-function 'garnett-dom-to-html
  "Must be a function taking one argument that is a list representation of
a DOM."
  :type 'function
  :group 'garnett)

(defcustom garnett-image-gallery-class "gallery"
  "Class for wrapping the gallery view."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-gallery-container-class "gallery-img-container"
  "Container class for a single gallery image."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-gallery-image-class "gallery-img"
  "The actual gallery image class."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-gallery-image-caption-class "gallery-image-cap"
  "The actual gallery image class."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-gallery-image-tag-list-class "gallery-image-tag-list"
  "The actual gallery image class."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-gallery-image-tag-class "gallery-image-tag"
  "The actual gallery image class."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-gallery-onclick-hook "openLightbox(event)"
  "Onclick hook of the gallery item."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-lightbox-container-id "lightbox"
  "Id of the lightbox container"
  :group 'garnett
  :type 'string)

(defcustom garnett-image-lightbox-image-id "lightbox-img"
  "Id of the lightbox image."
  :group 'garnett
  :type 'string)

(defcustom garnett-image-lightbox-thumbnail-container-id "thumbnail-container"
  "Id of the thumbnail-container."
  :group 'garnett
  :type 'string)

(defcustom garnett-magick-resize-format-string "magick %S -resize 1024x1024 %S"
  "A format string for calling magick to resize publish images."
  :group 'garnett
  :type 'string)

(defcustom garnett-magick-mogrify-format-string "magick mogrify -auto-orient -strip %S"
  "A format string for calling mogrify (ImageMagick) remove EXIF data of an image."
  :group 'garnett
  :type 'string)

(defun garnett-parse-metadata-org-buffer (filename)
  "Parse the org-buffer given in FILENAME and extract its sections.

For each of the headlines in the org file given in FILENAME we use
level 1 headlines interpreted as symbols as keys in a resulting a-list.
The values of the alist will be plists with keys given by the child
headline values prefixed with a \":\" and read as a symbol. Its values
will be the contents of the sections defined by the respective headlines."
  (with-temp-buffer
    (insert-file-contents filename)
    (let ((metalist)
          (majorkey))
      (org-element-map (org-element-parse-buffer) 'headline
        (lambda (el)
          (let ((head-val (org-element-property :raw-value el)))
            (when head-val
              (cond
               ((= (org-element-property :level el) 1)
                (setf majorkey (car (read-from-string (org-element-property :raw-value el))))
                (setf (alist-get majorkey metalist) nil))
               (t
                (setf (plist-get (alist-get majorkey metalist)
                                 (car (read-from-string (concat ":" (org-element-property :raw-value el)))))
                      (substring (buffer-substring-no-properties (org-element-property :contents-begin el) (org-element-property :contents-end el)) 0 -1))))))))
      metalist)))

(defun garnett-load-db (file)
  "Try to load data from FILE."
  (garnett-with-file-exists file
    (with-temp-buffer
      (insert-file-contents file)
      (read (buffer-string)))))

(defun garnett-write-db (file var)
  "Try to write data from FILE in VAR.
Other than `garnett-load-db', VAR must not be quoted here."
  (with-temp-file file
    (insert (format "%S" var))))

(defun garnett-write-key-to-db (key val db)
  "Set KEY to VAL in database DB."
  (when (and key val)
    (setf (alist-get key db) val))
  db)

(defun garnett-read-key-from-db (key db)
  "Get KEY to from database DB."
  (alist-get key db))

(defun garnett--filter-database (db pred &optional funnel)
  "Filter database DB with predicate PRED and apply FUNNEL when provided."
  (let ((filtered-db (if (not pred)
                         db
                       (seq-filter pred db))))
    (if funnel
        (mapcar funnel filtered-db)
      filtered-db)))

;; this is a very bad name -> it claims "tags" but in reality, it's very versatile!
(cl-defun garnett-get-tag-list (meta &key (key :tags) (fun '(lambda (e) (string-split e ":"))))
  "From a META plist, extract the KEY element and format with FUN."
  (let ((tags (plist-get meta key)))
    (if tags
        (cl-remove-if 'string-empty-p (funcall fun tags))
      nil)))

(cl-defun garnett-extract-unique-tag-list (meta)
  "Extract all tags from the association list META.

Returns a set."
  (let ((tag-set))
    (cl-loop for e in meta
             for tags = (garnett-get-tag-list (cdr e))
             do
             (dolist (ta tags)
               (setf tag-set (append tag-set (list ta)))))
    (delete-dups tag-set)))

(cl-defun garnett-fetch-properties-from-directory (dir &key (pred (and directory-files-no-dot-files-regexp ".\\.org$")) (property :filetags))
  "Recursively query all files matching PRED in DIR and get PROPERTY elements.

Note: this really only makes sense for `org-mode' files, so it is probably too generic."
  (delete-dups
   (let ((r))
     (dolist (v (mapcar (lambda (n)
                           (org-publish-find-property (file-name-concat dir n) property nil))
                        (directory-files dir nil pred)))
       (setq r (append v r)))
     r)))

(defun garnett-get-path-relative-file (path file)
  "Get path to file relative on to the project root."
  (file-name-concat (format "/%s/" path) file))

(defun garnett-get-path-relative-to-current (path file)
  "DEPRECATED: this is only needed when \"root-relative file links from everywhere\"
don't work.
Get a relative path to FILE in PATH from the caller's location."
  (file-relative-name (file-name-concat path file)))

(cl-defun garnett-get-file-hash-by-content (file &optional (algo 'sha1))
  "Calculate a hash of FILE with the algorithm ALGO."
  (if (file-exists-p file)
      (car
       (read-from-string
        (secure-hash algo (with-temp-buffer
                            (insert-file-contents file)
                            (buffer-string)))))
    nil))

(defmacro garnett-with-file-exists (file &rest body)
  "Evaluate BODY when FILE exists."
  (declare (indent 1))
  `(progn
     (unless (file-exists-p ,file)
       (error "File not found: %S" ,file))
     ,@body))

(defun garnett-with-file-from-project-root (file)
  "Get full path of FILE based on `garnett-project-root-directory'."
  (file-name-concat garnett-project-root-directory file))

(defun garnett-with-file-from-publish-root (file)
  "Get full path of FILE based on `garnett-project-root-directory'."
  (file-name-concat garnett-project-publish-directory file))

(cl-defun garnett--get-export-file-name (file &key (extension ".html") relative)
  "Get the exported filename of FILE depending on the target EXTENSION.

When RELATIVE is non-nil, the directory of FILE will be preserved in the result."
  (garnett-with-file-exists file
    (let ((exp-fname (with-current-buffer (find-file-noselect file)
                       (save-excursion
                         (org-export-output-file-name extension)))))
      (if relative
          (let ((rel-path (file-name-directory file)))
            (format "%s%s" rel-path exp-fname))
        exp-fname))
    ))

(defun garnett-generate-script-list (scripts)
  "Generate a dom list given a list of javascript SCRIPTS.

Note: we have to enter the empty string in the respective script values to arrive at
\"<script src=\"somescript.js\"></script>\"
as opposed to \"<script src=\"somescript.js\" />\"."
  (when scripts
    (cl-loop for script in scripts
             collect `(script ((src . ,script)) ""))))

(defun garnett-dom-to-html (dom)
  "Transform DOM list to html markup."
  (with-temp-buffer
    (dom-print dom t)
    (buffer-string)))


;; (garnett-generate-blog-card-list
;;  '((:head "A title" :body "Some preview extraction" :foot "the author and synopsis" :link "posts/mypost.html")
;;    (:head "A second title" :body "Second extraction" :foot "same author" :link "posts/anotherpost.html")))

;; see https://emacs.stackexchange.com/questions/21713/how-to-get-property-values-from-org-file-headers
(defun garnett-fetch-org-property (file property)
  "Get to the PROPERTY of the org buffer at FILE."
  (if (file-exists-p file)
      (mapconcat 'identity
                 (mapcar (lambda (prop)
                           (org-element-property :value prop))
                         (with-current-buffer (find-file-noselect file)
                           (org-element-map
                               (org-element-parse-buffer) 'keyword
                             (lambda (el)
                               (when
                                   (string-match property (org-element-property :key el)) el))))) " ")
    ""))

(defun garnett--generate-blog-card (card)
  "CARD must be a p-list containing :link, :head, :tags, :body, and :foot keys."
  `(div ((class . "blog-card"))
        (a ((href . ,(plist-get card :link)))
           (section ((class . "blog-card-head"))
                    (h4 ((class . "blog-card-head1"))
                        ,(plist-get card :head)))
           (div ((class . "blog-tags"))
                (ul ((class . "blog-taglist"))
                    ,@(cl-loop for tag in (plist-get card :tags)
                               collect `(li ((class . ,(format "%s blog-tag" tag)))
                                            ,tag))))
           (article ((class . "blog-card-body"))
                    ,(plist-get card :body)
                    )
           (section ((class . "blog-card-foot"))
                    ,(plist-get card :foot)))))

(defun garnett-generate-blog-card-list (cards)
  `(div ((class . "blog-container"))
        ""
        ,@(cl-loop for card in cards
                   collect
                   (garnett--generate-blog-card card))))

(cl-defun garnett-generate-socials (l &key (width 64) (height 64))
  "L is a list of p-lists that will be put into a collection of divs."
  `(ul ((class . "buoso-footer-socials"))
        ,@(cl-loop for s in l
                   for icon =  (plist-get s :icon)
                   for text =  (plist-get s :text)
                   for link =  (plist-get s :link)
                   for class = (plist-get s :class)
                   collect
                   `(li ((class . ,class))
                         (a ((href . ,link)
                             (target . "_blank"))
                            (img ((src . ,icon)
                                  (height . ,(format "%S" height))
                                  (width . ,(format "%S" width))
                                  (alt . ,text))))))))

(defun garnett--image-strip-exif (img)
  "Mogrify (remove EXIF data) of IMG."
  (unless (file-exists-p img)
    (error "Can't mogrify non-existing file ~S" img))
  (message (shell-command-to-string (format garnett-magick-mogrify-format-string img))))

(defun garnett-image-image-export-resize (_plist filename pub-dir)
  "Use imagemagick to resize images for the web."
  (org-publish-attachment _plist filename pub-dir)
  (if (executable-find "magick")
      (let* ((target (expand-file-name (file-name-nondirectory filename) pub-dir))
             (cmd (format garnett-magick-resize-format-string
                          target
                          target)))
        (message (shell-command-to-string cmd))
        (garnett--image-strip-exif target))
    (message "Magick not found; images not resized.")))

(cl-defun garnett-image-html-image-wrapper (path &optional meta (path-fallback '(lambda (meta) "")))
  "Create a html snippet based on metadata META."
  (let ((title    (plist-get meta :title))
        (caption  (plist-get meta :caption))
        (tags     (garnett-get-tag-list meta)))
    `(div ((class . ,garnett-image-gallery-container-class))
          (div ((class . ,garnett-image-gallery-image-class))
               (img ((src . ,(if (file-exists-p (garnett-with-file-from-publish-root path))
                                 path
                               (progn
                                 (warn "WARN: Image wrapper failed for %S" path)
                                 (funcall path-fallback meta))))
                     ,(if title
                          (cons 'title title)
                        (cons 'title ""))
                     ,(if caption
                          (cons 'caption caption)
                        (cons 'caption "")))))
          (div ((class . ,garnett-image-gallery-image-caption-class))
               ,(if caption
                    caption
                  ""))
          (ul ((class . ,garnett-image-gallery-image-tag-list-class))
              ,@(if tags
                    (cl-loop for ta in tags
                             collect `(li ((class . ,garnett-image-gallery-image-tag-class))
                                          ,ta))
                  (list `(li ((class . ,garnett-image-gallery-image-tag-class))
                             "none")))))))

(cl-defun garnett-image-generate-image-list-dom (images db &optional scripts)
  "Generate the DOM for an image list.

IMAGES is a list of image file paths.
DB is a database (plist) mapping file hashes to metadata.

The function sorts images by rank (if available in the database),
generates HTML for each image using garnett-image-html-image-wrapper,
and includes a lightbox for viewing images in detail.  It also
includes scripts for lightbox functionality and tag filtering."
  (let ((script-dom (garnett-generate-script-list scripts)))
    `(div ()
          (div ((class . ,garnett-image-gallery-class)
                (onclick . ,garnett-image-gallery-onclick-hook))
               ,@(cl-loop for image in
                          (sort images
                                :key #'(lambda (e)
                                         (let ((meta (garnett-read-key-from-db (garnett-get-file-hash-by-content e) db)))
                                           (if meta
                                               (plist-get meta :rank)
                                             "00000")))
                                :reverse t)
                          for pub-path = (garnett-get-path-relative-file garnett-image-publish-dir (file-name-nondirectory image))
                          for hash = (garnett-get-file-hash-by-content image)
                          collect
                          (garnett-image-html-image-wrapper
                           pub-path
                           (garnett-read-key-from-db hash db)
                           (lambda (m) (garnett-get-path-relative-file garnett-static-dir "notfound.png")))))
          (div ((id . ,garnett-image-lightbox-container-id))
               (span ((id . "close-btn")
                      (onclick . "closeLightbox()"))
                     "X")
               (img ((id . "lightbox-img")
                     (src . "")
                     (alt . "lightbox image")))
               (button ((id . "prev-btn")
                        (onclick . "changeImage(-1)"))
                       "<<")
               (button ((id . "next-btn")
                        (onclick . "changeImage(1)"))
                       ">>"))
          ,@(cl-loop for script in script-dom
                     collect script))))

(cl-defun garnett--image-generate-category-card (path title link &optional meta (path-fallback '(lambda (meta) "")))
  "CARD must be a p-list containing :link, :head, :tags, :body, and :foot keys."
  `(div ((class . "image-card"))
        (a ((href . ,link))
           (img ((src . ,(if (file-exists-p (garnett-with-file-from-project-root path))
                             path
                           (funcall path-fallback meta)))
                 (class . "image-card-thumbnail")))
           (div ((class . "image-card-title"))
                ,title))))

(provide 'garnett)
;;; garnett.el ends here
