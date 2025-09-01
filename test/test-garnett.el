;;; test-garnett.el --- Everything that parses something should be tested here  -*- lexical-binding: t; -*-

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
(require 'ert)

(unless (and
         (featurep 'garnett))
  (signal 'missing-test-dependency '("One or more test features are missing.")))

(defcustom garnett-test/image-db-filename "test/test-image-metadata.org"
  "The org-file used for parsing the image metadata from.")

(defcustom garnett-test/source-root-directory (file-truename "..")
  "Where to find the sources.")

(defcustom garnett-test/test-required-db-elements '(:location :name :rank :caption)
  "Each of the image metadata entries should contain an entry for the listed keys.")

(defcustom garnett-test/known-good-image-file-name "test-img.jpg"
  "An image to be used for testing purposes only.")

(defconst garnett-test/test-image-db '((91ef0659696cc056d485ce81c4de434300892bdc :tags ":tag1:tag2:tag3:" :caption "An image 0" :title "Image 0" :rank "2024-10-11-1830" :name "image0" :location "images/image0.jpg") (eb64a894bdb1cea98875b1678f7b0c5b34213f76 :tags ":tag4:tag2:tag3:" :caption "An image 1" :title "Image 1" :rank "2021-08-30" :name "image1" :location "images/image1.jpg") (37952e564eca714550740ac682144416dcf18bf3 :tags ":tag1:tag3:" :description "some additional description" :caption "An Image 2" :title "Image 2" :rank "2024-10-11-1730" :name "image2" :location "images/image2.jpg") (a3bf943612ebb990e24b47ca632df46410c05a54 :tags ":tag8:tag4:tag3:" :description "Yet another description" :caption "An image 3" :title "Image 3" :rank "2019-10-22" :name "image3" :location "images/image3jpg"))
  "A dummy database for test purposes.")

(ert-deftest garnett-test/image-metadata-db-parsing-no-throw ()
  "Assuming the root org-file is present, parsing the image database should not fail."
  (should (listp
           (garnett-parse-metadata-org-buffer
            (file-name-concat garnett-test/source-root-directory garnett-test/image-db-filename)))))

(ert-deftest garnett-test/image-metadata-db-entries-delcare-required-elements ()
  "The parsed database contains for each entry an element from the list of required elements `garnett-test/test-required-db-elements'."
  (let ((db
         (garnett-parse-metadata-org-buffer
          (file-name-concat garnett-test/source-root-directory garnett-test/image-db-filename))))
    (should (listp db))
    (dolist (el db)
      (dolist (key garnett-test/test-required-db-elements)
        (should (stringp (plist-get (cdr el) key)))))))

(ert-deftest garnett-test/get-path-relative-file ()
  "With correctly set base directories, we can fetch a known file."
  (should (garnett-get-path-relative-file garnett-static-dir garnett-test/known-good-image-file-name)))

(ert-deftest garnett-test/file-hash-indepent-of-filename ()
  "Irrespective of the filename, the content based hash should give the same hash value when the contents were not changed."
  (let* ((orig-file (garnett-with-file-from-project-root
                                      (garnett-get-path-relative-file "test" garnett-test/known-good-image-file-name)))
         (tmp-file (file-name-concat
                    (file-truename (file-name-directory orig-file))
                    "tmp.jpg"))
         (orig-hash (garnett-get-file-hash-by-content orig-file))
         (tmp-hash) ;; filled in body
         )
    (should orig-hash)
    (unwind-protect
        (progn
          (rename-file orig-file tmp-file)
          (setf tmp-hash (garnett-get-file-hash-by-content tmp-file)))
      (rename-file tmp-file orig-file))
    (should tmp-hash)
    (should (eq orig-hash tmp-hash))))

(ert-deftest garnett-test/with-file-exists ()
  "`garnett-with-file-exists' throws an error when the file does not exist"
  (should-error (garnett-with-file-exists (file-name-concat "some-nonesense" garnett-test/known-good-image-file-name) t))
  (should (garnett-with-file-exists (garnett-with-file-from-project-root
                                     (garnett-get-path-relative-file "test" garnett-test/known-good-image-file-name)) t)))

(ert-deftest garnett-test/get-tag-list-correct-output ()
  "Tag extraction works as expected."
  (let ((default-tags '((:tags ":tag1:tag2:tag3:") ("tag1" "tag2" "tag3")))
        (custom-key '((:my-tag ":tag1:tag2:tag3:") ("tag1" "tag2" "tag3")))
        (custom-separator '((:tags "tag1;tag2;tag3") ("tag1" "tag2" "tag3")))
        (custom-key-separator '((:my-tags "tag1;tag2;tag3") ("tag1" "tag2" "tag3")))
        (tags-w-space '((:tags ":tag 1:tag 2:tag 3:") ("tag 1" "tag 2" "tag 3"))))
    (should (equal (cadr default-tags) (garnett-get-tag-list (car default-tags))))
    (should-not (equal (cadr custom-key) (garnett-get-tag-list (car custom-key))))
    (should (equal (cadr custom-key) (garnett-get-tag-list (car custom-key) :key ':my-tag)))
    (should-not (equal (cadr custom-separator) (garnett-get-tag-list (car custom-separator))))
    (should (equal
             (cadr custom-separator)
             (garnett-get-tag-list (car custom-separator) :fun '(lambda (n) (string-split n ";")))))
    (should-not (equal
                 (cadr custom-key-separator)
                 (garnett-get-tag-list (car custom-key-separator) :fun '(lambda (n) (string-split n ";")))))
    (should (equal
             (cadr custom-key-separator)
             (garnett-get-tag-list
              (car custom-key-separator) :key ':my-tags :fun '(lambda (n) (string-split n ";")))))
    (should (equal
             (cadr tags-w-space)
             (garnett-get-tag-list
              (car tags-w-space))))))

(ert-deftest garnett-test/extract-unique-tag-list-from-db-mock ()
  "Given a database with duplicate tag entries, a set of tags is extracted."
  (let ((fetched-tags (garnett-extract-unique-tag-list garnett-test/test-image-db))
        (expected-tags '("tag1" "tag2" "tag3" "tag4" "tag8")))
    (should fetched-tags)
    (should (equal fetched-tags expected-tags))))

(ert-deftest garnett-test/fetch-properties-from-directory ()
  (ert-skip "Skipping as there is currently no content in the pages directory that is identified as an org-file.")
  "Fetching filetags from a file-list should work as expected.
Note: this will be eventually flaky as it makes use of volatile files for testing."
  (let ((root (file-name-concat garnett-test/source-root-directory "content/pages/posts")))
    (should (garnett-fetch-properties-from-directory root))
    (should-not (garnett-fetch-properties-from-directory root :pred ".\\.noexist$"))
    (should-not (garnett-fetch-properties-from-directory root :property :non-existent-property))))

(ert-deftest garnett-test/image-wrap-gives-expected-html ()
  "Wrapping an element in the image database give an expected html string."
  (let ((generated-html-default
         (garnett-image-html-image-wrapper "" (garnett-read-key-from-db (caar garnett-test/test-image-db) garnett-test/test-image-db)))
        (generated-html-fallback-exising-file ;; note (file-exists-p "") -> t !
         (garnett-image-html-image-wrapper "" (garnett-read-key-from-db (caar garnett-test/test-image-db) garnett-test/test-image-db) '(lambda (m) "notfound.png")))
        (generated-html-fallback-non-exising-file
         (garnett-image-html-image-wrapper "notthere.jpg" (garnett-read-key-from-db (caar garnett-test/test-image-db) garnett-test/test-image-db) '(lambda (m) "notfound.png")))
        (result-template "<div class=\"gallery-img-container\">
  <div class=\"gallery-img\">
    <img src=%S title=\"Image 0\" caption=\"An image 0\" />
  </div>
  <div class=\"gallery-image-cap\">An image 0</div>
  <ul class=\"gallery-image-tag-list\">
    <li class=\"gallery-image-tag\">tag1</li>
    <li class=\"gallery-image-tag\">tag2</li>
    <li class=\"gallery-image-tag\">tag3</li>
  </ul>
</div>"))
    (should (string= (garnett-dom-to-html generated-html-default)
                     (format result-template "")))
    (should (string= (garnett-dom-to-html generated-html-fallback-exising-file)
                     (format result-template "")))
    (should (string= (garnett-dom-to-html generated-html-fallback-non-exising-file)
                     (format result-template "notfound.png")))))

(ert-deftest garnett-test/generate-script-list ()
  "Given a list of script files, a dom list including them is generated."
  (should (equal
           '((script ((src . "a-script.js")) "") (script ((src . "b-script.js")) ""))
           (garnett-generate-script-list
            (list
             "a-script.js"
             "b-script.js")))))

(provide 'test-garnett)
;;; test-garnett.el ends here
