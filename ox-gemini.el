;;; ox-gemini.el --- Output gemini formatted documents from org-mode  -*- lexical-binding: t; -*-
 
;; Author: Justin Abrahms <justin@abrah.ms>
;; URL: https://git.sr.ht/~abrahms/ox-gemini
;; Keywords: lisp gemini
;; Package-Requires: ((emacs "28.1") (org "9.7"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; There's a web-alternative that's similar to the gopher protocol
;; named 'gemini'.  You can find more about it at
;; https://gemini.circumlunar.space/ This package serves as an
;; org-mode export backend in order to build those types of
;; document-oriented sites.
 
;; This is a fork of ox-gemini (20240221.2127, revision 50818de823b7).
 
;; How the output is laid out:
;; - Gemtext reads every line on its own, so a paragraph, a list item
;;   and each line of a quote is exported as one line.
;; - The output is UTF-8.  Entities, special strings (-- --- ...) and
;;   the box-drawing characters of tables are not reduced to ASCII.
;; - Every section and heading is followed by one blank line.
;; - A link is a line of its own, so it is listed in exactly one place:
;;   as a link line where a list item or footnote is only that link;
;;   under the heading for a link in a headline title; after the text
;;   of its section for any other link; after the footnote for a link
;;   in a footnote.  Each target is listed once in each place.
 
;; Changes in this fork:
;; - Brackets are not used to highlight links.
;; - id: links resolve to the file that holds the id, with the path
;;   that Org gives, relative to the exported file, and .org becomes
;;   .gmi.  An unresolvable id
;;   follows `org-export-with-broken-links' (stop, ignore or mark; per
;;   file with "#+OPTIONS: broken-links:mark").  With ignore, the link
;;   is left out of the text, so a list item that held nothing else
;;   is left as an empty bullet.
;; - file: links to files inside the base directory are made relative
;;   to it, as ox-html does, and .org becomes .gmi; the file: prefix is
;;   dropped, and search options (::) are ignored.
;; - A list item that is only a link becomes a Gemtext link line.  It
;;   is never added to the link list at the end of the section.  If
;;   the same link also appears in running text, it is listed once
;;   more at the end of the section.
;; - Footnotes are a "Footnotes" heading (translated into the language
;;   of the document) with one line for each footnote, followed by the
;;   link lines of its links.  A footnote that is only a link becomes
;;   a link line labelled with its number.
;; - No trailing space after inline code or inside paragraphs, and
;;   verbatim text is exported as inline code too.
;; - Preformatted blocks (source, example, fixed-width, verse and
;;   table) get the caption or name as alt text; source blocks also the
;;   language.  A verse block is preformatted, to keep its line breaks
;;   and indentation.
;; - A heading deeper than level three is a level three heading.
;; - cl-lib is no longer required, as nothing in this file uses it.
 
;; The following artifacts are due to Gemtext format limitations:
;; - No nested lists, so sublists are flattened.
;; - No numbered lists, so numbered items are exported as bullets.
;; - No anchors, so links to headings, targets, code lines and ids of
;;   headings in the same document are exported as plain text.
;; - No escape for fences, so a line starting with ``` inside a source,
;;   example or fixed-width block ends the preformatted block early.
;;   Likewise a paragraph that starts with #, *, >, => or ``` is read
;;   as that Gemtext construct.
 
;; Known gaps of this fork:
;; - The TODO keyword, priority and tags of a headline are not
;;   exported.
;; - The title of the document and top-level headings are both level
;;   one headings.
;; - An inline footnote that is only a link is exported as text
;;   followed by a link line, not as a link line.
;; - Like ox-html, links are relative to the base directory of the
;;   project, so a link between files in different directories is
;;   wrong.  A link to the file-level id of the exported file itself
;;   is a link to that file.
;; - A date is followed by two spaces, because Org adds the blank that
;;   `org-timestamp-translate' already put after it.
;; - Org 9.7 sees one blank line after every fixed-width block, even
;;   when the source has none.  Org 10 does not.
;; - A section titled "Footnotes" (`org-footnote-section') is not
;;   exported, as in ox-html.

;;; Code:
 
(require 'ox)
(require 'ox-publish)
(require 'ox-ascii)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(org-export-define-derived-backend 'gemini 'ascii
  :menu-entry
  '(?g "Export to Gemini"
       ((?b "To buffer" org-gemini-export-to-buffer)
        (?f "To file" org-gemini-export-to-file)))
  ;; Gemtext is UTF-8: entities and table rules must not degrade to ASCII.
  ;; One blank line, not ox-ascii's two, follows every section and heading.
  :options-alist '((:ascii-charset nil nil 'utf-8)
                   (:ascii-headline-spacing nil nil '(1 . 1)))
  :translate-alist '((code . org-gemini-code)
                     (example-block . org-gemini-pre-formatted-block)
                     (export-block . org-gemini-export-block)
                     (fixed-width . org-gemini-pre-formatted-block)
                     (headline . org-gemini-headline)
                     (inner-template . org-gemini-inner-template)
                     (item . org-gemini-item)
                     (link . org-gemini-link)
                     (paragraph . org-gemini-paragraph)
                     (quote-block . org-gemini-quote-block)
                     (section . org-gemini-section)
                     (src-block . org-gemini-pre-formatted-block)
                     (table . org-gemini-table)
                     (template . org-gemini-template)
                     (verbatim . org-gemini-code)
                     (verse-block . org-gemini-verse-block)))

(defun org-gemini--line (text)
  "Return TEXT as one Gemtext line.
Surrounding white space is dropped and line breaks become spaces, since
Gemtext reads every line on its own."
  (string-replace "\n" " " (string-trim (or text ""))))
 
(defun org-gemini--heading (level text)
  "Return a Gemtext heading of LEVEL (at most 3) for TEXT."
  (format "%s %s" (make-string (min level 3) ?#) (org-gemini--line text)))
 
(defun org-gemini--fence (alt text)
  "Return TEXT as a preformatted block with alt text ALT."
  (format "```%s\n%s```" alt (org-element-normalize-string text)))

(defun org-gemini-paragraph (_paragraph contents _info)
  "Transcode a paragraph with text CONTENTS: one line."
  (org-gemini--line contents))
 
(defun org-gemini-quote-block (_quote contents _info)
  "Transcode a quote block with text CONTENTS."
  (replace-regexp-in-string
   "[ \t]+$" "" (replace-regexp-in-string "^" "> " (string-trim-right contents))))
 
(defun org-gemini-code (code _contents _info)
  "Transcode a CODE or verbatim object to inline Gemtext code."
  (format "`%s`" (org-gemini--line (org-element-property :value code))))

(defun org-gemini--alt-text (element info)
  "Return the alt text for ELEMENT: its language, then caption or name.
INFO is a plist."
  (let ((caption (org-export-get-caption element)))
    (string-join (delq nil (list (org-element-property :language element)
                                 (if caption
                                     (org-export-data caption info)
                                   (org-element-property :name element))))
                 " ")))
 
(defun org-gemini-pre-formatted-block (element _contents info)
  "Transcode a source, example or fixed-width ELEMENT to a fenced block.
INFO is a plist."
  (org-gemini--fence (org-gemini--alt-text element info)
                     (if (org-element-type-p element 'fixed-width)
                         (org-remove-indentation
                          (org-element-property :value element))
                       (org-export-format-code-default element info))))

(defun org-gemini-table (table contents info)
  "Transcode TABLE with row CONTENTS to a fenced block.
The caption is the alt text, so it is left out of the table.  INFO is a
plist."
  (org-gemini--fence
   (org-gemini--alt-text table info)
   (org-ascii-table (org-element-put-property (org-element-copy table)
                                              :caption nil)
                    contents info)))
 
(defun org-gemini-verse-block (_verse contents _info)
  "Transcode a verse block with text CONTENTS to a fenced block.
Its line breaks and indentation are what matters."
  (org-gemini--fence "" contents))
 
(defun org-gemini-export-block (export-block _contents _info)
  "Transcode EXPORT-BLOCK: only GEMINI, GMI and GEMTEXT blocks are kept."
  (when (member (org-element-property :type export-block)
                '("GEMINI" "GMI" "GEMTEXT"))
    (org-remove-indentation (org-element-property :value export-block))))

(defun org-gemini--link-target (link info)
  "Return the Gemtext target of LINK, or nil when it has none.
Links to headings, custom ids, radio targets and code lines, and ids of
headings in the exported file, point inside the document: Gemtext has no
anchors.  Ids that cannot be resolved point nowhere.  The path of an id
is the one Org resolves, relative to the exported file, and a file in
the base directory is made relative to it, as ox-html does; .org becomes
.gmi.  Any other link keeps its raw form.  INFO is a plist."
  (pcase (org-element-property :type link)
    ((or "fuzzy" "custom-id" "radio" "coderef") nil)
    ((and (or "id" "file") type)
     (when-let* ((file (if (equal type "id")
                           (condition-case nil
                               (org-export-resolve-id-link link info)
                             (org-link-broken nil))
                         (org-publish-file-relative-name
                          (org-element-property :path link) info))))
       (and (stringp file)
            (replace-regexp-in-string "\\.org\\'" ".gmi" file))))
    (_ (org-element-property :raw-link link))))

(defun org-gemini--link-line (link info &optional label)
  "Return the Gemtext link line for LINK, ending in a newline.
LABEL, if non-nil, is put in front of the link text.  INFO is a plist."
  (format "=> %s\t%s%s\n"
          (url-encode-url (org-gemini--link-target link info))
          (or label "")
          (org-gemini--line
           (org-export-data (or (org-element-contents link)
                                (org-element-property :raw-link link))
                            info))))

(defun org-gemini--sole-link (children info)
  "Return the one link that is all of CHILDREN, or nil.
CHILDREN are the elements of a list item or footnote: a paragraph with
nothing but that link, plus sublists.  Only a link with a target
counts.  INFO is a plist."
  (let* ((paragraph (car children))
         (parts (and (org-element-type-p paragraph 'paragraph)
                     (seq-remove (lambda (part)
                                   (and (stringp part) (string-blank-p part)))
                                 (org-element-contents paragraph)))))
    (when (and (org-element-type-p (car parts) 'link)
               (null (cdr parts))
               (seq-every-p (lambda (e) (org-element-type-p e 'plain-list))
                            (cdr children))
               (org-gemini--link-target (car parts) info))
      (car parts))))
 
(defun org-gemini--item-link (item info)
  "Return the link that is all of list ITEM's text, or nil.
ITEM may be nil.  An item with a checkbox or a tag is left alone, so
that the marker is not lost.  INFO is a plist."
  (and (not (org-element-property :checkbox item))
       (not (org-element-property :tag item))
       (org-gemini--sole-link (org-element-contents item) info)))

(defun org-gemini--link-notes (tree info &optional footnotes)
  "Return the link lines for the links in TREE, or the empty string.
Each target is listed once.  Links that are a whole list item (see
`org-gemini--sole-link') are not listed, and neither are links in
footnotes, unless FOOTNOTES is non-nil.  INFO is a plist."
  (let ((seen (make-hash-table :test #'equal)))
    (string-join
     (org-element-map tree 'link
       (lambda (link)
         (when-let* ((target (org-gemini--link-target link info)))
           (unless (or (gethash target seen)
                       (eq link (org-gemini--item-link
                                 (org-element-lineage link '(item))
                                 info))
                       (and (not footnotes)
                            (org-element-lineage
                             link '(footnote-definition footnote-reference))))
             (puthash target t seen)
             (org-gemini--link-line link info))))
       info))))

(defun org-gemini-link (link desc info)
  "Transcode LINK, with description DESC, to Gemtext: its text only.
The target is listed as a link line by `org-gemini-section',
`org-gemini-headline', `org-gemini--footnotes' or `org-gemini-item'.
INFO is a plist."
  (when (and (equal (org-element-property :type link) "id")
             (not (org-gemini--link-target link info)))
    ;; Raise the error for an id that cannot be resolved.
    (org-export-resolve-id-link link info))
  (or (org-string-nw-p desc) (org-element-property :raw-link link)))
 
(defun org-gemini-item (item contents info)
  "Transcode a list ITEM with text CONTENTS: a bullet, or a link line.
INFO is a plist."
  (if-let* ((link (org-gemini--item-link item info)))
      (concat (org-gemini--link-line link info)
              (org-export-data (cdr (org-element-contents item)) info))
    (concat "* "
            (pcase (org-element-property :checkbox item)
              (`on "[X] ") (`trans "[-] ") (`off "[ ] "))
            (when-let* ((tag (org-element-property :tag item)))
              (format "%s :: " (org-export-data tag info)))
            contents)))

(defun org-gemini-headline (headline contents info)
  "Transcode HEADLINE with its CONTENTS: heading, links of its title, body.
INFO is a plist."
  (unless (org-element-property :footnote-section-p headline)
    (let* ((title (org-element-property :title headline))
           (notes (org-gemini--link-notes title info)))
      (concat (org-gemini--heading (org-element-property :level headline)
                                   (org-export-data title info))
              "\n\n"
              (unless (string-empty-p notes) (concat notes "\n"))
              contents))))
 
(defun org-gemini-section (section contents info)
  "Transcode SECTION with text CONTENTS, followed by its link lines.
INFO is a plist."
  (let ((notes (org-gemini--link-notes section info)))
    (if (string-empty-p notes)
        contents
      (concat (string-trim-right contents) "\n\n" notes))))

(defun org-gemini--footnotes (info)
  "Return the footnote block, or nil without footnotes.
A footnote that is only a link is a link line labelled with its number,
like a list item that is only a link.  Any other footnote is one line,
followed by the link lines of its links.  INFO is a plist."
  (when-let* ((definitions (org-export-collect-footnote-definitions info)))
    (concat
     "\n"
     (org-gemini--heading 2 (org-export-translate "Footnotes" :utf-8 info))
     "\n\n"
     (mapconcat
      (lambda (definition)
        (pcase-let ((`(,number ,_ ,body) definition))
          (let ((label (format "[%s] " number)))
            (if-let* ((link (org-gemini--sole-link body info)))
                (concat (org-gemini--link-line link info label)
                        (org-export-data (cdr body) info))
              (concat label (org-gemini--line (org-export-data body info)) "\n"
                      (org-gemini--link-notes body info t))))))
      definitions "\n"))))
 
(defun org-gemini-inner-template (contents info)
  "Return CONTENTS followed by the footnotes.  INFO is a plist."
  (concat contents (org-gemini--footnotes info)))

(defun org-gemini-template (contents info)
  "Return the document: title heading, then CONTENTS.  INFO is a plist."
  (let ((title (and (plist-get info :with-title)
                    (org-export-data (plist-get info :title) info))))
    (concat (when (org-string-nw-p title)
              (concat (org-gemini--heading 1 title) "\n\n"))
            contents)))

(defun org-gemini-export-to-buffer
    (&optional async subtreep visible-only body-only ext-plist)
  "Export to a Gemtext buffer.
See `org-export-to-buffer' for ASYNC, SUBTREEP, VISIBLE-ONLY, BODY-ONLY
and EXT-PLIST."
  (interactive)
  (org-export-to-buffer 'gemini "*Org Gemini Export*"
    async subtreep visible-only body-only ext-plist #'text-mode))
 
(defun org-gemini-export-to-file
    (&optional async subtreep visible-only body-only ext-plist)
  "Export to a Gemtext file.
See `org-export-to-file' for ASYNC, SUBTREEP, VISIBLE-ONLY, BODY-ONLY
and EXT-PLIST."
  (interactive)
  (org-export-to-file 'gemini (org-export-output-file-name ".gmi" subtreep)
    async subtreep visible-only body-only ext-plist))
 
(defun org-gemini-publish-to-gemini (plist filename pub-dir)
  "Publish the Org file FILENAME to Gemtext in PUB-DIR.
PLIST is the property list of the project.  Return the output file name."
  (org-publish-org-to 'gemini filename ".gmi" plist pub-dir))

(provide 'ox-gemini)
;;; ox-gemini.el ends here
