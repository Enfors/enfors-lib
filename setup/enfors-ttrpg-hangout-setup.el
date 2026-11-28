;;; enfors-ttrpg-hangout-setup.el --- code for updating ttrpg-hangout.com
;; -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'org)
(require 'org-roam)
(require 'json)
(require 'seq) ;; For seq-filter

(defun ttrpg-hangout-get-articles ()
  "Return a list of all articles marked for publication."
  (interactive)
  (let* ((all-nodes (org-roam-node-list))
         (publish-nodes (seq-filter (lambda (node)
                                      (member "publish-ttrpg-hangout"
                                              (org-roam-node-tags node)))
                                    all-nodes))
         (articles
          (mapcar (lambda (node)
                    (let* ((id    (org-roam-node-id         node))
                           (title (org-roam-node-title      node))
                           (tags  (org-roam-node-tags       node))
                           (props (org-roam-node-properties node))

                           ;; Get basename of filename
                           (file-name
                            (concat
                             (replace-regexp-in-string
                              "^[0-9]+-" ""
                              (file-name-sans-extension
                               (file-name-nondirectory
                                (org-roam-node-file node))))
                            ".html"))

                           ;; Get custom properties
                           (summary      (cdr (assoc "SUMMARY" props)))
                           (author       (or (cdr (assoc "AUTHOR" props))
                                             "Christer Enfors"))
                           (publish-date (cdr (assoc "PUBLISH-DATE" props)))
                           (update-date  (or (cdr (assoc "UPDATE-DATE" props))
                                             publish-date)))
                      `(,file-name . ((id           . ,id)
                                      (file-name    . ,file-name)
                                      (title        . ,title)
                                      (summary      . ,(or summary ""))
                                      (author       . ,author)
                                      (publish-date . ,(or publish-date nil))
                                      (update-date  . ,(or update-date nil))
                                      (tags         . ,tags)))))
                  publish-nodes)))
    articles))

(defun ttrpg-hangout-get-real-articles ()
  "Return a list of all non-meta articles marked for publication."
  (seq-filter (lambda (article)
                (> (length (alist-get 'publish-date article)) 0))
              (ttrpg-hangout-get-articles)))
(defun ttrpg-hangout-sort-articles (articles)
  "Sort the alist of ARTICLES by publish-date, newest first."
  (seq-sort (lambda (a b)
              (string> (alist-get 'publish-date a)
                       (alist-get 'publish-date b)))
            articles))
(defun ttrpg-hangout-sort-articles-update (articles)
  "Sort the alist of ARTICLES by update-date, newest first."
  (seq-sort (lambda (a b)
              (string> (alist-get 'update-date a)
                       (alist-get 'update-date b)))
            articles))

(defun ttrpg-hangout-make-recent-html (articles &optional limit)
  "Generate an HTML snippet of the most recent ARTICLES. LIMIT defaults to 10."
  (let* ((max (or limit 10))
         (sorted (seq-filter (lambda (article)
                               (> (length (alist-get 'publish-date article)) 0))
                             (ttrpg-hangout-sort-articles articles)))
         (recent (seq-take sorted max)))
    (with-temp-file "~/devel/RoamNotes/TTRPG-Hangout/recent.html"
      (dolist (article recent)
        (let* ((title        (alist-get 'title        article))
               (file-name    (alist-get 'file-name    article))
               (publish-date (alist-get 'publish-date article)))
          (insert (format "<li><a href=\"%s\">%s</a> (%s)</li>\n"
                            file-name title publish-date)))))
    (insert (format "Successfully put %d articles in recent.html.\n"
                    (length recent)))))

(defun ttrpg-hangout-read-file (file-path)
  "Return the contents of FILE-PATH as a string."
  (with-temp-buffer
    (insert-file-contents file-path)
    (buffer-string)))

(defun ttrpg-hangout-make-atom-feed (atom-file-name articles)
  "Generate atom file called ATOM-FILE-NAME from ARTICLES."
  (with-temp-file atom-file-name
    (let ((now (format-time-string "%Y-%m-%dT%H:%M:%SZ" (current-time) t)))
      (insert (format "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<feed xmlns=\"http://www.w3.org/2005/Atom\">
  <title>TTRPG-Hangout</title>
  <link href=\"https://ttrpg-hangout.com/atom.xml\" rel=\"self\"/>
  <link href=\"https://ttrpg-hangout.com/\"/>
  <icon>https://ttrpg-hangout.com/images/feed-icon.png</icon>
  <logo>https://ttrpg-hangout.com/images/feed-logo.png</logo>
  <id>https://ttrpg-hangout.com/</id>
  <updated>%s</updated>
  <author>
    <name>Christer Enfors</name>
  </author>\n\n" now)))
    (dolist (article articles)
      (when (alist-get 'publish-date article)
        (let* ((title        (alist-get 'title        article))
               (file-name    (alist-get 'file-name    article))
               (html         (ttrpg-hangout-read-file
                              (format "~/devel/RoamNotes/TTRPG-Hangout/%s"
                                      file-name)))
               (publish-date (alist-get 'publish-date article))
               (update-date  (alist-get 'update-date  article)))
          (setq html
                (replace-regexp-in-string "<img src=\"/"
                                          "<img src=\"https://ttrpg-hangout.com/"
                                          html))
          (insert (format "  <entry>
    <title>%s</title>
    <link href=\"https://ttrpg-hangout.com/%s\"/>
    <id>https://ttrpg-hangout.com/%s</id>
    <published>%s</published>
    <updated>%s</updated>
    <summary>Summary not available.</summary>
    <content type=\"html\"><![CDATA[
      %s
    ]]></content>
  </entry>\n" title file-name file-name publish-date update-date html)))))
    (insert "</feed>\n"))
  (insert (format "Successfully put %d articles in atom.xml.\n"
                  (length articles))))

(defun ttrpg-hangout-get-article-by-title (target-title)
  "Return the metadata alist for the article matching TARGET-TITLE."
  (seq-find (lambda (article)
              (string= (alist-get 'title article) target-title))
            (ttrpg-hangout-get-articles)))

(defun ttrpg-hangout-articles-checklist ()
  "Insert a checklist of all published article titles at point."
  (interactive)
  (let ((articles (ttrpg-hangout-get-articles)))
    (dolist (article articles)
      (insert (format "1. [ ] %s\n" (alist-get 'title article)))))
  (message "recent.html successfully updated."))

(defun ttrpg-hangout-make-manifest (articles)
  "Write meta-data of ARTICLES in manifest.json."
  (let ((json-encoding-pretty-print t))
    (with-temp-file "~/devel/RoamNotes/TTRPG-Hangout/manifest.json"
      (insert (json-encode articles)))
    
    (insert (format "Successfully exported %d articles to manifest.json.\n"
                    (length articles)))))

;;; Shadow of Malcor podcast functions:
(require 'ox-html)
(require 'xml)

(defun ttrpg-hangout-podcast-rfc2822-date (date-str)
  "Convert DATE-STR to an English RFC 2822 UTC date string.
DATE-STR should be formatted as YYYY-MM-DD or YYYY-MM-DD HH:MM."
  (let* ((parsed (parse-time-string date-str))
         (sec  (or (nth 0 parsed) 0))
         (min  (or (nth 1 parsed) 0))
         ;; Default to 12:00 UTC if no time is given
         (hour (or (nth 2 parsed) 12))
         (day  (nth 3 parsed))
         (mon  (nth 4 parsed))
         (year (nth 5 parsed))
         (time (encode-time (list sec min hour day mon year nil -1 0)))
         (system-time-locale "C"))
    (format-time-string "%a, %d %b %Y %H:%M:%S +0000" time t)))

(defun ttrpg-hangout-podcast-mp3-duration (mp3-path)
  "Return duration of MP3-PATH in whole seconds as a string."
  (when (executable-find "ffprobe")
    (let* ((cmd (concat
                 "ffprobe -v error -show_entries format=duration "
                 "-of default=noprint_wrappers=1:nokey=1 "
                 (shell-quote-argument mp3-path)))
           (raw (string-trim (shell-command-to-string cmd)))
           (secs (string-to-number raw)))
      (when (> secs 0)
        (number-to-string (round secs))))))

(defun ttrpg-hangout-podcast-extract-body ()
  "Extract current heading's body as HTML, stripping export blocks."
  (save-excursion
    (org-end-of-meta-data t)
    (let* ((beg (point))
           (end (save-excursion (org-end-of-subtree t t) (point)))
           (raw (buffer-substring-no-properties beg end))
           (case-fold-search t)
           (export-re (concat
                       "^[ \t]*#\\+begin_export\\(?:.\\|\n\\)*?"
                       "#\\+end_export[ \t]*\n?"))
           (clean (string-trim
                   (replace-regexp-in-string export-re "" raw))))
      (if (string-empty-p clean)
          ""
        (org-export-string-as clean 'html t)))))

(defun ttrpg-hangout-podcast-parse-episode ()
  "Return an alist for the episode at point, or nil if no MP3."
  (let ((mp3 (org-entry-get nil "MP3")))
    (when mp3
      `((title        . ,(org-get-heading t t t t))
        (id           . ,(org-entry-get nil "ID"))
        (mp3          . ,mp3)
        (pubdate      . ,(org-entry-get nil "PUBDATE"))
        (episode      . ,(org-entry-get nil "EPISODE"))
        (season       . ,(org-entry-get nil "SEASON"))
        (episode-type . ,(org-entry-get nil "EPISODE_TYPE"))
        (html         . ,(ttrpg-hangout-podcast-extract-body))))))

(defun ttrpg-hangout-get-podcast-data (node-title)
  "Read channel metadata and DONE episodes from Org-roam NODE-TITLE."
  (let* ((node (org-roam-node-from-title-or-alias node-title))
         (file (and node (org-roam-node-file node))))
    (unless (and file (file-exists-p file))
      (error "Could not find Org-roam node: %s" node-title))
    (with-temp-buffer
      (insert-file-contents file)
      (org-mode)
      (let* ((kw (org-collect-keywords
                  '("TITLE" "PODCAST_SUBTITLE" "PODCAST_AUTHOR"
                    "PODCAST_EMAIL" "PODCAST_LANGUAGE"
                    "PODCAST_CATEGORY" "PODCAST_SUBCATEGORY"
                    "PODCAST_EXPLICIT" "PODCAST_IMAGE" "PODCAST_LINK"
                    "PODCAST_FEED_URL" "PODCAST_MEDIA_BASE"
                    "PODCAST_LOCAL_DIR")))
             (get-kw (lambda (k) (cadr (assoc k kw))))
             (local-dir (expand-file-name
                         (funcall get-kw "PODCAST_LOCAL_DIR")))
             (channel
              `((title       . ,(funcall get-kw "TITLE"))
                (subtitle    . ,(or (funcall get-kw "PODCAST_SUBTITLE")
                                    ""))
                (author      . ,(funcall get-kw "PODCAST_AUTHOR"))
                (email       . ,(funcall get-kw "PODCAST_EMAIL"))
                (language    . ,(or (funcall get-kw "PODCAST_LANGUAGE")
                                    "en"))
                (category    . ,(funcall get-kw "PODCAST_CATEGORY"))
                (subcategory . ,(funcall get-kw "PODCAST_SUBCATEGORY"))
                (explicit    . ,(or (funcall get-kw "PODCAST_EXPLICIT")
                                    "false"))
                (image       . ,(funcall get-kw "PODCAST_IMAGE"))
                (link        . ,(funcall get-kw "PODCAST_LINK"))
                (feed-url    . ,(funcall get-kw "PODCAST_FEED_URL"))
                (media-base  . ,(funcall get-kw "PODCAST_MEDIA_BASE"))
                (local-dir   . ,local-dir)))
             (episodes
              (delq nil
                    (org-map-entries
                     #'ttrpg-hangout-podcast-parse-episode
                     "/DONE"))))
        ;; Sort newest first, keeping ALL episodes
        (setq episodes
              (seq-sort (lambda (a b)
                          (string> (alist-get 'pubdate a)
                                   (alist-get 'pubdate b)))
                        episodes))
        `((channel . ,channel)
          (episodes . ,episodes))))))

(defun ttrpg-hangout-make-podcast-rss (rss-file-name node-title)
  "Generate podcast RSS file RSS-FILE-NAME from Org-roam NODE-TITLE."
  (let* ((data       (ttrpg-hangout-get-podcast-data node-title))
         (ch         (alist-get 'channel data))
         (episodes   (alist-get 'episodes data))
         (local-dir  (alist-get 'local-dir ch))
         (media-base (alist-get 'media-base ch))
         (log-buf    (current-buffer))
         (written    0)
         (rss-dir    (file-name-directory
                      (expand-file-name rss-file-name))))
    (make-directory rss-dir t)
    (with-temp-file rss-file-name
      (insert
       (format "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<rss version=\"2.0\"
     xmlns:itunes=\"http://www.itunes.com/dtds/podcast-1.0.dtd\"
     xmlns:atom=\"http://www.w3.org/2005/Atom\">
  <channel>
    <title>%s</title>
    <link>%s</link>
    <atom:link href=\"%s\" rel=\"self\" type=\"application/rss+xml\"/>
    <language>%s</language>
    <description>%s</description>
    <itunes:author>%s</itunes:author>
    <itunes:explicit>%s</itunes:explicit>
    <itunes:type>serial</itunes:type>
    <itunes:image href=\"%s\"/>
    <itunes:owner>
      <itunes:name>%s</itunes:name>
      <itunes:email>%s</itunes:email>
    </itunes:owner>\n"
               (xml-escape-string (alist-get 'title ch))
               (xml-escape-string (alist-get 'link ch))
               (xml-escape-string (alist-get 'feed-url ch))
               (xml-escape-string (alist-get 'language ch))
               (xml-escape-string (alist-get 'subtitle ch))
               (xml-escape-string (alist-get 'author ch))
               (xml-escape-string (alist-get 'explicit ch))
               (xml-escape-string (alist-get 'image ch))
               (xml-escape-string (alist-get 'author ch))
               (xml-escape-string (alist-get 'email ch))))
      ;; Category (with optional nested subcategory)
      (if (alist-get 'subcategory ch)
          (insert
           (format "    <itunes:category text=\"%s\">
      <itunes:category text=\"%s\"/>
    </itunes:category>\n\n"
                   (xml-escape-string (alist-get 'category ch))
                   (xml-escape-string (alist-get 'subcategory ch))))
        (insert
         (format "    <itunes:category text=\"%s\"/>\n\n"
                 (xml-escape-string (alist-get 'category ch)))))
      ;; Episodes
      (dolist (ep episodes)
        (let* ((mp3-file (alist-get 'mp3 ep))
               (mp3-path (expand-file-name mp3-file local-dir)))
          (if (not (file-exists-p mp3-path))
              (with-current-buffer log-buf
                (insert
                 (format "WARNING: Skipping '%s' — missing MP3: %s\n"
                         (alist-get 'title ep) mp3-path)))
            (let* ((attrs    (file-attributes mp3-path))
                   (size     (file-attribute-size attrs))
                   (duration (ttrpg-hangout-podcast-mp3-duration
                              mp3-path))
                   (mp3-url  (concat media-base mp3-file))
                   (pubdate  (ttrpg-hangout-podcast-rfc2822-date
                              (alist-get 'pubdate ep)))
                   (season   (alist-get 'season ep))
                   (ep-num   (alist-get 'episode ep))
                   (ep-type  (alist-get 'episode-type ep)))
              (insert
               (format "    <item>
      <title>%s</title>
      <guid isPermaLink=\"false\">%s</guid>
      <pubDate>%s</pubDate>
      <enclosure url=\"%s\" length=\"%d\" type=\"audio/mpeg\"/>\n"
                       (xml-escape-string (alist-get 'title ep))
                       (xml-escape-string (alist-get 'id ep))
                       pubdate
                       (xml-escape-string mp3-url)
                       size))
              (when duration
                (insert
                 (format "      <itunes:duration>%s</itunes:duration>\n"
                         duration)))
              (when season
                (insert
                 (format "      <itunes:season>%s</itunes:season>\n"
                         season)))
              (when ep-num
                (insert
                 (format "      <itunes:episode>%s</itunes:episode>\n"
                         ep-num)))
              (when ep-type
                (insert
                 (format
                  "      <itunes:episodeType>%s</itunes:episodeType>\n"
                  ep-type)))
              (insert "      <description><![CDATA[\n"
                      (alist-get 'html ep)
                      "\n      ]]></description>\n    </item>\n")
              (setq written (1+ written))))))
      (insert "  </channel>\n</rss>\n"))
    (insert (format "Successfully put %d episodes in %s.\n"
                    written rss-file-name))))

;;; Main UI function: ttrpg-hangout-update
(defun ttrpg-hangout-update ()
  "Update the local copy of the HTML files."
  (interactive)
  (let ((articles (ttrpg-hangout-get-real-articles))
        (output-buffer (get-buffer-create "*TTRPG-Hangout Update*"))
        (script-path (expand-file-name "~/devel/RoamNotes/update.sh")))
    ;; Run the update.sh script.
    ;; Clear the buffer of any previous output
    (with-current-buffer output-buffer
      (let ((inhibit-read-only 1))
        (erase-buffer)
        (special-mode)
        (pop-to-buffer output-buffer)
        ;; Generate manifest.json
        (ttrpg-hangout-make-manifest articles)

        ;; Generate recent.html
        (ttrpg-hangout-make-recent-html articles)

        ;; Run update.sh.
        ;; nil = no input file
        ;; output-buffer = destination
        ;; t = update display as output arrives
        (call-process script-path nil output-buffer t)
      
        ;; Generate atom.xml
        (ttrpg-hangout-make-atom-feed
         "~/devel/RoamNotes/TTRPG-Hangout/atom.xml"
         ;; Max 20 in feed
         (seq-take (ttrpg-hangout-sort-articles-update articles) 20))
        ;; Generade Shadow of Malcor RSS feed (all DONE episodes)
        (ttrpg-hangout-make-podcast-rss
         "~/devel/RoamNotes/TTRPG-Hangout/som-podcast/feed.xml"
         "Shadow of Malcor"))))

  (message "Local TTRPG-Hangout update completed."))

(provide 'enfors-ttrpg-hangout-setup)
;;; enfors-ttrpg-hangout-setup.el ends here
