(defpackage :yogi-tests/core/markdown-html
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/markdown-html
                #:escape-html
                #:markdown-document
                #:markdown-html)
  (:documentation "Tests for YOGI/CORE/MARKDOWN-HTML."))

(in-package :yogi-tests/core/markdown-html)

;;; Code:

(in-suite core-suite)

(defun has (text &rest parts)
  "True when every one of PARTS is in TEXT, in the order given."
  (let ((start 0))
    (every (lambda (part)
             (let ((found (search part text :start2 start)))
               (and found (setf start (+ found (length part))))))
           parts)))

(test html-is-escaped
  "Markup characters become entities, in the text and in raw HTML."
  (is (string= "a &lt;b&gt; &amp; &quot;c&quot;"
               (escape-html "a <b> & \"c\"")))
  (is (has (markdown-html "<script>alert(1)</script>")
           "&lt;script&gt;")))

(test headings-of-both-kinds
  "# marks and underlines make headings, and a closing run of # is not
part of the text."
  (let ((html (markdown-html (format nil "# Locutus~%~%## Two ##~%~%~
                                          Three~%=====~%~%Four~%----~%"))))
    (is (has html "<h1>Locutus</h1>" "<h2>Two</h2>" "<h1>Three</h1>"
             "<h2>Four</h2>"))))

(test paragraphs-and-breaks
  "Lines of a paragraph go together, and two spaces or a backslash end a
line with a break."
  (let ((html (markdown-html (format nil "one~%two~%~%a  ~%b~%c\\~%d~%"))))
    (is (has html "<p>one" "two</p>"))
    (is (has html "a<br>" "b"))
    (is (has html "c<br>" "d"))))

(test inline-spans
  "Emphasis, strong text, strike, code, escapes and links."
  (let ((html (markdown-html
               (format nil "*a* **b** ~~~~c~~~~ `d<e` \\*f* [g](http://h.test ~
                            \"t\") snake_case_name"))))
    (is (has html "<em>a</em>" "<strong>b</strong>" "<del>c</del>"
             "<code>d&lt;e</code>" "*f*"))
    (is (has html "<a href=\"http://h.test\" title=\"t\">g</a>"))
    (is (has html "snake_case_name"))
    (is (not (has html "<em>case</em>")))))

(test links-and-images
  "Autolinks and images work, and a link to a script is dropped."
  (let ((html (markdown-html
               "<http://a.test> ![alt](pic.png) [x](javascript:bad())")))
    (is (has html "<a href=\"http://a.test\">http://a.test</a>"))
    (is (has html "<img src=\"pic.png\" alt=\"alt\">"))
    (is (has html "<a href=\"#\">x</a>"))
    (is (not (has html "javascript")))))

(test code-blocks
  "A fence keeps its text as it is, with the language as a class, and an
indented block is code too."
  (let ((html (markdown-html (format nil "```lisp~%(a <b>)~%```~%~%~
                                          ~~~~~~~%x~%~~~~~~~%~%~A"
                                     "    indented"))))
    (is (has html "<pre><code class=\"language-lisp\">" "(a &lt;b&gt;)"
             "</code></pre>"))
    (is (has html "<pre><code>x" "</code></pre>"))
    (is (has html "<pre><code>indented"))))

(test lists
  "Bullets, numbers that start where they say, and tasks, nested."
  (let ((html (markdown-html (format nil "- one~%- two~%  - inner~%- three~
                                          ~%~%3. a~%4. b~%~%~
                                          - [ ] open~%- [x] done~%"))))
    (is (has html "<ul>" "<li>one</li>" "<li>two" "<ul>" "<li>inner</li>"
             "</ul>" "<li>three</li>"))
    (is (has html "<ol start=\"3\">" "<li>a</li>" "<li>b</li>"))
    (is (has html "class=\"task\"" "<input type=\"checkbox\" disabled> open"))
    (is (has html "disabled checked> done"))))

(test loose-lists-have-paragraphs
  "A blank line between items puts their text in paragraphs."
  (let ((html (markdown-html (format nil "- one~%~%- two~%"))))
    (is (has html "<li><p>one</p>" "<li><p>two</p>"))))

(test quotes-and-rules
  "A quote holds blocks, and three marks make a rule."
  (let ((html (markdown-html (format nil "> # Head~%> text~%~%---~%"))))
    (is (has html "<blockquote>" "<h1>Head</h1>" "text" "</blockquote>"
             "<hr>"))))

(test tables
  "A table has a head, a body and the alignment of its columns."
  (let ((html (markdown-html (format nil "| a | b |~%|:--|--:|~%~
                                          | 1 | 2 \\| 3 |~%"))))
    (is (has html "<table>" "<th style=\"text-align: left\">a</th>"
             "<th style=\"text-align: right\">b</th>" "<td"
             ">1</td>" "2 | 3</td>" "</table>"))))

(test a-page-carries-its-colors
  "A page has the text, its style and a policy that keeps scripts out."
  (let ((page (markdown-document "# Locutus" :background "#123456")))
    (is (has page "<!DOCTYPE html>" "#123456" "<h1>Locutus</h1>"))
    (is (has page "Content-Security-Policy" "default-src 'none'"))))

(test html-pictures-pass
  "A picture in a p, div or center is passed on, with its size and place,
and the rest of the HTML stays text."
  (let ((html (markdown-html
               (format nil "<p align=\"center\">~%  <img src=\"a/b.png\"~
                            ~%   width=\"85%\" height=150 align=absmiddle ~
                            />~%</p>~%~%<center><img src='c.png' alt='x'>~
                            </center>~%~%<img src=\"d.png\">"))))
    (is (has html "<p style=\"text-align: center\">"
             "<img src=\"a/b.png\" alt=\"\" width=\"85%\" height=\"150\" "
             "style=\"vertical-align: middle\">" "</p>"))
    (is (has html "<div style=\"text-align: center\">"
             "<img src=\"c.png\" alt=\"x\">" "</div>"))
    (is (has html "<img src=\"d.png\" alt=\"\">"))))

(test html-pictures-are-checked
  "A picture with an unsafe source or size, a tag that is not passed on,
and an attribute that is not placed are all kept out."
  (let ((html (markdown-html
               (format nil "<p onclick=\"bad()\" align=\"right\">~
                            <img src=\"javascript:bad()\" alt=\"a\">~
                            <b>hi</b></p>~%~%<img src=\"p.png\" ~
                            width=\"9x\" onerror=\"bad()\">~%~%~
                            <script>bad()</script>"))))
    (is (not (has html "javascript")))
    (is (not (has html "onclick")))
    (is (not (has html "onerror")))
    (is (not (has html "width")))
    (is (has html "<p style=\"text-align: right\">"))
    (is (has html "&lt;b&gt;" "&lt;/b&gt;"))
    (is (has html "&lt;script&gt;"))))

(test html-picture-tags-balance
  "A tag that is never closed is closed, and one that was not opened is
dropped."
  (let ((html (markdown-html (format nil "<div><p>~%<img src=\"a.png\">"))))
    (is (has html "<div>" "<p>" "<img" "</p>" "</div>")))
  (is (not (has (markdown-html "<img src=\"a.png\"></p>") "</p>"))))

