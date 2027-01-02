#lang racket/base

; AI-WRITTEN CODE
; Tests for reading and writing UFO files, run them with: raco test sfont/tests

(require rackunit
         racket/file
         racket/string
         racket/list
         "../main.rkt"
         "../geometry.rkt"
         (only-in "../private/ufo/plists.rkt" write-dict))

(define dir (make-temporary-file "sfont-test~a" 'directory))
(define (in-dir . names) (apply build-path dir names))

(define (write-file path . strs)
  (make-parent-directory* path)
  (call-with-output-file path #:exists 'replace
    (lambda (o) (for ([s strs]) (if (bytes? s) (write-bytes s o) (write-string s o))))))

(define (plist . strs)
  (string-append* "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<plist version=\"1.0\">\n"
                  (append strs '("\n</plist>"))))

(define lib-xml
  #<<END
<dict>
  <key>com.app &amp; co</key>
  <dict>
    <key>text</key><string>  a &amp; b &lt;c&gt; &#233;
second line  </string>
    <key>cdata</key><string><![CDATA[<x> & y]]></string>
    <key>empty</key><string></string>
    <key>no</key><false/>
    <key>yes</key><true></true>
    <key>int</key><integer>-12</integer>
    <key>real</key><real>10.0</real>
    <key>real-int</key><real>10</real>
    <key>date</key><date>2014-01-28T19:22:04Z</date>
    <key>data</key><data>
      AAEC
      /f7/
    </data>
    <key>nested</key><array><array/><dict/><!-- comment --><dict><key>k</key><array><string>v</string></array></dict></array>
  </dict>
</dict>
END
  )

(define lib-value
  (hash '|com.app & co|
        (hash 'text "  a & b <c> é\nsecond line  "
              'cdata "<x> & y"
              'empty ""
              'no #f
              'yes #t
              'int -12
              'real 10.0
              'real-int 10.0
              'date (plist-date "2014-01-28T19:22:04Z")
              'data (bytes 0 1 2 253 254 255)
              'nested (list '() (hash) (hash 'k '("v"))))))

(define (glif name . strs)
  (string-append* "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<glyph name=\"" name "\" format=\"2\">\n"
                  (append strs '("\n</glyph>"))))

(define square
  "<contour><point x=\"0\" y=\"0\" type=\"line\"/><point x=\"10\" y=\"0\" type=\"line\"/><point x=\"10\" y=\"10\" type=\"line\"/></contour>")

(define all-bytes (list->bytes (range 256)))

; an UFO3 without fontinfo.plist, with libs everywhere
(define (make-source path)
  (define (in . names) (apply build-path path names))
  (write-file (in "metainfo.plist") 
              (plist "<dict><key>formatVersion</key><integer>3</integer></dict>"))
  (write-file (in "lib.plist") (plist lib-xml))
  (write-file (in "kerning.plist") 
              (plist "<dict><key>a</key><dict><key>b</key><integer>-20</integer></dict></dict>"))
  (write-file (in "layercontents.plist") 
              (plist "<array><array><string>public.default</string><string>glyphs</string></array>"
                     "<array><string>back</string><string>glyphs.back</string></array></array>"))
  (write-file (in "glyphs" "contents.plist") 
              (plist "<dict><key>a</key><string>a.glif</string><key>b</key><string>b.glif</string></dict>"))
  (write-file (in "glyphs" "a.glif")
              (glif "a"
                    "<advance width=\"500\" height=\"800.5\"/><unicode hex=\"0061\"/>"
                    "<note>one &amp; two</note><unknown><x/></unknown>"
                    "<guideline x=\"5\"/><guideline y=\"7\" name=\"h\"/><guideline x=\"1\" y=\"2\" angle=\"30\"/>"
                    "<anchor x=\"1\" y=\"2\" name=\"top\"/><anchor x=\"3\" y=\"4\"/>"
                    "<outline>" square "</outline>"
                    "<lib>" lib-xml "</lib>"))
  (write-file (in "glyphs" "b.glif")
              (glif "b" "<outline><component base=\"a\" xScale=\"0\" xyScale=\"1\" yxScale=\"-1\" yScale=\"0\" xOffset=\"100\" yOffset=\"50\"/></outline>"))
  (write-file (in "glyphs.back" "contents.plist") 
              (plist "<dict><key>a</key><string>a.glif</string></dict>"))
  (write-file (in "glyphs.back" "a.glif")
              (glif "a" "<outline/><lib><dict><key>back</key><true/></dict></lib>"))
  (write-file (in "glyphs.back" "layerinfo.plist")
              (plist "<dict><key>lib</key>" lib-xml "</dict>"))
  (write-file (in "data" "com.app" "sub" "all.bin") all-bytes all-bytes)
  (write-file (in "images" "i.png") all-bytes))

(define src (in-dir "src.ufo"))
(make-source src)
(define f (read-ufo src))
(define out (in-dir "out.ufo"))
(write-ufo f out #:format 3)
(define f2 (read-ufo out))
(define a (get-glyph f 'a))

(test-case "reading a glyph"
  (check-equal? (glyph-advance a) (advance 500 800.5))
  (check-equal? (glyph-note a) "one & two")
  (define l (get-layer a))
  (check-equal? (length (layer-contours l)) 1 "contours after an unknown element")
  (check-equal? (map guideline-angle (layer-guidelines l)) '(90 0 30))
  (check-equal? (map guideline-pos (layer-guidelines l)) (list (vec 5 0) (vec 0 7) (vec 1 2)))
  (check-equal? (map anchor-name (layer-anchors l)) '("top" "")))

(test-case "component matrix: rotation of 90 degrees counterclockwise"
  (define c (car (layer-components (get-layer (get-glyph f 'b)))))
  (check-equal? (transform (vec 10 0) (component-matrix c)) (vec 100 60)))

(test-case "libs are preserved"
  (check-equal? (font-lib f) lib-value)
  (check-equal? (hash-remove (glyph-lib a) 'com.danielecapo.sfont.layerLibs) lib-value)
  (check-equal? (font-lib f2) lib-value)
  (define (layer-lib f) (layer-info-lib (cdr (assq 'back (font-layers f)))))
  (check-equal? (layer-lib f) lib-value)
  (check-equal? (layer-lib f2) lib-value))

(test-case "every layer keeps its own glyph lib"
  (define back (file->string (build-path out "glyphs.back" "a.glif")))
  (check-true (string-contains? back "<key>back</key>"))
  (check-false (string-contains? back "com.app"))
  (define fore (file->string (build-path out "glyphs" "a.glif")))
  (check-false (string-contains? fore "layerLibs")))

(test-case "glyphs are the same after writing and reading"
  (check-equal? (font-glyphs f2) (font-glyphs f))
  (check-equal? (font-kerning f2) (font-kerning f)))

(test-case "UFO 2"
  (define out2 (in-dir "out2.ufo"))
  (write-ufo f out2 #:format 2)
  (define g (get-glyph (read-ufo out2) 'a))
  (check-equal? (glyph-advance g) (glyph-advance a))
  (check-equal? (glyph-lib g) lib-value)
  (check-equal? (font-lib (read-ufo out2)) lib-value))

(test-case "AFDKO only accepts <false/> and <true/>"
  (write-dict (hash 'a #f 'b #t) (in-dir "bool.plist"))
  (define s (file->string (in-dir "bool.plist")))
  (check-true (string-contains? s "<false/>"))
  (check-true (string-contains? s "<true/>")))

(test-case "data and images are copied byte by byte"
  (check-equal? (file->bytes (build-path out "data" "com.app" "sub" "all.bin")) 
                (bytes-append all-bytes all-bytes))
  (check-equal? (file->bytes (build-path out "images" "i.png")) all-bytes)
  ; writing over itself
  (write-ufo f2 out #:format 3)
  (check-equal? (file->bytes (build-path out "images" "i.png")) all-bytes)
  ; the font is read with a relative path
  (define rel (parameterize ([current-directory dir]) (read-ufo "src.ufo")))
  (write-ufo rel (in-dir "rel.ufo") #:format 3)
  (check-equal? (file->bytes (build-path dir "rel.ufo" "images" "i.png")) all-bytes))

(test-case "the default format is UFO 3, saving over the original keeps data and images"
  (define same (in-dir "same.ufo"))
  (make-source same)
  (write-ufo (read-ufo same) same)
  (check-equal? (file->bytes (build-path same "data" "com.app" "sub" "all.bin")) 
                (bytes-append all-bytes all-bytes))
  (check-equal? (file->bytes (build-path same "images" "i.png")) all-bytes)
  (check-equal? (font-glyphs (read-ufo same)) (font-glyphs f)))

(test-case "a missing data directory is an error, and nothing is deleted"
  (define moved (in-dir "moved.ufo"))
  (make-source moved)
  (define m (read-ufo moved))
  (delete-directory/files (build-path moved "data"))
  (check-exn #rx"data directory" (lambda () (write-ufo m out #:format 3)))
  (check-equal? (font-glyphs (read-ufo out)) (font-glyphs f))
  (check-true (file-exists? (build-path out "data" "com.app" "sub" "all.bin"))))

(test-case "an unreadable plist is an error"
  (define bad (in-dir "bad.ufo"))
  (make-source bad)
  (write-file (build-path bad "kerning.plist") (plist "<dict><key>a</key><oops/></dict>"))
  (check-exn #rx"kerning.plist" (lambda () (read-ufo bad))))

(unless (getenv "SFONT_KEEP_TESTS") (delete-directory/files dir))
