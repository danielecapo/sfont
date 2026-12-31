#lang racket/base

(require racket/contract/base
         racket/match
         racket/format
         racket/dict
         racket/list
         racket/string
         net/base64
         xml/plist
         xml)

(provide
 (contract-out
  [dict-plist? (-> any/c boolean?)]
  [plist->dict (-> plist-value? dict-plist?)]
  [dict->plist (-> dict-plist? plist-value?)]
  [dict->xexpr (-> dict-plist? xexpr/c)]
  [xexpr->dict (-> xexpr/c dict-plist?)]
  [write-dict (-> dict-plist? path-string? any)]
  [read-dict (-> path-string? dict-plist?)]
  [read-xexpr (-> path-string? (listof symbol?) xexpr/c)]
  [write-xexpr (->* (xexpr/c path-string?) (#:doctype (or/c string? #f)) any)]
  [write-plist-xexpr (-> xexpr/c path-string? any)]
  [struct plist-date ((string string?))]))

; AI-WRITTEN CODE
; A plist can contain dates and binary data. Data is represented by bytes, 
; dates by the string found in the file, so they are written back unchanged.
;;; (plist-date String)
(struct plist-date (string) #:transparent)

   
(define (dict-plist? d)
  (or (hash? d)
      (list? d)
      (exact-integer? d)
      (real? d)
      (string? d)
      (bytes? d)
      (plist-date? d)
      (boolean? d)))

; AI-WRITTEN CODE
; Bytes -> String
(define (bytes->base64-string b)
  (bytes->string/latin-1 (base64-encode b #"")))

; String -> Bytes
(define (base64-string->bytes s)
  (base64-decode (string->bytes/utf-8 s)))

; String -> Real
; produce a number from the content of an integer or real node, fail if it isn't a number
(define (parse-number s)
  (let ([n (string->number (string-trim s))])
    (if (real? n) n (error (~a "invalid number in plist: " s)))))

; Real -> String
; produce a string for a real node, that can't be a fraction
(define (real->plist-string n)
  (number->string (exact->inexact n)))

; Hash -> (listOf (Symbol . T))
; the entries sorted by key, so the same dict always produces the same file
(define (sorted-entries d)
  (sort (hash->list d) symbol<? #:key car))


; Plist -> HashtablePlist
; produce an hashtable from the plist
(define (plist->dict pl)
  (match pl
    [(list 'dict entries ...) (make-immutable-hash (map plist->dict entries))]
    [(list 'assoc-pair k v) (cons (string->symbol k) (plist->dict v))]
    [(list 'integer n) n]
    [(list 'real n) n]
    [(list 'data s) (base64-string->bytes s)]
    [(list 'date s) (plist-date s)]
    [(? string? s) s]
    [(list 'false) #f]
    [(list 'true) #t]
    [(list 'array elts ...) (map plist->dict elts)]
    [_ (error (~a "plist->dict: " pl " is an invalid plist"))]))

; DictPlist -> Plist
; produce a plist from a dict plist
(define (dict->plist d)
  (match d
    [(list) (list 'array)]
    [(list elts ...) (cons 'array (map dict->plist elts))]
    [(? hash? d) 
     (cons 'dict 
           (map (lambda (e) 
                  (list 'assoc-pair (symbol->string (car e)) (dict->plist (cdr e))))
                (sorted-entries d)))]
    [(? exact-integer? n) (list 'integer n)]
    [(? real? n) (list 'real n)]
    [(? string? s) s]
    [(? bytes? b) (list 'data (bytes->base64-string b))]
    [(plist-date s) (list 'date s)]
    [#f (list 'false)]
    [#t (list 'true)]
    [_ (error (~a "dict->plist: " d "can't be converted in a plist"))]))

; DictPlist -> Xexpr
; produce a xexpr representation of an dict plist
(define (dict->xexpr d)
  (match d
    [(list) (list 'array null)]
    [(list elts ...) (cons 'array (cons null (map dict->xexpr elts)))]
    [(? hash? d) 
     (cons 'dict 
           (cons null (append-map
                       (lambda (e) 
                         (list (list 'key null (symbol->string (car e)))
                               (dict->xexpr (cdr e))))
                       (sorted-entries d))))]
    [(? exact-integer? n) (list 'integer null (number->string n))]
    [(? real? n) (list 'real null (real->plist-string n))]
    [(? string? s) (list 'string null s)]
    [(? bytes? b) (list 'data null (bytes->base64-string b))]
    [(plist-date s) (list 'date null s)]
    [#f (list 'false null)]
    [#t (list 'true null)]
    [_ (error (~a "dict->xexpr: " d "can't be converted in a plist"))]))

; Xexpr -> DictPlist
; produce an dict plist from a xexpr
(define (xexpr->dict x)
  (match x
    [(list 'dict (list) entries ...) (make-immutable-hash (xexpr->dict entries))]
    [(list (list 'key (list)) v entries ...) 
     (xexpr->dict (list* (list 'key (list) "") v entries))]
    [(list (list 'key (list) k) v entries ...) 
     (cons (cons (string->symbol k) (xexpr->dict v))
           (xexpr->dict entries))]
    [(list 'integer (list) n) (parse-number n)]
    ; a real stays a real, even when its value is an integer
    [(list 'real (list) n) (exact->inexact (parse-number n))]
    [(list 'string (list) s) s]
    [(list 'string (list)) ""]
    [(list 'data (list) s) (base64-string->bytes s)]
    [(list 'data (list)) #""]
    [(list 'date (list) s) (plist-date s)]
    [(list 'false (list)) #f]
    [(list 'true (list)) #t]
    [(list 'array (list) elts ...) (map xexpr->dict elts)]
    [(list) (list)]
    [_ (error (~a "xexpr->dict: " x " is an invalid plist"))]))

; DictPlist Path -> Any
; write the dict plist to file
(define (write-dict d path)
  (write-plist-xexpr (dict->xexpr d) path))

; Path -> DictPlist
; produce an dict plist reading from a file
(define (read-dict path)
  (match (read-xexpr path '(plist dict array))
    [(list 'plist _ d) (xexpr->dict d)]
    [_ (error (~a "read-dict: " path " is an invalid plist"))]))

; AI-WRITTEN CODE
; Path (listOf Symbol) -> Xexpr
; read an xml file, whitespace is ignored inside the given tags
(define (read-xexpr path tags)
  (clean-xexpr
   (xml->xexpr
    ((eliminate-whitespace tags values)
     (document-element
      (call-with-input-file path read-xml))))))

; Xexpr -> Xexpr
; The xml library splits a text at every entity ("a &amp; b" is read as "a " "&" " b"),
; here the parts are joined so every text is one string. Processing instructions are removed.
(define (clean-xexpr x)
  (define (text c)
    (cond [(string? c) c]
          [(exact-integer? c) (string (integer->char c))]
          [(cdata? c) (cadr (regexp-match #rx"^<!\\[CDATA\\[(.*)\\]\\]>$" (cdata-string c)))]
          [(symbol? c) (error (~a "unknown xml entity: " c))]
          [else #f]))
  (define (join-texts cs)
    (match cs
      [(list) '()]
      [(list-rest (? string? a) (? string? b) r) (join-texts (cons (string-append a b) r))]
      [(list-rest c r) (cons c (join-texts r))]))
  (match x
    [(list-rest tag attrs children)
     (list* tag attrs
            (join-texts
             (for/list ([c children] #:unless (p-i? c))
               (if (pair? c) (clean-xexpr c) (text c)))))]))

; Xexpr Path [String or False] -> Any
; Write the xexpr to an xml file. 
; Elements that contain other elements are indented, while texts are written exactly as they are:
; display-xml adds spaces and newlines around them, and they become part of keys and strings.
; Empty elements are written without the space before the slash: AFDKO compares 
; the tags in fontinfo.plist with the strings "<true/>" and "<false/>" 
; (see uforead.c) and discards "<false />".
(define (write-xexpr x path #:doctype [doctype #f])
  (call-with-output-file path
    (lambda (out)
      (define (put . strs) (for ([s strs]) (write-string s out)))
      (define (put-element x indent)
        (match x
          [(list tag attrs children ...)
           (put indent "<" (symbol->string tag))
           (for ([a attrs])
             (put " " (symbol->string (car a)) "=\"" (escape-attribute (cadr a)) "\""))
           (cond [(null? children) (put "/>\n")]
                 [(ormap string? children)
                  (put ">")
                  (for ([c children]) (put (escape-text c)))
                  (put "</" (symbol->string tag) ">\n")]
                 [else
                  (put ">\n")
                  (for ([c children]) (put-element c (string-append indent "  ")))
                  (put indent "</" (symbol->string tag) ">\n")])]))
      (put "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
      (when doctype (put doctype "\n"))
      (put-element x ""))
    #:exists 'replace))

; String -> String
(define (escape-text s)
  (string-replace* s '(("&" "&amp;") ("<" "&lt;") (">" "&gt;") ("\r" "&#13;"))))

; String -> String
(define (escape-attribute s)
  (string-replace* (escape-text s) '(("\"" "&quot;") ("\n" "&#10;") ("\t" "&#9;"))))

; String (listOf (list String String)) -> String
(define (string-replace* s replacements)
  (for/fold ([s s]) ([r replacements])
    (string-replace s (car r) (cadr r))))

; Xexpr Path -> Any
; write a plist file from the xexpr of its content
(define (write-plist-xexpr x path)
  (write-xexpr
   `(plist ((version "1.0")) ,x)
   path
   #:doctype (string-append "<!DOCTYPE plist PUBLIC \"-//Apple Computer//DTD PLIST 1.0//EN\" "
                            "\"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">")))
