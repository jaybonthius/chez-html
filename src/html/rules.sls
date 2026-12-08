(library (html rules)
  (export
    html-namespace html-namespace-uri
    html-element-names html-obsolete-element-names html-attribute-names
    html-event-handler-attribute-names
    html-void-element? html-raw-text-element? html-escapable-raw-text-element?
    html-special-element? html-formatting-element?
    html-scope-boundary? html-list-item-scope-boundary? html-button-scope-boundary?
    html-table-scope-boundary?
    html-implied-end-tag-element? html-thoroughly-implied-end-tag-element?
    adjusted-svg-element-name adjusted-svg-attribute-name adjusted-mathml-attribute-name
    adjusted-foreign-attribute
    foreign-content-breakout-element? foreign-content-breakout-font-attribute?
    mathml-text-integration-point? html-integration-point?)
  (import (chezscheme))

  ;; Infra §8, namespaces. Attributes in no namespace have #f.
  (define-enumeration html-namespace (html svg mathml xlink xml xmlns) html-namespaces)

  (define (html-namespace-uri namespace)
    (case namespace
      [(html) "http://www.w3.org/1999/xhtml"]
      [(svg) "http://www.w3.org/2000/svg"]
      [(mathml) "http://www.w3.org/1998/Math/MathML"]
      [(xlink) "http://www.w3.org/1999/xlink"]
      [(xml) "http://www.w3.org/XML/1998/namespace"]
      [(xmlns) "http://www.w3.org/2000/xmlns/"]
      [else (assertion-violationf 'html-namespace-uri "~s is not an HTML namespace" namespace)]))

  (define (immutable-names names)
    (vector->immutable-vector (vector-map string->immutable-string (list->vector names))))

  ;; HTML, index of elements, of attributes and of event handler content
  ;; attributes, as of the standard of 7 December 2026.
  (define html-element-names
    (immutable-names
      '("a" "abbr" "address" "area" "article" "aside" "audio" "b" "base" "bdi" "bdo"
        "blockquote" "body" "br" "button" "canvas" "caption" "cite" "code" "col" "colgroup"
        "data" "datalist" "dd" "del" "details" "dfn" "dialog" "div" "dl" "dt" "em" "embed"
        "fieldset" "figcaption" "figure" "footer" "form" "h1" "h2" "h3" "h4" "h5" "h6" "head"
        "header" "hgroup" "hr" "html" "i" "iframe" "img" "input" "ins" "kbd" "label" "legend"
        "li" "link" "main" "map" "mark" "math" "menu" "meta" "meter" "nav" "noscript" "object"
        "ol" "optgroup" "option" "output" "p" "picture" "pre" "progress" "q" "rp" "rt" "ruby"
        "s" "samp" "script" "search" "section" "select" "selectedcontent" "slot" "small"
        "source" "span" "strong" "style" "sub" "summary" "sup" "svg" "table" "tbody" "td"
        "template" "textarea" "tfoot" "th" "thead" "time" "title" "tr" "track" "u" "ul" "var"
        "video" "wbr")))

  (define html-attribute-names
    (immutable-names
      '("abbr" "accept" "accept-charset" "accesskey" "action" "allow" "allowfullscreen" "alpha"
        "alt" "as" "async" "autocapitalize" "autocomplete" "autocorrect" "autofocus" "autoplay"
        "blocking" "charset" "checked" "cite" "class" "closedby" "color" "colorspace" "cols"
        "colspan" "command" "commandfor" "content" "contenteditable" "controls" "coords"
        "crossorigin" "customelementregistry" "data" "datetime" "decoding" "default" "defer"
        "dir" "dirname" "disabled" "download" "draggable" "enctype" "enterkeyhint"
        "fetchpriority" "for" "form" "formaction" "formenctype" "formmethod" "formnovalidate"
        "formtarget" "headers" "headingoffset" "headingreset" "height" "hidden" "high" "href"
        "hreflang" "http-equiv" "id" "imagesizes" "imagesrcset" "inert" "inputmode" "integrity"
        "is" "ismap" "itemid" "itemprop" "itemref" "itemscope" "itemtype" "kind" "label" "lang"
        "list" "loading" "loop" "low" "max" "maxlength" "media" "method" "min" "minlength"
        "multiple" "muted" "name" "nomodule" "nonce" "novalidate" "open" "optimum" "pattern"
        "ping" "placeholder" "playsinline" "popover" "popovertarget" "popovertargetaction"
        "poster" "preload" "readonly" "referrerpolicy" "rel" "required" "reversed" "rows"
        "rowspan" "sandbox" "scope" "selected" "shadowrootclonable"
        "shadowrootcustomelementregistry" "shadowrootdelegatesfocus" "shadowrootmode"
        "shadowrootserializable" "shadowrootslotassignment" "shape" "size" "sizes" "slot" "span"
        "spellcheck" "src" "srcdoc" "srclang" "srcset" "start" "step" "style" "switch"
        "tabindex" "target" "title" "translate" "type" "usemap" "value" "width" "wrap"
        "writingsuggestions")))

  (define html-event-handler-attribute-names
    (immutable-names
      '("onafterprint" "onauxclick" "onbeforeinput" "onbeforematch" "onbeforeprint"
        "onbeforetoggle" "onbeforeunload" "onblur" "oncancel" "oncanplay" "oncanplaythrough"
        "onchange" "onclick" "onclose" "oncommand" "oncontextlost" "oncontextmenu"
        "oncontextrestored" "oncopy" "oncuechange" "oncut" "ondblclick" "ondrag" "ondragend"
        "ondragenter" "ondragleave" "ondragover" "ondragstart" "ondrop" "ondurationchange"
        "onemptied" "onended" "onerror" "onfocus" "onformdata" "onhashchange" "oninput"
        "oninvalid" "onkeydown" "onkeypress" "onkeyup" "onlanguagechange" "onload"
        "onloadeddata" "onloadedmetadata" "onloadstart" "onmessage" "onmessageerror"
        "onmousedown" "onmouseenter" "onmouseleave" "onmousemove" "onmouseout" "onmouseover"
        "onmouseup" "onoffline" "ononline" "onpagehide" "onpagereveal" "onpageshow" "onpageswap"
        "onpaste" "onpause" "onplay" "onplaying" "onpopstate" "onprogress" "onratechange"
        "onrejectionhandled" "onreset" "onresize" "onscroll" "onscrollend"
        "onsecuritypolicyviolation" "onseeked" "onseeking" "onselect" "onslotchange" "onstalled"
        "onstorage" "onsubmit" "onsuspend" "ontimeupdate" "ontoggle" "onunhandledrejection"
        "onunload" "onvolumechange" "onwaiting" "onwheel")))

  ;; HTML §16.2, the entirely obsolete elements.
  (define html-obsolete-element-names
    (immutable-names
      '("acronym" "applet" "basefont" "bgsound" "big" "blink" "center" "dir" "font" "frame"
        "frameset" "isindex" "keygen" "listing" "marquee" "menuitem" "multicol" "nextid" "nobr"
        "noembed" "noframes" "plaintext" "rb" "rtc" "spacer" "strike" "tt" "xmp")))

  (define (name-set names)
    (let ([set (make-hashtable string-hash string=?)])
      (for-each (lambda (name) (hashtable-set! set name #t)) names)
      set))

  (define (name-map pairs)
    (let ([table (make-hashtable string-hash string=?)])
      (for-each (lambda (pair) (hashtable-set! table (car pair) (cdr pair))) pairs)
      table))

  (define (html-element-in? set namespace name)
    (and (eq? namespace 'html) (hashtable-contains? set name)))

  ;; HTML §13.1.2, void elements, raw text elements and escapable raw text
  ;; elements.
  (define void-elements
    (name-set '("area" "base" "br" "col" "embed" "hr" "img" "input" "link" "meta" "source"
                "track" "wbr")))
  (define raw-text-elements (name-set '("script" "style")))
  (define escapable-raw-text-elements (name-set '("textarea" "title")))

  (define (html-void-element? namespace name)
    (html-element-in? void-elements namespace name))

  (define (html-raw-text-element? namespace name)
    (html-element-in? raw-text-elements namespace name))

  (define (html-escapable-raw-text-element? namespace name)
    (html-element-in? escapable-raw-text-elements namespace name))

  ;; HTML §13.2.4.2, the special and formatting categories.
  (define special-html-elements
    (name-set
      '("address" "applet" "area" "article" "aside" "base" "basefont" "bgsound" "blockquote"
        "body" "br" "button" "caption" "center" "col" "colgroup" "dd" "details" "dir" "div"
        "dl" "dt" "embed" "fieldset" "figcaption" "figure" "footer" "form" "frame" "frameset"
        "h1" "h2" "h3" "h4" "h5" "h6" "head" "header" "hgroup" "hr" "html" "iframe" "img"
        "input" "keygen" "li" "link" "listing" "main" "marquee" "menu" "meta" "nav" "noembed"
        "noframes" "noscript" "object" "ol" "p" "param" "plaintext" "pre" "script" "search"
        "section" "select" "source" "style" "summary" "table" "tbody" "td" "template"
        "textarea" "tfoot" "th" "thead" "title" "tr" "track" "ul" "wbr" "xmp")))
  (define formatting-elements
    (name-set '("a" "b" "big" "code" "em" "font" "i" "nobr" "s" "small" "strike" "strong" "tt"
                "u")))

  ;; The special MathML and SVG elements are those that bound every scope;
  ;; SVG names are as the tree builder adjusts them.
  (define foreign-scope-boundary?
    (let ([mathml (name-set '("mi" "mo" "mn" "ms" "mtext" "annotation-xml"))]
          [svg (name-set '("foreignObject" "desc" "title"))])
      (lambda (namespace name)
        (case namespace
          [(mathml) (hashtable-contains? mathml name)]
          [(svg) (hashtable-contains? svg name)]
          [else #f]))))

  (define (html-special-element? namespace name)
    (or (html-element-in? special-html-elements namespace name)
        (foreign-scope-boundary? namespace name)))

  (define (html-formatting-element? namespace name)
    (html-element-in? formatting-elements namespace name))

  ;; HTML §13.2.4.2, the element types that end each kind of scope.
  (define scope-html-elements
    (name-set '("applet" "caption" "html" "table" "td" "th" "marquee" "object" "select"
                "template")))
  (define table-scope-html-elements (name-set '("html" "table" "template")))

  (define (html-scope-boundary? namespace name)
    (or (html-element-in? scope-html-elements namespace name)
        (foreign-scope-boundary? namespace name)))

  (define (html-list-item-scope-boundary? namespace name)
    (or (html-scope-boundary? namespace name)
        (and (eq? namespace 'html) (or (string=? name "ol") (string=? name "ul")))))

  (define (html-button-scope-boundary? namespace name)
    (or (html-scope-boundary? namespace name)
        (and (eq? namespace 'html) (string=? name "button"))))

  (define (html-table-scope-boundary? namespace name)
    (html-element-in? table-scope-html-elements namespace name))

  ;; HTML §13.2.6.3, the elements that generating implied end tags closes,
  ;; and those that generating them thoroughly closes.
  (define implied-end-tag-elements
    (name-set '("dd" "dt" "li" "optgroup" "option" "p" "rb" "rp" "rt" "rtc")))
  (define thoroughly-implied-end-tag-elements
    (name-set '("caption" "colgroup" "dd" "dt" "li" "optgroup" "option" "p" "rb" "rp" "rt"
                "rtc" "tbody" "td" "tfoot" "th" "thead" "tr")))

  (define (html-implied-end-tag-element? namespace name)
    (html-element-in? implied-end-tag-elements namespace name))

  (define (html-thoroughly-implied-end-tag-element? namespace name)
    (html-element-in? thoroughly-implied-end-tag-elements namespace name))

  (define (lower-case-map names)
    (name-map (map (lambda (name) (cons (string-downcase name) (string->immutable-string name)))
                   names)))

  ;; HTML §13.2.6.5, the SVG tag names whose case the tree builder adjusts.
  (define svg-element-names
    (lower-case-map
      '("altGlyph" "altGlyphDef" "altGlyphItem" "animateColor" "animateMotion"
        "animateTransform" "clipPath" "feBlend" "feColorMatrix" "feComponentTransfer"
        "feComposite" "feConvolveMatrix" "feDiffuseLighting" "feDisplacementMap"
        "feDistantLight" "feDropShadow" "feFlood" "feFuncA" "feFuncB" "feFuncG" "feFuncR"
        "feGaussianBlur" "feImage" "feMerge" "feMergeNode" "feMorphology" "feOffset"
        "fePointLight" "feSpecularLighting" "feSpotLight" "feTile" "feTurbulence"
        "foreignObject" "glyphRef" "linearGradient" "radialGradient" "textPath")))

  ;; HTML §13.2.6.1, adjust SVG attributes.
  (define svg-attribute-names
    (lower-case-map
      '("attributeName" "attributeType" "baseFrequency" "baseProfile" "calcMode"
        "clipPathUnits" "diffuseConstant" "edgeMode" "filterUnits" "glyphRef"
        "gradientTransform" "gradientUnits" "kernelMatrix" "kernelUnitLength" "keyPoints"
        "keySplines" "keyTimes" "lengthAdjust" "limitingConeAngle" "markerHeight"
        "markerUnits" "markerWidth" "maskContentUnits" "maskUnits" "numOctaves" "pathLength"
        "patternContentUnits" "patternTransform" "patternUnits" "pointsAtX" "pointsAtY"
        "pointsAtZ" "preserveAlpha" "preserveAspectRatio" "primitiveUnits" "refX" "refY"
        "repeatCount" "repeatDur" "requiredExtensions" "requiredFeatures" "specularConstant"
        "specularExponent" "spreadMethod" "startOffset" "stdDeviation" "stitchTiles"
        "surfaceScale" "systemLanguage" "tableValues" "targetX" "targetY" "textLength"
        "viewBox" "viewTarget" "xChannelSelector" "yChannelSelector" "zoomAndPan")))

  ;; HTML §13.2.6.1, adjust MathML attributes.
  (define mathml-attribute-names (lower-case-map '("definitionURL")))

  ;; HTML §13.2.6.1, adjust foreign attributes: (namespace . local name) by
  ;; attribute name.
  (define foreign-attributes
    (name-map
      (append
        (map (lambda (local)
               (cons (string-append "xlink:" local) (cons 'xlink (string->immutable-string local))))
             '("actuate" "arcrole" "href" "role" "show" "title" "type"))
        (list (cons "xml:lang" (cons 'xml (string->immutable-string "lang")))
              (cons "xml:space" (cons 'xml (string->immutable-string "space")))
              (cons "xmlns" (cons 'xmlns (string->immutable-string "xmlns")))
              (cons "xmlns:xlink" (cons 'xmlns (string->immutable-string "xlink")))))))

  (define (adjusted-svg-element-name name)
    (hashtable-ref svg-element-names name name))

  (define (adjusted-svg-attribute-name name)
    (hashtable-ref svg-attribute-names name name))

  (define (adjusted-mathml-attribute-name name)
    (hashtable-ref mathml-attribute-names name name))

  (define (adjusted-foreign-attribute name)
    (let ([adjusted (hashtable-ref foreign-attributes name #f)])
      (if adjusted
          (values (car adjusted) (cdr adjusted))
          (values #f name))))

  ;; HTML §13.2.6.5, the start tags that end foreign content; a font start
  ;; tag ends it only with one of the font attributes.
  (define foreign-content-breakout-elements
    (name-set
      '("b" "big" "blockquote" "body" "br" "center" "code" "dd" "div" "dl" "dt" "em" "embed"
        "h1" "h2" "h3" "h4" "h5" "h6" "head" "hr" "i" "img" "li" "listing" "menu" "meta"
        "nobr" "ol" "p" "pre" "ruby" "s" "small" "span" "strong" "strike" "sub" "sup" "table"
        "tt" "u" "ul" "var")))
  (define font-attributes (name-set '("color" "face" "size")))

  (define (foreign-content-breakout-element? name)
    (hashtable-contains? foreign-content-breakout-elements name))

  (define (foreign-content-breakout-font-attribute? name)
    (hashtable-contains? font-attributes name))

  ;; HTML §13.2.6, MathML text integration points and HTML integration
  ;; points. encoding is the value of the element's encoding attribute, or
  ;; #f; only annotation-xml reads it.
  (define mathml-text-integration-points (name-set '("mi" "mo" "mn" "ms" "mtext")))
  (define svg-html-integration-points (name-set '("foreignObject" "desc" "title")))

  (define (mathml-text-integration-point? namespace name)
    (and (eq? namespace 'mathml) (hashtable-contains? mathml-text-integration-points name)))

  (define (ascii-ci=? a b)
    (and (fx= (string-length a) (string-length b))
         (let loop ([k 0])
           (or (fx= k (string-length a))
               (and (char=? (ascii-downcase (string-ref a k)) (ascii-downcase (string-ref b k)))
                    (loop (fx+ k 1)))))))

  (define (ascii-downcase c)
    (if (char<=? #\A c #\Z) (integer->char (fx+ (char->integer c) 32)) c))

  (define (html-integration-point? namespace name encoding)
    (case namespace
      [(svg) (hashtable-contains? svg-html-integration-points name)]
      [(mathml)
       (and (string=? name "annotation-xml")
            encoding
            (or (ascii-ci=? encoding "text/html") (ascii-ci=? encoding "application/xhtml+xml"))
            #t)]
      [else #f])))
