;;;; src/package.lisp

(defpackage #:tuilisp
  (:use #:cl)
  (:documentation "Immediate-mode terminal user interfaces, modelled on Ratatui.")
  (:export
   ;; version
   #:version

   ;; geometry: types and constants
   #:+u16-max+ #:u16 #:horizontal-alignment #:vertical-alignment #:direction
   #:direction-perpendicular

   ;; geometry: pos
   #:pos #:pos-p #:pos-x #:pos-y #:pos-origin #:pos-max
   #:pos-offset #:pos-subtract-offset #:pos-to-offset #:pos-from-rect

   ;; geometry: size
   #:size #:size-p #:size-width #:size-height #:size-zero #:size-max #:size-area
   #:size-from-rect

   ;; geometry: margin and offset
   #:margin #:margin-p #:margin-horizontal #:margin-vertical
   #:offset #:offset-p #:offset-x #:offset-y #:offset-zero #:offset-min #:offset-max
   #:offset-negate

   ;; geometry: rect
   #:rect #:rect-p #:rect-x #:rect-y #:rect-width #:rect-height
   #:rect-zero #:rect-max #:rect-from-pos-size #:rect-from-size
   #:rect-area #:rect-empty-p #:rect-left #:rect-right #:rect-top #:rect-bottom
   #:rect-pos #:rect-size #:rect-inner #:rect-outer #:rect-offset #:rect-subtract-offset
   #:rect-resize #:rect-union #:rect-intersection #:rect-intersects-p #:rect-contains-p
   #:rect-clamp #:rect-rows #:rect-columns #:rect-positions #:do-rect-positions

   ;; colors
   #:color #:color-p #:rgb #:rgb-p #:rgb-r #:rgb-g #:rgb-b
   #:indexed #:indexed-p #:indexed-index
   #:color-from-u32 #:color-string #:color-form #:parse-color #:ensure-color
   #:color-parse-error #:color-parse-error-input
   #:tailwind #:material

   ;; modifiers
   #:modifier #:ensure-modifier #:modifier-names #:modifier-string #:+all-modifiers+

   ;; styles
   #:style #:style-p #:style-fg #:style-bg #:style-underline-color
   #:style-add-modifier #:style-sub-modifier
   #:style-reset #:style-form #:ensure-style #:style-has-modifier-p #:style-with
   #:style-add-modifiers #:style-remove-modifiers #:patch-style

   ;; styling protocol and shorthands
   #:style-of #:restyle
   #:fg #:bg #:underline-color #:add-modifier #:remove-modifier #:reset-style
   #:black #:red #:green #:yellow #:blue #:magenta #:cyan #:gray #:dark-gray
   #:light-red #:light-green #:light-yellow #:light-blue #:light-magenta #:light-cyan #:white
   #:on-black #:on-red #:on-green #:on-yellow #:on-blue #:on-magenta #:on-cyan #:on-gray
   #:on-dark-gray #:on-light-red #:on-light-green #:on-light-yellow #:on-light-blue
   #:on-light-magenta #:on-light-cyan #:on-white
   #:bold #:dim #:italic #:underlined #:slow-blink #:rapid-blink #:reversed #:hidden
   #:crossed-out
   #:not-bold #:not-dim #:not-italic #:not-underlined #:not-slow-blink #:not-rapid-blink
   #:not-reversed #:not-hidden #:not-crossed-out

   ;; unicode
   #:char-width #:string-width #:string-graphemes #:truncate-string #:truncate-string-start
   #:truncate-string-centered #:truncate-string-aligned #:pad-string

   ;; text: styled graphemes and masked strings
   #:styled-grapheme #:styled-grapheme-p #:styled-grapheme-symbol #:styled-grapheme-style
   #:styled-grapheme= #:styled-grapheme-whitespace-p
   #:masked #:masked-p #:masked-mask-char #:masked-value

   ;; text: spans, lines and texts
   #:span #:span-p #:span-content #:span-style #:span-with-content #:span= #:span-width #:span-string
   #:span-styled-graphemes #:span-form #:ensure-span #:span-add
   #:line #:line-p #:line-spans #:line-style #:line-alignment #:line= #:line-with-spans
   #:line-width #:line-string #:line-styled-graphemes #:line-push-span #:line-extend
   #:line-form #:ensure-line #:line-add-line
   #:text #:text-p #:text-lines #:text-style #:text-alignment #:text= #:text-width
   #:text-height #:text-push-line #:text-push-span #:text-extend #:text-add-text #:text-form
   #:ensure-text
   #:with-alignment #:left-aligned #:centered #:right-aligned
   #:display-string #:to-span #:to-line #:to-text

   ;; cells
   #:string-cell-width #:diff-option #:cell #:cell-p #:copy-cell #:cell-symbol #:cell-fg #:cell-bg
   #:cell-underline-color #:cell-modifier #:cell-diff-option #:cell-skip #:cell-set-symbol
   #:cell-set-char #:cell-set-fg #:cell-set-bg #:cell-set-style #:cell-set-skip
   #:cell-set-diff-option #:cell-style #:cell-reset #:cell-width #:cell=

   ;; buffers
   #:buffer #:buffer-p #:buffer-area #:buffer-content #:buffer-filled #:copy-buffer
   #:buffer-from-lines #:buffer= #:buffer-index-error #:buffer-index-error-message
   #:buffer-index-of #:buffer-pos-of #:buffer-cell #:buffer-ref #:buffer-set-string
   #:buffer-set-stringn #:buffer-set-line #:buffer-set-span #:buffer-set-style #:buffer-resize
   #:buffer-reset #:buffer-merge #:buffer-debug-string #:buffer-diff

   ;; backends
   #:clear-type #:backend-draw #:hide-cursor #:show-cursor #:cursor-position
   #:set-cursor-position #:clear #:clear-region #:backend-size #:window-size #:flush
   #:append-lines #:restore-terminal

   ;; test backend
   #:test-backend #:test-backend-p #:make-test-backend #:test-backend-from-lines
   #:test-backend-buffer #:test-backend-cursor-visible #:test-backend-lines
   #:test-backend-scrollback-lines #:test-backend-resize
   #:test-backend-assertion-error #:test-backend-assertion-error-message
   #:test-backend-assert-lines #:test-backend-assert-buffer
   #:test-backend-assert-scrollback-lines #:test-backend-assert-cursor-position

   ;; ANSI backend
   #:ansi-backend #:ansi-backend-p #:make-ansi-backend

   ;; terminal and frame
   #:render #:render-stateful #:frame #:frame-p #:frame-buffer #:frame-area #:frame-count
   #:frame-cursor-position #:render-widget #:render-stateful-widget
   #:completed-frame #:completed-frame-buffer #:completed-frame-area #:completed-frame-count
   #:terminal #:terminal-p #:make-terminal #:terminal-backend #:terminal-viewport
   #:terminal-viewport-area #:terminal-last-known-area #:terminal-frame-count
   #:terminal-current-buffer #:terminal-previous-buffer #:terminal-size #:terminal-resize
   #:terminal-autoresize #:terminal-flush #:draw #:insert-before #:leave-terminal
   #:with-terminal))
