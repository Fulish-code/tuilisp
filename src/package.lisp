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

   ;; cassowary solver
   #:+strength-required+ #:+strength-strong+ #:+strength-medium+ #:+strength-weak+
   #:+strength-zero+ #:strength #:strength-create #:strength-add #:strength-sub #:strength-mul
   #:strength-div
   #:solver-variable #:solver-variable-p #:make-solver-variable
   #:linear-term #:linear-term-p #:linear-term-variable #:linear-term-coefficient
   #:linear-expression #:linear-expression-p #:linear-expression-terms
   #:linear-expression-constant #:to-linear-expression
   #:linear-neg #:linear+ #:linear- #:linear* #:linear/
   #:relational-operator #:linear-constraint #:linear-constraint-p #:linear-constraint-expression
   #:linear-constraint-operator #:linear-constraint-strength #:constrain
   #:solver #:solver-p #:make-solver #:solver-reset #:solver-add-constraint
   #:solver-add-constraints #:solver-remove-constraint #:solver-has-constraint-p
   #:solver-add-edit-variable #:solver-remove-edit-variable #:solver-has-edit-variable-p
   #:solver-suggest-value #:solver-fetch-changes #:solver-value
   #:solver-error #:duplicate-constraint #:unsatisfiable-constraint #:unknown-constraint
   #:duplicate-edit-variable #:unknown-edit-variable #:bad-required-strength
   #:internal-solver-error #:internal-solver-error-message

   ;; layout: constraints, flex, spacing
   #:u32 #:constraint-min #:constraint-max #:constraint-length #:constraint-percentage
   #:constraint-ratio #:constraint-fill #:ensure-constraint #:constraint-kind
   #:constraint-default #:constraint-string #:constraints-from-lengths
   #:constraints-from-ratios #:constraints-from-percentages #:constraints-from-maxes
   #:constraints-from-mins #:constraints-from-fills #:flex #:ensure-spacing

   ;; layout
   #:+default-layout-cache-size+ #:layout #:layout-p #:layout-direction #:layout-constraints
   #:layout-margin #:layout-flex #:layout-spacing #:layout-vertical #:layout-horizontal
   #:layout-default #:layout-with #:split #:split-with-spacers #:layout-areas #:layout-spacers
   #:layout-try-areas #:layout-cache-size #:clear-layout-cache
   #:rect-layout #:rect-try-layout #:rect-centered-horizontally #:rect-centered-vertically
   #:rect-centered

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

   ;; symbols
   #:line-set #:line-set-p #:make-line-set #:line-set-with #:line-set-vertical
   #:line-set-horizontal #:line-set-top-right #:line-set-top-left #:line-set-bottom-right
   #:line-set-bottom-left #:line-set-vertical-left #:line-set-vertical-right
   #:line-set-horizontal-down #:line-set-horizontal-up #:line-set-cross
   #:+line-normal+ #:+line-rounded+ #:+line-double+ #:+line-thick+
   #:+line-light-double-dashed+ #:+line-heavy-double-dashed+ #:+line-light-triple-dashed+
   #:+line-heavy-triple-dashed+ #:+line-light-quadruple-dashed+ #:+line-heavy-quadruple-dashed+
   #:border-set #:border-set-p #:border-set-from-line-set #:border-set-top-left
   #:border-set-top-right #:border-set-bottom-left #:border-set-bottom-right
   #:border-set-vertical-left #:border-set-vertical-right #:border-set-horizontal-top
   #:border-set-horizontal-bottom
   #:+border-plain+ #:+border-rounded+ #:+border-double+ #:+border-thick+
   #:+border-light-double-dashed+ #:+border-heavy-double-dashed+ #:+border-light-triple-dashed+
   #:+border-heavy-triple-dashed+ #:+border-light-quadruple-dashed+
   #:+border-heavy-quadruple-dashed+ #:+border-quadrant-outside+ #:+border-quadrant-inside+
   #:+border-one-eighth-wide+ #:+border-one-eighth-tall+ #:+border-proportional-wide+
   #:+border-proportional-tall+ #:+border-full+ #:+border-empty+
   #:level-set #:level-set-p #:make-level-set #:level-set-full #:level-set-seven-eighths
   #:level-set-three-quarters #:level-set-five-eighths #:level-set-half
   #:level-set-three-eighths #:level-set-one-quarter #:level-set-one-eighth #:level-set-empty
   #:+bar-three-levels+ #:+bar-nine-levels+ #:+block-three-levels+ #:+block-nine-levels+
   #:+shade-empty+ #:+shade-light+ #:+shade-medium+ #:+shade-dark+ #:+shade-full+
   #:+half-block-upper+ #:+half-block-lower+ #:+half-block-full+ #:+dot+
   #:+braille+ #:+quadrants+ #:+sextants+ #:+octants+
   #:scrollbar-set #:scrollbar-set-p #:scrollbar-set-track #:scrollbar-set-thumb
   #:scrollbar-set-begin #:scrollbar-set-end #:+scrollbar-double-vertical+
   #:+scrollbar-double-horizontal+ #:+scrollbar-vertical+ #:+scrollbar-horizontal+
   #:marker #:marker-string #:parse-marker
   #:merge-strategy #:merge-symbols

   ;; borders and padding
   #:borders #:ensure-borders #:borders-contains-p #:borders-intersects-p #:borders-string
   #:+borders-none+ #:+borders-top+ #:+borders-right+ #:+borders-bottom+ #:+borders-left+
   #:+borders-all+ #:border-type #:border-type-set #:border-type-string #:parse-border-type
   #:padding #:padding-p #:padding-left #:padding-right #:padding-top #:padding-bottom
   #:padding-zero #:padding-horizontal #:padding-vertical #:padding-uniform
   #:padding-proportional #:padding-symmetric #:padding-side #:ensure-padding

   ;; block
   #:title-position #:block-widget #:block-p #:make-block #:bordered-block #:block-with
   #:block-with-title #:block-titles #:block-titles-style #:block-titles-alignment
   #:block-titles-position #:block-borders #:block-border-style #:block-border-set #:block-style
   #:block-padding #:block-merge-borders #:block-shadow #:block-inner #:block-horizontal-space
   #:block-vertical-space #:block-has-title-at-position-p

   ;; shadow, clear and fill
   #:shadow-widget #:shadow-p #:shadow-overlay #:shadow-block #:shadow-light-shade
   #:shadow-medium-shade #:shadow-dark-shade #:shadow-symbol #:shadow-custom #:shadow-with
   #:shadow-effect #:shadow-style #:shadow-offset #:for-each-shadow-cell #:dimmed
   #:clear-widget #:clear-widget-p #:make-clear
   #:fill-widget #:fill-widget-p #:make-fill #:fill-with #:fill-symbol #:fill-style

   ;; paragraph
   #:wrap #:paragraph #:make-paragraph #:paragraph-p #:paragraph-with #:paragraph-block #:paragraph-style
   #:paragraph-wrap #:paragraph-text #:paragraph-scroll #:paragraph-alignment
   #:paragraph-line-count #:paragraph-line-width

   ;; highlight spacing
   #:highlight-spacing #:highlight-spacing-string #:parse-highlight-spacing
   #:highlight-spacing-should-add-p

   ;; list
   #:usize #:+usize-max+ #:list-direction
   #:list-item #:list-item-p #:make-list-item #:ensure-list-item #:list-item-with
   #:list-item-content #:list-item-style #:list-item-height #:list-item-width
   #:list-widget #:list-widget-p #:make-list-widget #:list-widget-with #:list-widget-length
   #:list-widget-empty-p #:list-items #:list-block #:list-style #:list-direction
   #:list-highlight-style #:list-highlight-symbol #:list-repeat-highlight-symbol
   #:list-highlight-spacing #:list-scroll-padding
   #:list-state #:list-state-p #:make-list-state #:copy-list-state #:list-state-offset
   #:list-state-selected #:list-state-select #:list-state-select-next
   #:list-state-select-previous #:list-state-select-first #:list-state-select-last
   #:list-state-scroll-down-by #:list-state-scroll-up-by

   ;; table
   #:table-state #:table-state-p #:make-table-state #:copy-table-state #:table-state-offset
   #:table-state-selected #:table-state-selected-column #:table-state-selected-cell
   #:table-state-select #:table-state-select-column #:table-state-select-cell
   #:table-state-select-next #:table-state-select-next-column #:table-state-select-previous
   #:table-state-select-previous-column #:table-state-select-first
   #:table-state-select-first-column #:table-state-select-last #:table-state-select-last-column
   #:table-state-scroll-down-by #:table-state-scroll-up-by #:table-state-scroll-right-by
   #:table-state-scroll-left-by
   #:table-cell #:table-cell-p #:make-table-cell #:ensure-table-cell #:table-cell-with
   #:table-cell-content #:table-cell-style #:table-cell-column-span
   #:table-row #:table-row-p #:make-table-row #:ensure-table-row #:table-row-with
   #:table-row-cells #:table-row-height #:table-row-top-margin #:table-row-bottom-margin
   #:table-row-style #:table-row-height-with-margin
   #:table #:table-p #:make-table #:table-with #:table-rows #:table-widths #:table-header
   #:table-footer #:table-column-spacing #:table-block #:table-style #:table-row-highlight-style
   #:table-column-highlight-style #:table-cell-highlight-style #:table-highlight-symbol
   #:table-highlight-spacing #:table-flex #:table-row-at #:table-column-count
   #:table-selection-width #:table-column-widths #:table-cell-area #:table-visible-rows

   ;; tabs
   #:tabs #:tabs-p #:make-tabs #:tabs-with #:tabs-width #:tabs-block #:tabs-titles
   #:tabs-selected #:tabs-style #:tabs-highlight-style #:tabs-divider #:tabs-padding-left
   #:tabs-padding-right

   ;; scrollbar
   #:scrollbar-orientation #:scroll-direction #:scrollbar-orientation-string
   #:parse-scrollbar-orientation #:scroll-direction-string #:parse-scroll-direction
   #:scrollbar-orientation-vertical-p #:scrollbar-orientation-horizontal-p
   #:scrollbar-state #:scrollbar-state-p #:make-scrollbar-state #:copy-scrollbar-state
   #:scrollbar-state-content-length #:scrollbar-state-position
   #:scrollbar-state-viewport-content-length #:scrollbar-state-prev #:scrollbar-state-next
   #:scrollbar-state-first #:scrollbar-state-last #:scrollbar-state-scroll
   #:scrollbar #:scrollbar-p #:make-scrollbar #:scrollbar-with #:scrollbar-thumb-symbol
   #:scrollbar-thumb-style #:scrollbar-track-symbol #:scrollbar-track-style
   #:scrollbar-begin-symbol #:scrollbar-begin-style #:scrollbar-end-symbol #:scrollbar-end-style
   #:scrollbar-part-lengths

   ;; gauges
   #:gauge #:gauge-p #:make-gauge #:gauge-with #:gauge-block #:gauge-ratio #:gauge-label
   #:gauge-use-unicode #:gauge-style #:gauge-gauge-style
   #:line-gauge #:line-gauge-p #:make-line-gauge #:line-gauge-with #:line-gauge-block
   #:line-gauge-ratio #:line-gauge-label #:line-gauge-style #:line-gauge-filled-symbol
   #:line-gauge-unfilled-symbol #:line-gauge-filled-style #:line-gauge-unfilled-style

   ;; sparkline
   #:render-direction #:render-direction-string #:parse-render-direction #:u64
   #:sparkline-bar #:sparkline-bar-p #:make-sparkline-bar #:ensure-sparkline-bar
   #:sparkline-bar-value #:sparkline-bar-style
   #:sparkline #:sparkline-p #:make-sparkline #:sparkline-with #:sparkline-block
   #:sparkline-style #:sparkline-absent-value-style #:sparkline-absent-value-symbol
   #:sparkline-data #:sparkline-max #:sparkline-bar-set #:sparkline-direction

   ;; bar chart
   #:bar #:bar-p #:make-bar #:bar-with #:ensure-bar #:bar-value #:bar-label #:bar-style
   #:bar-value-style #:bar-text-value
   #:bar-group #:bar-group-p #:make-bar-group #:bar-group-with #:ensure-bar-group
   #:bar-group-label #:bar-group-bars
   #:bar-chart #:bar-chart-p #:make-bar-chart #:bar-chart-with #:bar-chart-add-data
   #:bar-chart-block #:bar-chart-bar-width #:bar-chart-bar-gap #:bar-chart-group-gap
   #:bar-chart-bar-set #:bar-chart-bar-style #:bar-chart-value-style #:bar-chart-label-style
   #:bar-chart-style #:bar-chart-data #:bar-chart-max #:bar-chart-direction

   ;; dates
   #:leap-year-p #:days-in-month #:date-valid-p #:date #:date-p #:date-year #:date-month
   #:date-day #:date-day-number #:date-from-day-number #:date-add-days #:date-weekday
   #:date-ordinal #:date-sunday-based-week #:date-with-day #:date= #:date< #:month-name
   #:date-today

   ;; canvas
   #:draw-shape #:canvas-context #:canvas-context-p #:make-canvas-context #:canvas-context-width
   #:canvas-context-height #:canvas-context-x-bounds #:canvas-context-y-bounds
   #:canvas-context-set-marker #:canvas-context-draw #:canvas-context-layer
   #:canvas-context-print
   #:painter #:painter-p #:make-painter #:painter-get-point #:painter-paint #:painter-bounds
   #:canvas #:canvas-p #:make-canvas #:canvas-with #:canvas-block #:canvas-x-bounds
   #:canvas-y-bounds #:canvas-paint #:canvas-background-color #:canvas-marker
   #:points #:points-p #:make-points #:points-coords #:points-color
   #:canvas-line #:canvas-line-p #:make-canvas-line #:canvas-line-x1 #:canvas-line-y1
   #:canvas-line-x2 #:canvas-line-y2 #:canvas-line-color
   #:filled-line #:filled-line-p #:make-filled-line #:filled-line-x1 #:filled-line-y1
   #:filled-line-x2 #:filled-line-y2 #:filled-line-fill-to-y #:filled-line-color
   #:rectangle #:rectangle-p #:make-rectangle #:rectangle-x #:rectangle-y #:rectangle-width
   #:rectangle-height #:rectangle-color
   #:circle #:circle-p #:make-circle #:circle-x #:circle-y #:circle-radius #:circle-color
   #:map-resolution #:map-resolution-string #:parse-map-resolution
   #:world-map #:world-map-p #:make-world-map #:world-map-resolution #:world-map-color

   ;; chart
   #:axis #:axis-p #:make-axis #:axis-with #:axis-title #:axis-bounds #:axis-labels #:axis-style
   #:axis-labels-alignment
   #:graph-type #:graph-type-string #:parse-graph-type
   #:legend-position #:legend-position-layout
   #:dataset #:dataset-p #:make-dataset #:dataset-with #:dataset-name #:dataset-data
   #:dataset-marker #:dataset-graph-type #:dataset-style #:dataset-fill-to-y
   #:dataset-point-count
   #:chart #:chart-p #:make-chart #:chart-with #:chart-block #:chart-x-axis #:chart-y-axis
   #:chart-datasets #:chart-style #:chart-hidden-legend-constraints #:chart-legend-position

   ;; calendar
   #:calendar-event-store #:calendar-event-store-p #:make-calendar-event-store
   #:calendar-event-store-add #:calendar-event-store-style #:calendar-event-store-today
   #:date-style
   #:monthly #:monthly-p #:make-monthly #:monthly-with #:monthly-display-date #:monthly-events
   #:monthly-show-surrounding #:monthly-show-weekdays-header #:monthly-show-month-header
   #:monthly-default-style #:monthly-block #:monthly-width #:monthly-height

   ;; cells
   #:string-cell-width #:diff-option #:cell #:cell-p #:copy-cell #:cell-symbol #:cell-fg #:cell-bg
   #:cell-underline-color #:cell-modifier #:cell-diff-option #:cell-skip #:cell-set-symbol
   #:cell-merge-symbol #:cell-set-char #:cell-set-fg #:cell-set-bg #:cell-set-style #:cell-set-skip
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

   ;; text input
   #:input-state #:input-state-p #:make-input-state #:input-state-text #:input-state-cursor
   #:input-state-scroll #:input-state-history #:input-state-max-length #:input-set-text #:input-insert
   #:input-handle-event #:input-cursor-column
   #:text-input #:make-text-input #:text-input-state #:text-input-style
   #:text-input-placeholder #:text-input-placeholder-style #:text-input-mask

   ;; spinner
   #:spinner #:make-spinner #:spinner-frames #:spinner-frame-set #:spinner-tick #:spinner-label #:spinner-style
   #:spinner-label-style

   ;; key hints
   #:key-hints #:make-key-hints #:key-hints-hints #:key-hints-key-style #:key-hints-style
   #:key-hints-separator

   ;; modal
   #:modal #:make-modal #:modal-text #:modal-title #:modal-width #:modal-height #:modal-scroll
   #:modal-style #:modal-border-style #:modal-area #:modal-max-scroll

   ;; confirm dialog
   #:confirm #:make-confirm #:confirm-state #:confirm-state-p #:make-confirm-state
   #:confirm-state-choice #:confirm-handle-event #:confirm-question #:confirm-yes #:confirm-no
   #:confirm-title #:confirm-chosen-style

   ;; fuzzy matching
   #:fuzzy-match #:fuzzy-filter

   ;; command palette
   #:command-palette #:make-command-palette #:command-palette-title #:command-palette-width
   #:command-palette-height #:command-palette-highlight-style #:palette-state #:palette-state-p
   #:make-palette-state #:palette-state-items #:palette-state-key #:palette-state-input
   #:palette-state-list #:palette-matches #:palette-handle-event

   ;; check box
   #:checkbox #:make-checkbox #:checkbox-label #:checkbox-checked #:checkbox-focused
   #:checkbox-style #:checkbox-focused-style

   ;; radio group
   #:radio-group #:make-radio-group #:radio-group-items #:radio-group-selected
   #:radio-group-focused #:radio-group-style #:radio-group-selected-style
   #:radio-group-focused-style #:radio-group-handle-event

   ;; button
   #:button #:make-button #:button-label #:button-focused #:button-style #:button-focused-style
   #:button-pressed-p

   ;; focus
   #:focus-handle-event

   ;; tree
   #:tree-node #:tree-node-p #:tree-node-label #:tree-node-children #:tree-node-data
   #:tree-state #:tree-state-p #:make-tree-state #:tree-state-roots #:tree-state-selected
   #:tree-open-p #:tree-set-open #:tree-rows #:tree-selected-node #:tree-handle-event
   #:tree-view #:make-tree-view #:tree-view-style #:tree-view-highlight-style

   ;; notices
   #:notice #:notice-p #:notice-text #:notice-kind #:notice-left #:notices #:notices-p
   #:make-notices #:notices-list #:notices-push #:notices-tick
   #:notices-view #:make-notices-view #:notices-view-width

   ;; test backend
   #:test-backend #:test-backend-p #:make-test-backend #:test-backend-from-lines
   #:test-backend-buffer #:test-backend-cursor-visible #:test-backend-lines #:buffer-row-strings
   #:test-backend-scrollback-lines #:test-backend-resize
   #:test-backend-assertion-error #:test-backend-assertion-error-message
   #:test-backend-assert-lines #:test-backend-assert-buffer
   #:test-backend-assert-scrollback-lines #:test-backend-assert-cursor-position

   ;; ANSI backend
   #:ansi-backend #:ansi-backend-p #:make-ansi-backend

   ;; events
   #:key-modifiers #:ensure-key-modifiers #:key-modifier-names #:has-key-modifier-p
   #:+all-key-modifiers+ #:key-code #:key-kind #:mouse-kind #:event #:event-p #:event=
   #:key-event #:key-event-p #:key-event-code #:key-event-modifiers #:key-event-kind
   #:mouse-event #:mouse-event-p #:mouse-event-kind #:mouse-event-button #:mouse-event-column
   #:mouse-event-row #:mouse-event-modifiers
   #:resize-event #:resize-event-p #:resize-event-columns #:resize-event-rows
   #:paste-event #:paste-event-p #:paste-event-text
   #:focus-event #:focus-event-p #:focus-event-gained-p
   #:poll-event #:read-event #:event-source-closed #:event-source-closed-source
   #:queue-event-source #:queue-event-source-p #:make-queue-event-source
   #:queue-event-source-push

   ;; input parser
   #:input-parser #:input-parser-p #:make-input-parser #:parser-feed #:parser-flush
   #:parser-pending-p #:parse-input #:input-mode-string

   ;; terminal and frame
   #:render #:render-stateful #:frame #:frame-p #:frame-buffer #:frame-area #:frame-count
   #:frame-cursor-position #:render-widget #:render-stateful-widget
   #:completed-frame #:completed-frame-buffer #:completed-frame-area #:completed-frame-count
   #:terminal #:terminal-p #:make-terminal #:terminal-backend #:terminal-viewport
   #:terminal-viewport-area #:terminal-last-known-area #:terminal-frame-count
   #:terminal-current-buffer #:terminal-previous-buffer #:terminal-size #:terminal-resize
   #:terminal-autoresize #:terminal-flush #:draw #:insert-before #:leave-terminal
   #:with-terminal

   ;; conditions and restarts
   #:tuilisp-error #:terminal-too-small #:terminal-too-small-required
   #:terminal-too-small-actual #:require-minimum-size #:render-too-small-message
   #:widget-render-error #:widget-render-error-widget #:widget-render-error-area
   #:widget-render-error-cause #:*render-guard* #:render-guarded #:render-error-placeholder
   #:render-error-panel #:condition-message

   ;; declarative macros
   #:with-layout #:ensure-area #:compose-style #:with-styles #:define-style #:styled
   #:widget #:described-object #:define-widget #:declared-slot-names
   #:model #:define-app #:app-init #:app-update #:app-view #:app-minimum-size
   #:app-subscriptions #:key-case #:key-event-matches-p
   ;; restart names
   #:use-minimum-size #:wait-for-resize #:skip-widget #:render-placeholder #:retry))
