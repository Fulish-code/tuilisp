;;;; tests/color.lisp
;;;;
;;;; Ported from ratatui-core/src/style/color.rs. The HSL/HSLuv conversions (Ratatui's optional
;;;; "palette" feature) and serde are not ported.

(in-package #:tuilisp/tests)

(def-suite color :in tuilisp)
(in-suite color)

(test color-from-u32
  (is (equalp (rgb 0 0 0) (color-from-u32 #x000000)))
  (is (equalp (rgb 255 0 0) (color-from-u32 #xFF0000)))
  (is (equalp (rgb 0 255 0) (color-from-u32 #x00FF00)))
  (is (equalp (rgb 0 0 255) (color-from-u32 #x0000FF)))
  (is (equalp (rgb 255 255 255) (color-from-u32 #xFFFFFF))))

(test color-from-rgb-string
  (is (equalp (rgb 255 0 0) (parse-color "#FF0000"))))

(test color-from-indexed-string
  (is (equalp (indexed 10) (parse-color "10"))))

(test color-from-ansi-name
  (do-cases ((input expected)
             ("reset" :reset) ("black" :black) ("red" :red) ("green" :green)
             ("yellow" :yellow) ("blue" :blue) ("magenta" :magenta) ("cyan" :cyan)
             ("gray" :gray) ("darkgray" :dark-gray) ("lightred" :light-red)
             ("lightgreen" :light-green) ("lightyellow" :light-yellow)
             ("lightblue" :light-blue) ("lightmagenta" :light-magenta)
             ("lightcyan" :light-cyan) ("white" :white)
             ;; aliases
             ("lightblack" :dark-gray) ("lightwhite" :white) ("lightgray" :white)
             ;; silver = grey = gray
             ("grey" :gray) ("silver" :gray)
             ;; spaces, dashes and underscores are ignored
             ("light black" :dark-gray) ("light white" :white) ("light gray" :white)
             ("light-black" :dark-gray) ("light-white" :white) ("light-gray" :white)
             ("light_black" :dark-gray) ("light_white" :white) ("light_gray" :white)
             ;; bright = light
             ("bright-black" :dark-gray) ("bright-white" :white)
             ("brightblack" :dark-gray) ("brightwhite" :white))
    (is (eq expected (parse-color input)) "~S should parse as ~S" input expected)))

(test color-from-invalid-strings
  (dolist (bad '("invalid_color"   ; not a color string
                 "abcdef0"         ; 7 chars is not a color
                 " bcdefa"         ; doesn't start with a '#'
                 "#abcdef00"       ; too many chars
                 "#1🦀2"           ; not hex
                 "resets"          ; typo
                 "lightblackk"     ; typo
                 "256"))           ; out of range for an index
    (is (null (parse-color bad)) "~S should not parse" bad)
    (signals color-parse-error (ensure-color bad))))

(test color-display
  (do-cases ((color expected)
             (:black "Black") (:red "Red") (:green "Green") (:yellow "Yellow")
             (:blue "Blue") (:magenta "Magenta") (:cyan "Cyan") (:gray "Gray")
             (:dark-gray "DarkGray") (:light-red "LightRed") (:light-green "LightGreen")
             (:light-yellow "LightYellow") (:light-blue "LightBlue")
             (:light-magenta "LightMagenta") (:light-cyan "LightCyan") (:white "White")
             ((indexed 10) "10") ((rgb 255 0 0) "#FF0000") (:reset "Reset"))
    (is (string= expected (color-string color)))))

(test color-display-round-trips
  ;; what Ratatui serializes, it can parse back
  (dolist (color (list :black :light-green :reset (indexed 42) (rgb 0 255 0)))
    (is (equalp color (parse-color (color-string color))))))

(test color-from-sequences
  (is (equalp (rgb 123 45 67) (ensure-color '(123 45 67))))
  (is (equalp (rgb 89 76 54) (ensure-color #(89 76 54))))
  (is (equalp (rgb 10 20 30) (ensure-color '(10 20 30 255))))
  (is (equalp (rgb 200 150 100) (ensure-color #(200 150 100 0)))))

(test color-designators
  (is (eq :red (ensure-color :red)))
  (is (eq :dark-gray (ensure-color "Dark Gray")))
  (is (equalp (rgb 255 136 0) (ensure-color "#ff8800")))
  (signals type-error (ensure-color :not-a-color))
  (signals type-error (ensure-color 3.5)))

(test color-printing
  (is (string= "#FF0000" (princ-to-string (rgb 255 0 0))))
  (is (string= "#<RGB #FF0000>" (prin1-to-string (rgb 255 0 0))))
  (is (string= "#<INDEXED 10>" (prin1-to-string (indexed 10)))))

(test palettes
  (is (equalp (color-from-u32 #x64748b) (tailwind :slate 500)))
  (is (equalp (color-from-u32 #x64748b) (tailwind :slate)))
  (is (equalp (color-from-u32 #x020617) (tailwind :slate 950)))
  (is (equalp (color-from-u32 #xF44336) (material :red)))
  (is (equalp (color-from-u32 #xFF5252) (material :red :a200)))
  (is (equalp (color-from-u32 #x3E2723) (material :brown 900)))
  (is (equalp (rgb 0 0 0) (tailwind :black)))
  (is (equalp (rgb 255 255 255) (material :white)))
  (signals error (material :brown :a200))
  (signals error (tailwind :no-such-palette)))
