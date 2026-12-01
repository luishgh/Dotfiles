(define-module (guix-home services sway)
  #:use-module (guix gexp)

  #:use-module (gnu home services)
  #:use-module (gnu packages wm)
  #:use-module (gnu packages xdisorg)
  #:export (home-sway-service-type))

(define (home-sway-files-service config)
  (list (list ".config/sway/config"
              (local-file "../files/sway-config"))
        (list ".config/sway/swaybar-command.sh"
              (program-file "swaybar-command.sh"
                            #~(system
                               #$(canonicalize-path (string-append
                                                     (getcwd)
                                                     "/files/swaybar-command.sh")))))))

;; bemenu styled after waybar (see .config/waybar/style.css): dark translucent
;; "chips" with the cream foreground, inverted colors on the highlighted entry
;; and a thin cream border like waybar's tooltips.
(define %bemenu-background "#1b1c20d9")  ; @background at 85% opacity
(define %bemenu-foreground "#d8d2c4")    ; @foreground
(define %bemenu-solid-bg   "#1b1c20")
(define %bemenu-warn       "#c95d0f")    ; @warn

(define %bemenu-options
  (list "--fn" "'JetBrainsMono Nerd Font Bold 9'"
        "-p" "'▶'"
        "-b" "-i" "-w" "--fixed-height"
        "-H" "20" "-W" "0.5" "-B" "1" "-R" "2" "--hp" "6"
        ;; prompt (title): inverted, like a focused workspace
        "--tb" %bemenu-foreground "--tf" %bemenu-solid-bg
        ;; filter, normal and alternating entries
        "--fb" %bemenu-background "--ff" %bemenu-foreground
        "--nb" %bemenu-background "--nf" %bemenu-foreground
        "--ab" %bemenu-background "--af" %bemenu-foreground
        ;; highlighted entry: inverted, like a hovered chip
        "--hb" %bemenu-foreground "--hf" %bemenu-solid-bg
        ;; selected (multi-select) entries
        "--sb" %bemenu-background "--sf" %bemenu-warn
        ;; cursor, scrollbar and border
        "--cb" %bemenu-foreground "--cf" %bemenu-foreground
        "--scb" %bemenu-background "--scf" %bemenu-foreground
        "--bdr" "#d8d2c4cc"))

(define (home-sway-environment-variables-service _)
  `(("XDG_CURRENT_DESKTOP" . "sway")
    ("BEMENU_OPTS" . ,(string-join %bemenu-options " "))))

(define home-sway-service-type
  (service-type (name 'home-sway)
                (description "Configure sway.")
                (extensions
                 (list (service-extension
                        home-files-service-type
                        home-sway-files-service)
                       (service-extension
                        home-environment-variables-service-type
                        home-sway-environment-variables-service)
                       (service-extension
                        home-profile-service-type
                        (const (list sway bemenu waybar)))))
                (default-value #f)))
