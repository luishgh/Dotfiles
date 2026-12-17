(define-module (guix-home services desktop)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home services xdg)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages wm)
  #:use-module (gnu packages emacs-xyz)
  #:use-module (gnu packages gnome) ;; libnotify
  #:use-module (gnu packages lisp)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages certs)
  #:use-module (gnu packages package-management)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages ssh)
  #:use-module (gnu packages terminals)
  #:use-module (gnu packages chromium)
  #:use-module (gnu packages gnuzilla)
  #:use-module (gnu packages web-browsers)
  #:use-module (gnu packages ebook)
  #:use-module (gnu packages pdf)
  #:use-module (gnu packages video)
  #:use-module (gnu packages password-utils)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages fonts)
  #:use-module (gnu packages virtualization)
  #:use-module (gnu packages bittorrent)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages aspell)
  #:use-module (gnu packages linux)

  #:use-module (nongnu packages mozilla)

  #:use-module (guix-home utils)

  #:export (home-desktop-service-type))

(define (home-desktop-profile-service config)
  (list ;; Utilities
        xdg-utils
        ncurses ;; for prompt colors
        zip unzip
        neofetch
        stow
        openssh
        alacritty
        foot
        flatpak
        transmission
        curl
        nss-certs
        light
        bash-completion

        ;; Browsers
        firefox
        qutebrowser
        ;; nyxt

        ;; DE Suite
        calibre
        zathura zathura-pdf-mupdf
        mpv
        aspell
        aspell-dict-en
        aspell-dict-pt-br

        ;; Notifications
        dunst
        libnotify

        ;; Credentials management
        password-store
        pinentry
        gnupg
        browserpass-native

        ;; Fonts
        font-google-noto
        font-google-noto-emoji
        font-iosevka-aile
        font-jetbrains-mono

        ;; Virtualization
        virt-manager))

(define (home-desktop-files-service config)
  (list (list ".config/dunst/dunstrc"
              (local-file "../files/dunstrc"))))

(define (home-desktop-xdg-mime-applications-service config)
  (home-xdg-mime-applications-configuration
   (default '(;; Web browser
              (text/html . firefox.desktop)
              (application/xhtml+xml . firefox.desktop)
              (x-scheme-handler/http . firefox.desktop)
              (x-scheme-handler/https . firefox.desktop)
              (x-scheme-handler/about . firefox.desktop)
              (x-scheme-handler/unknown . firefox.desktop)

              (application/x-bittorrent . transmission.desktop)
              (application/x-pdf . org.pwmt.zathura.desktop)
              (application/pdf . org.pwmt.zathura.desktop)
              (video/mp4 . mpv.desktop)
              (x-scheme-handler/magnet . transmission.desktop)))
   (desktop-entries
    (list (xdg-desktop-entry
           (file "transmission")
           (name "Bittorent client")
           (type 'application)
           (config
            '((exec . "transmission-remote -a %U"))))))))

(define home-desktop-service-type
  (service-type (name 'home-desktop)
                (description "Install and configure Desktop Environment")
                (extensions
                 (list (service-extension
                        home-profile-service-type
                        home-desktop-profile-service)
                       (service-extension
                        home-files-service-type
                        home-desktop-files-service)
                       (service-extension
                        home-environment-variables-service-type
                        (const '(("BROWSER" . "firefox"))))
                       (service-extension
                        home-xdg-mime-applications-service-type
                        home-desktop-xdg-mime-applications-service)))
                (default-value #f)))
