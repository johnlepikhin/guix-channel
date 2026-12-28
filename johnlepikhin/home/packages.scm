;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2022, 2026 Evgenii Lepikhin <johnlepikhin@gmail.com>
;;;
;;; This file is not part of GNU Guix.
;;;
;;; GNU Guix is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; GNU Guix is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with GNU Guix.  If not, see <http://www.gnu.org/licenses/>.

(define-module (johnlepikhin home packages)
  #:use-module (gnu packages)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages android)
  #:use-module (gnu packages aspell)
  #:use-module (gnu packages audio)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bittorrent)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages check)
  #:use-module (gnu packages chromium)
  #:use-module (gnu packages code)
  #:use-module (gnu packages commencement)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages coq)
  #:use-module (gnu packages cpio)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages docker)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages emacs)
  #:use-module (gnu packages emacs-xyz)
  #:use-module (gnu packages file)
  #:use-module (gnu packages fonts)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages geo)
  #:use-module (gnu packages gimp)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gnome-xyz)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages haskell)
  #:use-module (gnu packages haskell-apps)
  #:use-module (gnu packages haskell-xyz)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-viewers)
  #:use-module (gnu packages inkscape)
  #:use-module (gnu packages libreoffice)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages lsof)
  #:use-module (gnu packages m4)
  #:use-module (gnu packages mail)
  #:use-module (gnu packages markup)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages messaging)
  #:use-module (gnu packages moreutils)
  #:use-module (gnu packages music)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages node)
  #:use-module (gnu packages ocr)
  #:use-module (gnu packages package-management)
  #:use-module (gnu packages package-management)
  #:use-module (gnu packages password-utils)
  #:use-module (gnu packages pulseaudio)
  #:use-module (gnu packages pv)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages rdesktop)
  #:use-module (gnu packages rsync)
  #:use-module (gnu packages rust-apps)
  #:use-module (gnu packages terminals)
  #:use-module (gnu packages tex)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages unicode)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages video)
  #:use-module (gnu packages vim)
  #:use-module (gnu packages virtualization)
  #:use-module (gnu packages vnc)
  #:use-module (gnu packages web)
  #:use-module (gnu packages window-management)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xorg)
  #:use-module (johnlepikhin home bash)
  #:use-module (johnlepikhin home ssh)
  #:use-module (johnlepikhin packages apcalc)
  #:use-module (johnlepikhin packages dbeaver)
  #:use-module (johnlepikhin packages convco)
  #:use-module (johnlepikhin packages git-sync)
  #:use-module (johnlepikhin packages imdu)
  #:use-module (johnlepikhin packages oping)
  #:use-module (johnlepikhin packages org-merge)
  #:use-module (johnlepikhin packages prettier)
  #:use-module (johnlepikhin packages puppet-lint)
  #:use-module (johnlepikhin packages ripsecrets)
  #:use-module (johnlepikhin packages rpm-spec-tool)
  #:use-module (johnlepikhin packages rust-nightly)
  #:use-module (johnlepikhin packages scrcpy)
  #:use-module (johnlepikhin packages shadowplay)
  #:use-module (johnlepikhin packages mikrotik-winbox)
  ;; #:use-module (johnlepikhin packages telegram)
  #:use-module (johnlepikhin packages xidlehook)
  #:use-module (johnlepikhin packages i3im)
  #:use-module (telegram-desktop packages telegram-desktop)
  #:use-module (nongnu packages messaging)
  #:use-module (nongnu packages chrome)
  #:use-module (johnlepikhin packages google-chrome)
  #:export (%devel-cli-tools-packages
            %devel-gui-tools-packages
            %devel-common-tools-packages
            %devel-cli-libs-packages
            %devel-desktop-libs-packages
            %devel-common-libs-packages
            %i3wm-packages
            %xdesktop-packages
            %cli-tools-packages
            %desktop-tools-packages
            %tools-packages
            %devel-other-packages
            %editors-packages
            %mail-packages
            %mapping-packages
            %tex-packages))

;; Usable without a graphical session, e.g. on a headless server.
(define %devel-cli-tools-packages
  (list
   git
   git-lfs
   github-cli
   (list git "send-email")
   (list git "credential-netrc")
   strace
   jq
   lsof
   patchelf
   postgresql
   global
   puppet-lint
   tcpdump
   socat
   nmap
   tesseract-ocr
   tesseract-ocr-tessdata-fast
   leptonica
   coq
   adb
   ;; docker-compose
   python-yamllint
   convco
   prettier
   ripsecrets
   rpm-spec-tool))

(define %devel-gui-tools-packages
  (list dbeaver))

(define %devel-common-tools-packages
  (append %devel-gui-tools-packages %devel-cli-tools-packages))

(define %devel-cli-libs-packages
  (list
   cloc
   liboping
   nss-certs))

(define %devel-desktop-libs-packages
  (list alsa-lib libxcomposite))

(define %devel-common-libs-packages
  (append %devel-desktop-libs-packages %devel-cli-libs-packages))

(define %i3wm-packages
  (list i3-wm
        i3status
        i3im))

(define %xdesktop-packages
  (append
   %i3wm-packages
   (list
    alacritty
    autocutsel
    brightnessctl
    copyq
    dunst
    evince
    feh
    flameshot
    flatpak
    font-google-noto
    font-google-noto-emoji
    font-google-noto-sans-cjk
    geeqie
    gimp
    google-chrome-beta-system-egl
    inkscape
    libfreeaptx
    libreoffice
    markdown ;; required by Emacs Obsidian mode
    mesa-utils
    mplayer
    network-manager-applet
    pasystray
    pavucontrol
    qbittorrent
    qogir-icon-theme
    quaternion
    recordmydesktop
    remmina
    rofi
    simplescreenrecorder
    smplayer
    telegram-desktop
    unicode-emoji
    virt-manager
    xidlehook
    xclip
    xdg-desktop-portal
    xdg-desktop-portal-gtk
    xdg-utils
    xdotool
    xev
    xf86-input-synaptics
    xhost
    xmodmap
    xorg-server ;; provides Xephyr
    xprop
    xrandr
    xrdb
    xset
    xsetroot
    xwininfo
    )))

(define %cli-tools-packages
  (list
   (list isc-bind "utils")
   (make-git-sync "2020-11-09" "aa420e3f9681ce54cb3e2de10bd118f2664621ea" "0wrwmh852a2xjpzsd45fmpg9v1k20fwy5dl7cs5lc5c6k4mhigbi")
   apcalc
   aria2
   aspell
   aspell-dict-en
   aspell-dict-ru
   cpio
   curl
   fd
   ffmpeg
   file
   gnuplot
   graphviz
   grep
   imdu
   moreutils
   netcat
   org-merge
   pigz
   procps
   psmisc
   pv
   pwgen
   ripgrep
   rpm
   rsync
   sed
   sshfs
   unzip
   which
   whois
   xz
   yt-dlp
   zip
   zstd))

;; For a laptop's own hardware and desktop.
(define %desktop-tools-packages
  (list
   blueman
   jmtpfs
   macchanger
   playerctl
   powertop
   scrcpy
   wireshark
   mikrotik-winbox))

(define %tools-packages
  (append %desktop-tools-packages %cli-tools-packages))

(define %devel-other-packages
  (list
   node-lts
   guile-3.0
   emacs-guix
   emacs-geiser
   shellcheck
   rpm
   shadowplay))

(define %editors-packages
  (list
   vim
   emacs-geiser
   emacs-geiser-guile
   emacs-ac-geiser
   emacs-lsp-booster))

(define %mail-packages
  (list))

(define %mapping-packages
  (list
   josm))

;; pdflatex with beamer, Russian and listings: the presentations and the
;; articles exported from Org.
(define %tex-packages
  (list
   texlive-scheme-basic
   texlive-amsfonts
   texlive-adjustbox
   texlive-anysize
   texlive-babel-russian
   texlive-beamer
   texlive-capt-of
   texlive-cm-super
   texlive-cmap
   texlive-collectbox
   texlive-courier
   texlive-cyrillic
   texlive-fancyvrb
   texlive-hyphen-complete
   texlive-lh
   texlive-listings
   texlive-lstaddons
   texlive-microtype
   texlive-pgf
   texlive-ulem
   texlive-wrapfig
   texlive-xcolor))
