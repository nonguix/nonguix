;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2019 Alex Griffin <a@ajgrf.com>
;;; Copyright © 2019 Pierre Neidhardt <mail@ambrevar.xyz>
;;; Copyright © 2022 Jonathan Brielmaier <jonathan.brielmaier@web.de>
;;; Copyright © 2024-2026 Hilton Chain <hako@ultrarare.space>

;; Generate a bootable image (e.g. for USB sticks, etc.) with:
;; $ guix system image --image-type=iso9660 nongnu/system/install.scm

(define-module (nongnu system install)
  #:use-module (guix channels)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (nonguix channels)
  #:use-module (guix scripts pull)
  #:use-module (gnu system)
  #:use-module (gnu system install)
  #:use-module (gnu system locale)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu packages base)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages package-management)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages vim)
  #:use-module (gnu packages zile)
  #:use-module (nongnu packages linux)
  #:export (installation-os-nonfree))

(define installation-os-guix-package
  (let ((channels
         (or (and=> (getenv "INSTALLATION_OS_CHANNELS")
                    (lambda (file)
                      (channel-list `((channel-file . ,file)))))
             (append %default-channels
                     %nonguix-channels))))
    (package
      ;; NOTE: Building `guix-for-channels' takes a long time, use it for the
      ;; installation image only.
      (inherit (guix-for-channels channels))
      ;; These dependencies are required by the installer.
      (propagated-inputs (package-propagated-inputs guix)))))

(define installation-os-base
  (make-installation-os
   ;; Adapted from `etc/teams/release/artifacts-manifest.scm' usage.
   ;; TODO: Support specifying system via environment variable.
   #:efi-only? (target-aarch64?)))

(define installation-os-nonfree
  (operating-system
    (inherit installation-os-base)
    (kernel linux)
    (firmware
     (append (list linux-firmware)
             (operating-system-firmware installation-os-base)))
    (packages
     (append (list curl git neovim zile)
             (operating-system-packages installation-os-base)))
    (services
     (append (list (simple-service 'nonguix-setup guix-service-type
                     (guix-extension
                       (channels %nonguix-channels)
                       (authorized-keys %nonguix-keys)
                       ;; NOTE: `cache-cdn' is experimental, for now use it by
                       ;; default for the installation image only.
                       (substitute-urls (list "https://cache-cdn.guix.moe"))))

                   ;; Modified from `%installation-services', with our own
                   ;; examples.
                   (simple-service 'configuration-template etc-service-type
                     `(("configuration" ,(local-file "examples" #:recursive? #t))))

                   (service gc-root-service-type
                     (append
                      (list (load "examples/bare-bones.tmpl")
                            (libc-utf8-locales-for-target)
                            texinfo
                            guile-3.0)
                      %default-locale-libcs)))
             (modify-services
                 (parameterize ((current-guix-package installation-os-guix-package))
                   (operating-system-user-services installation-os-base))
               (delete (@@ (gnu system install) configuration-template-service-type))
               (delete gc-root-service-type))))))

installation-os-nonfree
