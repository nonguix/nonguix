;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Hilton Chain <hako@ultrarare.space>

(define-module (nonguix channels)
  #:use-module (guix channels)
  #:use-module (guix gexp)
  #:export (%nonguix-channels
            %nonguix-keys
            %nonguix-substitute-urls))

(define %nonguix-channels
  (list (channel
          (name 'nonguix)
          (url "https://gitlab.com/nonguix/nonguix")
          (introduction
           (make-channel-introduction
            "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
            (openpgp-fingerprint
             "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))))

(define %nonguix-keys
  (list (plain-file "nuporta.pub" "(public-key (ecc (curve Ed25519)
(q #C1FD53E5D4CE971933EC50C9F307AE2171A2D3B52C804642A7A35F84F3A4EA98#)))")))

(define %nonguix-substitute-urls
  (list "https://substitutes.nonguix.org"))
