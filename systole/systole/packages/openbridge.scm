;;
;; Copyright @ 2026 Oslo University Hospital
;;
;; This file is part of SystoleOS.
;;
;; SystoleOS is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later version.
;;
;; SystoleOS is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY;
;; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
;; PURPOSE. See the GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with SystoleOS. If not, see <https://www.gnu.org/licenses/>.
;;

(define-module (systole packages openbridge)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (systole packages node-web))

;;; Commentary:
;;;
;;; OpenBridge, a design system for professional workplaces, as web components
;;; and their Vue wrappers.  Two versions, because the licence differs:
;;;
;;;   openbridge-webcomponents[-vue]-2.0   2.0.0-next.155   Apache 2.0
;;;   openbridge-webcomponents[-vue]-2.1   2.1.1            AGPL 3.0 only
;;;
;;; Evidence for the licence of 2.0.0-next.155, whose archives hold no licence
;;; file:
;;;
;;; - "license": "Apache-2.0" in the package.json of the npm archive, and in
;;;   that of the repository at the commit of the release, 2c98dda;
;;; - LICENSE.TXT (Apache 2.0) at the root of the repository at that commit,
;;;   which these packages install;
;;; - the change to the AGPL is a later commit, 42f09fe of 2026-09-17, and
;;;   npm has "AGPL-3.0-only" from 2.0.0-next.156 on.
;;;
;;; One text disagrees: the README of the repository at 2c98dda announces that
;;; "each new version is licensed under AGPL for the first 6 months".
;;;
;;; 2.1.1 has its licence in LICENSE.txt: AGPL 3.0 only, and Apache 2.0 as
;;; well from 180 days after its publication (2026-11-12), so from 2027-05-11.
;;; Set its licence to both then.
;;;
;;; The archives also hold the font Noto Sans (SIL OFL 1.1) and, in
;;; bundle/openbridge-webcomponents.bundle.js, copies of Lit (BSD-3-Clause),
;;; uPlot, Chart.js and @kurkle/color (Expat).
;;;
;;; Like the packages of (systole packages node-web), these are not built from
;;; source.  The source maps in the archives hold the TypeScript sources.  A
;;; build from the repository needs Vite, Rolldown, the TypeScript compiler,
;;; the custom elements analyzer and forks of the Lit code generators: the
;;; lock file of 2.1.1 lists about 2400 npm packages.
;;;
;;; Code:

(define %home-page "https://www.openbridge.no")

(define %bundled-licenses
  ;; Of the font and of the libraries in bundle/.
  (list license:silofl1.1 license:bsd-3 license:expat))

(define apache-license-of-openbridge-2.0
  (origin
    (method url-fetch)
    (uri (string-append
          "https://raw.githubusercontent.com/Ocean-Industries-Concept-Lab/"
          "openbridge-webcomponents/2c98dda1ac33b2a931bea2532fc78961f097e548/"
          "LICENSE.TXT"))
    (file-name "openbridge-2.0.0-next.155-LICENSE.TXT")
    (sha256
     (base32 "1i6bcivd9m3f3g5hn7p7svnid8dk1gcqybdanp1n5dwmdbm28r4p"))))

(define (with-apache-license base)
  "Return BASE with the licence file that its npm archive lacks."
  (package
    (inherit base)
    (arguments
     (substitute-keyword-arguments (package-arguments base)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'unpack 'add-license
              (lambda _
                (copy-file #$apache-license-of-openbridge-2.0
                           "LICENSE.TXT")))))))))

(define %components-description
  "OpenBridge is an open design system for the user interfaces of professional
workplaces, such as control rooms and ship bridges.  This package has its web
components: buttons, menus, alerts, instruments, charts and icons, with
palettes for day, dusk and night.  They work in any web page, with or without
a framework.")

(define %vue-description
  "This package has Vue 3 wrappers of the web components of the OpenBridge
design system, with typed properties and events.")

(define %license-2.0
  "Licence: Apache 2.0.  You may distribute an application that contains this
package, or offer it as a service, under the terms you choose, if you keep the
licence and the copyright notices.  This is the last version under these terms
from its first day; versions 2.0.0-next.156 and later start under the AGPL.")

(define %license-2.1
  "Licence: GNU Affero General Public License, version 3 only.  A web
application sends this package to the browser of everyone who opens it, so
serving the application distributes the package, just as shipping it does.  You
must then offer the source code of the whole application to its users under the
same licence; if you change the package, that also holds for people who only
use it over a network.  From 2027-05-11, 180 days after its publication, this
version is also available under Apache 2.0.  Until then, use
@code{openbridge-webcomponents-2.0} if you cannot accept these terms.")

(define-public openbridge-webcomponents-2.0
  (with-apache-license
   (npm-package
    #:name "openbridge-webcomponents-2.0"
    #:npm-name "@oicl/openbridge-webcomponents"
    #:version "2.0.0-next.155"
    #:hash (base32 "1lc3hqiang96zbkhh53ibakhsvpzp3n91438q7m91xi55cx5x629")
    #:dependencies (list node-chart-js
                         node-lit
                         node-lit-html
                         node-lit-labs-observers
                         node-lit-localize
                         node-semver
                         node-uplot)
    #:undeclared-dependencies '("lit-html")
    #:home-page %home-page
    #:synopsis "Web components of the OpenBridge design system (Apache 2.0)"
    #:description (string-append %components-description "\n\n" %license-2.0)
    #:license (cons license:asl2.0 %bundled-licenses))))

(define-public openbridge-webcomponents-vue-2.0
  (with-apache-license
   (npm-package
    #:name "openbridge-webcomponents-vue-2.0"
    #:npm-name "@oicl/openbridge-webcomponents-vue"
    #:version "2.0.0-next.155"
    #:hash (base32 "13nh91kgh3x9jhxp5l8mxgw40bbbm01p5by6ijj6b960rap2257r")
    #:dependencies (list node-lit-labs-vue-utils
                         node-vue
                         openbridge-webcomponents-2.0)
    #:home-page %home-page
    #:synopsis "Vue wrappers of the OpenBridge web components (Apache 2.0)"
    #:description (string-append %vue-description "\n\n" %license-2.0)
    #:license license:asl2.0)))

(define-public openbridge-webcomponents-2.1
  (npm-package
   #:name "openbridge-webcomponents-2.1"
   #:npm-name "@oicl/openbridge-webcomponents"
   #:version "2.1.1"
   #:hash (base32 "0grvkhmj617gabs7yqwp2rlv6j2kv763q5qrz6bn16rdviyhlxhn")
   #:dependencies (list node-chart-js
                        node-lit
                        node-lit-html
                        node-lit-labs-observers
                        node-lit-localize
                        node-uplot)
   #:undeclared-dependencies '("lit-html")
   #:home-page %home-page
   #:synopsis "Web components of the OpenBridge design system (AGPL)"
   #:description (string-append %components-description "\n\n" %license-2.1)
   #:license (cons license:agpl3 %bundled-licenses)))

(define-public openbridge-webcomponents-vue-2.1
  (npm-package
   #:name "openbridge-webcomponents-vue-2.1"
   #:npm-name "@oicl/openbridge-webcomponents-vue"
   #:version "2.1.1"
   #:hash (base32 "1vjabvmfp2iv28d5h27wvr6dvf9hpzw5m0rqgjlcmrzbyxmy7f26")
   #:dependencies (list node-lit-labs-vue-utils
                        node-vue
                        openbridge-webcomponents-2.1)
   #:home-page %home-page
   #:synopsis "Vue wrappers of the OpenBridge web components (AGPL)"
   #:description (string-append %vue-description "\n\n" %license-2.1)
   #:license license:agpl3))
