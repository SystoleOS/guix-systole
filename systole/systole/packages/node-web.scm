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

(define-module (systole packages node-web)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system node)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:export (npm-package))

;;; Commentary:
;;;
;;; JavaScript libraries for web applications, taken from the npm registry.
;;;
;;; NOTHING HERE IS BUILT FROM SOURCE.  Each package unpacks the archive its
;;; authors publish on npm, which holds the files their own build made.  The
;;; archives are pinned by hash.  Building them would need the TypeScript
;;; compiler and the bundlers, which are not in Guix.
;;;
;;; The versions are those of the lock file of OpenBridge 2.1.1
;;; (package-lock.json at commit 1cdbbdd), the combination its authors test;
;;; they satisfy the version ranges of every package of this module.
;;;
;;; The method is that of <https://github.com/OUH-MESHLab/guix-openclaw>.
;;; Its note on npm 11 ("Exit handler never called!") is about `npm install'
;;; in the `configure' phase, which these packages do not need.
;;;
;;; Code:

(define* (npm-package #:key name npm-name version hash (dependencies '())
                      (undeclared-dependencies '())
                      home-page synopsis description license)
  "Return a package that installs the archive NPM-NAME VERSION of the npm
registry, whose sha256 is HASH, under lib/node_modules.  DEPENDENCIES are the
packages of its npm dependencies: npm links them into its node_modules, so
Node.js and bundlers find them without any search path.

UNDECLARED-DEPENDENCIES are the npm names of those packages among DEPENDENCIES
that the archive imports but does not list in its package.json.  That works
where npm puts all packages in one directory; here it has to be declared."
  ;; Renamed because the fields of the package record have the same names.
  (let ((name* name) (version* version) (home-page* home-page)
        (synopsis* synopsis) (description* description) (license* license))
    (package
      (name name*)
      (version version*)
      (source
       (origin
         (method url-fetch)
         (uri (string-append "https://registry.npmjs.org/" npm-name "/-/"
                             (basename npm-name) "-" version ".tgz"))
         (file-name (string-append name "-" version ".tgz"))
         (sha256 hash)))
      (build-system node-build-system)
      (arguments
       (list
        #:tests? #f                     ;npm archives come without their tests
        #:modules '((guix build node-build-system)
                    (guix build json-utils)
                    (guix build utils)
                    (ice-9 match))
        #:phases
        #~(modify-phases %standard-phases
            ;; The files are built already: nothing to configure or build.
            (delete 'configure)
            (delete 'build)
            ;; Drop them before `patch-dependencies', which would turn the
            ;; optional peer dependencies into dependencies.
            (add-before 'patch-dependencies 'drop-dev-dependencies
              (lambda _
                (modify-json "package.json" (delete-dev-dependencies))))
            (add-before 'patch-dependencies 'declare-dependencies
              (lambda _
                (modify-json
                 "package.json"
                 (lambda (meta)
                   (assoc-set! meta "dependencies"
                               (append
                                (or (assoc-ref meta "dependencies") '())
                                (map (lambda (name) (cons name "*"))
                                     '#$undeclared-dependencies)))))))
            ;; The archive holds what `npm pack' selected, so pack all of it.
            ;; Asking npm again takes a minute for the Vue wrappers, whose
            ;; package.json has thousands of file patterns.
            (replace 'repack
              (lambda _
                (invoke "tar" "--sort=name"
                        (string-append "--mtime=@"
                                       (getenv "SOURCE_DATE_EPOCH"))
                        "--owner=0" "--group=0" "--numeric-owner"
                        "-czf" "../package.tgz" ".")))
            (add-after 'install 'check-dependencies
              (lambda _
                ;; A dependency npm did not link would only be missed by the
                ;; users of the package.
                (let* ((directory (string-append #$output "/lib/node_modules/"
                                                 #$npm-name))
                       (meta (call-with-input-file
                                 (string-append directory "/package.json")
                               (@ (json) json->scm))))
                  (for-each
                   (match-lambda
                     ((dependency . _)
                      (unless (file-exists?
                               (string-append directory "/node_modules/"
                                              dependency "/package.json"))
                        (error "npm dependency not installed" dependency))))
                   (or (assoc-ref meta "dependencies") '()))))))))
      (inputs dependencies)
      (home-page home-page*)
      (synopsis synopsis*)
      (description
       (string-append description* "

This package installs the files published on npm, which its authors built; it
is not built from source."))
      (license license*))))

(define-public node-lit-labs-ssr-dom-shim
  (npm-package
   #:name "node-lit-labs-ssr-dom-shim"
   #:npm-name "@lit-labs/ssr-dom-shim"
   #:version "1.6.0"
   #:hash (base32 "141k1xp076kxl9dnk4mvbimsbmrwkk06xdvs2m4j05nnr37rn9g5")
   #:home-page "https://github.com/lit/lit/tree/main/packages/labs/ssr-dom-shim"
   #:synopsis "Minimal DOM interfaces to load Lit outside a browser"
   #:description
   "This package has small stand-ins for DOM interfaces such as
@code{HTMLElement} and @code{customElements}, so that modules that define Lit
components can be loaded in Node.js."
   #:license license:bsd-3))

(define-public node-lit-reactive-element
  (npm-package
   #:name "node-lit-reactive-element"
   #:npm-name "@lit/reactive-element"
   #:version "2.1.2"
   #:hash (base32 "1rbmaxaxvf1zqlywvw4q9qydf5y0ngnm2b1mmgz7zz44aagg5nhz")
   #:dependencies (list node-lit-labs-ssr-dom-shim)
   #:home-page "https://lit.dev/"
   #:synopsis "Base class of web components with reactive properties"
   #:description
   "ReactiveElement is a small base class for web components
that update when their properties change.  Lit is built on it."
   #:license license:bsd-3))

(define-public node-types-trusted-types
  (npm-package
   #:name "node-types-trusted-types"
   #:npm-name "@types/trusted-types"
   #:version "2.0.7"
   #:hash (base32 "1ls194209pvkk4i1hrbwn60jw572x5396nzlgi9gjifbkdnisli8")
   #:home-page "https://github.com/DefinitelyTyped/DefinitelyTyped/tree/master/types/trusted-types"
   #:synopsis "TypeScript declarations of the Trusted Types API"
   #:description
   "This package has the TypeScript declarations of the Trusted
Types browser API.  It holds no code."
   #:license license:expat))

(define-public node-lit-html
  (npm-package
   #:name "node-lit-html"
   #:npm-name "lit-html"
   #:version "3.3.3"
   #:hash (base32 "1sx08z26lpirawl80k01ldn9lqg9iqmdnj4fxqpkcz1jlqw4205f")
   #:dependencies (list node-types-trusted-types)
   #:home-page "https://lit.dev/"
   #:synopsis "HTML templates in JavaScript"
   #:description
   "lit-html renders HTML templates written as JavaScript
template literals, and updates only the parts that changed."
   #:license license:bsd-3))

(define-public node-lit-element
  (npm-package
   #:name "node-lit-element"
   #:npm-name "lit-element"
   #:version "4.2.2"
   #:hash (base32 "0bhn9c98dmn6lz3j6s7vv77s6a5vrbwvr72w8c9fj31gklvh8q23")
   #:dependencies (list node-lit-labs-ssr-dom-shim
                        node-lit-reactive-element
                        node-lit-html)
   #:home-page "https://lit.dev/"
   #:synopsis "Base class of web components rendered with lit-html"
   #:description
   "LitElement joins the reactive properties of ReactiveElement
and the templates of lit-html in one base class for web components."
   #:license license:bsd-3))

(define-public node-lit
  (npm-package
   #:name "node-lit"
   #:npm-name "lit"
   #:version "3.3.3"
   #:hash (base32 "0kgx94cwg1w86s79rbr6z175a3qaibas7l5g87y5wb9yssydby4j")
   #:dependencies (list node-lit-reactive-element
                        node-lit-element
                        node-lit-html)
   #:home-page "https://lit.dev/"
   #:synopsis "Library to write web components"
   #:description
   "Lit is a small library to write web components, with
reactive properties, scoped styles and declarative templates."
   #:license license:bsd-3))

(define-public node-lit-localize
  (npm-package
   #:name "node-lit-localize"
   #:npm-name "@lit/localize"
   #:version "0.12.2"
   #:hash (base32 "11pxs8j25pf75w30g22bq5d3w2ajbqc03cy9lv1k5yd5dyr5mvas")
   #:dependencies (list node-lit)
   #:home-page "https://github.com/lit/lit/tree/main/packages/localize"
   #:synopsis "Localize applications made with Lit"
   #:description
   "This library translates the strings and templates of
applications and components made with Lit, at run time or at build time."
   #:license license:bsd-3))

(define-public node-lit-labs-observers
  (npm-package
   #:name "node-lit-labs-observers"
   #:npm-name "@lit-labs/observers"
   #:version "2.1.0"
   #:hash (base32 "1wrja8jzx2cdc8qf7a2wncq0zr2x96lvikjhw1xjmqyv1a2cf54a")
   #:dependencies (list node-lit-html
                        node-lit-reactive-element)
   #:undeclared-dependencies '("lit-html")
   #:home-page "https://lit.dev/"
   #:synopsis "Reactive controllers for the observers of the browser"
   #:description
   "This package has Lit controllers for the observer objects
of the browser, such as @code{ResizeObserver} and @code{IntersectionObserver}."
   #:license license:bsd-3))

(define-public node-uplot
  (npm-package
   #:name "node-uplot"
   #:npm-name "uplot"
   #:version "1.6.32"
   #:hash (base32 "0g8knm8bl5kv1jrg46isxrhwhyf61x5k3hf8m0z8wr95wj8q32jb")
   #:home-page "https://github.com/leeoniya/uPlot"
   #:synopsis "Small, fast charts of time series"
   #:description
   "uPlot draws time series, lines, areas, bars and OHLC charts
on a canvas.  It is made to be small and fast with many points."
   #:license license:expat))

(define-public node-kurkle-color
  (npm-package
   #:name "node-kurkle-color"
   #:npm-name "@kurkle/color"
   #:version "0.3.4"
   #:hash (base32 "0dry0j2xxyzv4akrla9kqfpgw1s17pmab8qslkgkvg84xc86y1rm")
   #:home-page "https://github.com/kurkle/color"
   #:synopsis "Parse and convert CSS colors"
   #:description
   "This library parses, manipulates and converts CSS colors. 
Chart.js uses it."
   #:license license:expat))

(define-public node-chart-js
  (npm-package
   #:name "node-chart-js"
   #:npm-name "chart.js"
   #:version "4.5.1"
   #:hash (base32 "0yik3hyrgal0blx0dsn5jvh9fqh6zdnh0cmvmahcfyj5d22djh7m")
   #:dependencies (list node-kurkle-color)
   #:home-page "https://www.chartjs.org"
   #:synopsis "Charts for web pages, drawn on a canvas"
   #:description
   "Chart.js draws line, bar, pie, radar, scatter and other
charts on an HTML canvas, with animation and interaction."
   #:license license:expat))

(define-public node-semver
  (npm-package
   #:name "node-semver"
   #:npm-name "semver"
   #:version "7.8.5"
   #:hash (base32 "0pbx2afqpl5na8j25kgz496g6wrfaggrasrkj745fz8d63a4al6q")
   #:home-page "https://github.com/npm/node-semver"
   #:synopsis "Semantic version parser used by npm"
   #:description
   "This package parses, compares and matches semantic versions
and version ranges, the way npm does."
   #:license license:isc))

(define-public node-babel-helper-string-parser
  (npm-package
   #:name "node-babel-helper-string-parser"
   #:npm-name "@babel/helper-string-parser"
   #:version "7.29.7"
   #:hash (base32 "09yizqbgb57pdbyxv284bzjrdwn4s6qsc2q6fdwiimq0sgn6ai8j")
   #:home-page "https://babel.dev/docs/en/next/babel-helper-string-parser"
   #:synopsis "Parse the escapes of JavaScript string literals"
   #:description
   "This helper of the Babel compiler parses the contents of
JavaScript string literals and their escape sequences."
   #:license license:expat))

(define-public node-babel-helper-validator-identifier
  (npm-package
   #:name "node-babel-helper-validator-identifier"
   #:npm-name "@babel/helper-validator-identifier"
   #:version "7.29.7"
   #:hash (base32 "07ywjzwh0xw22zazdw2bzckllvr929ypkpg5slrb46szqi5r0cbs")
   #:home-page "https://github.com/babel/babel"
   #:synopsis "Validate JavaScript identifiers and keywords"
   #:description
   "This helper of the Babel compiler tells whether a string is
a valid JavaScript identifier, keyword or reserved word."
   #:license license:expat))

(define-public node-babel-types
  (npm-package
   #:name "node-babel-types"
   #:npm-name "@babel/types"
   #:version "7.29.8"
   #:hash (base32 "1pk9h0lyg8smbg96jh2snwp5wx0qynjwb29yy0bi9zjmjg84wjji")
   #:dependencies (list node-babel-helper-string-parser
                        node-babel-helper-validator-identifier)
   #:home-page "https://babel.dev/docs/en/next/babel-types"
   #:synopsis "Create and inspect Babel syntax trees"
   #:description
   "This package has functions to create, check and convert the
nodes of the syntax trees that the Babel compiler works on."
   #:license license:expat))

(define-public node-babel-parser
  (npm-package
   #:name "node-babel-parser"
   #:npm-name "@babel/parser"
   #:version "7.29.9"
   #:hash (base32 "0hycali5p8hlash6a6q620niw4myggsizkr9qgi0h30yafy9yfwg")
   #:dependencies (list node-babel-types)
   #:home-page "https://babel.dev/docs/en/next/babel-parser"
   #:synopsis "JavaScript parser of the Babel compiler"
   #:description
   "The Babel parser turns JavaScript, including JSX, Flow and
TypeScript syntax, into a syntax tree."
   #:license license:expat))

(define-public node-vue-shared
  (npm-package
   #:name "node-vue-shared"
   #:npm-name "@vue/shared"
   #:version "3.5.43"
   #:hash (base32 "1a3hgjl59d9czyp63a5r43c5vb14n21p1yvlal8ixc247y34z6vm")
   #:home-page "https://github.com/vuejs/core/tree/main/packages/shared"
   #:synopsis "Functions shared by the packages of Vue"
   #:description
   "This package has internal functions that the packages of
Vue share."
   #:license license:expat))

(define-public node-entities
  (npm-package
   #:name "node-entities"
   #:npm-name "entities"
   #:version "7.0.1"
   #:hash (base32 "1843sjzia0074bh93aighhlnhz6p8bx12h3i742dm7psg4m7wjsm")
   #:home-page "https://github.com/fb55/entities"
   #:synopsis "Encode and decode XML and HTML entities"
   #:description
   "This library encodes and decodes the character entities of
XML and HTML."
   #:license license:bsd-2))

(define-public node-estree-walker
  (npm-package
   #:name "node-estree-walker"
   #:npm-name "estree-walker"
   #:version "2.0.2"
   #:hash (base32 "0n1wn3ii6q3dcjy2sbsawsysgyad1hlijhb3as6mdid977jk2a9h")
   #:home-page "https://github.com/Rich-Harris/estree-walker"
   #:synopsis "Walk through an ESTree syntax tree"
   #:description
   "This library visits the nodes of a JavaScript syntax tree
in the ESTree format."
   #:license license:expat))

(define-public node-source-map-js
  (npm-package
   #:name "node-source-map-js"
   #:npm-name "source-map-js"
   #:version "1.2.1"
   #:hash (base32 "0ls8kncpxm2wxd4da6b1jrx1hyajjlx8rjyq34ra91x4zkwsc9pi")
   #:home-page "https://github.com/7rulnik/source-map-js"
   #:synopsis "Generate and read source maps"
   #:description
   "This library generates and reads JavaScript source maps. 
It is a fork of source-map 0.6 without WebAssembly."
   #:license license:bsd-3))

(define-public node-vue-compiler-core
  (npm-package
   #:name "node-vue-compiler-core"
   #:npm-name "@vue/compiler-core"
   #:version "3.5.43"
   #:hash (base32 "0dspbw9lxfkv8ign04qajihp0yni8f0g4pfb2n52d6gff3i77dbh")
   #:dependencies (list node-babel-parser
                        node-vue-shared
                        node-entities
                        node-estree-walker
                        node-source-map-js)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/compiler-core"
   #:synopsis "Platform-independent template compiler of Vue"
   #:description
   "This package is the part of the Vue template compiler that
does not depend on the browser."
   #:license license:expat))

(define-public node-vue-compiler-dom
  (npm-package
   #:name "node-vue-compiler-dom"
   #:npm-name "@vue/compiler-dom"
   #:version "3.5.43"
   #:hash (base32 "1ils7y29cm05d3jknz5salya3ra7m7c20hxdazr27sl4sfd01vva")
   #:dependencies (list node-vue-compiler-core
                        node-vue-shared)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/compiler-dom"
   #:synopsis "Template compiler of Vue for the browser"
   #:description
   "This package compiles Vue templates into render functions
for the browser."
   #:license license:expat))

(define-public node-vue-compiler-ssr
  (npm-package
   #:name "node-vue-compiler-ssr"
   #:npm-name "@vue/compiler-ssr"
   #:version "3.5.43"
   #:hash (base32 "0g5r7v7hyriv907lfpbs8ss5y8fcjqr9hxwwxmkchjvfbgw8hglw")
   #:dependencies (list node-vue-compiler-dom
                        node-vue-shared)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/compiler-ssr"
   #:synopsis "Template compiler of Vue for servers"
   #:description
   "This package compiles Vue templates into functions that
render HTML on a server."
   #:license license:expat))

(define-public node-jridgewell-sourcemap-codec
  (npm-package
   #:name "node-jridgewell-sourcemap-codec"
   #:npm-name "@jridgewell/sourcemap-codec"
   #:version "1.6.0"
   #:hash (base32 "09byp689l93cv026g48vy9n9hz9g4xi8cbzzp00psd4cmzv3a2pk")
   #:home-page "https://github.com/jridgewell/sourcemaps/tree/main/packages/sourcemap-codec"
   #:synopsis "Encode and decode source map mappings"
   #:description
   "This package encodes and decodes the @code{mappings} field
of JavaScript source maps."
   #:license license:expat))

(define-public node-magic-string
  (npm-package
   #:name "node-magic-string"
   #:npm-name "magic-string"
   #:version "0.30.21"
   #:hash (base32 "0vv5mh4rnr83gnpd0kkspy1c810f4mfkczrjry64x96wcwjpcjgs")
   #:dependencies (list node-jridgewell-sourcemap-codec)
   #:home-page "https://github.com/Rich-Harris/magic-string"
   #:synopsis "Edit source code and keep its source map"
   #:description
   "This library makes small changes to a string of source code
and generates the matching source map."
   #:license license:expat))

(define-public node-nanoid
  (npm-package
   #:name "node-nanoid"
   #:npm-name "nanoid"
   #:version "3.3.19"
   #:hash (base32 "0j9q63f35zacfbq2ck4697h60yjfj30xami30nh1y26mwdqindsf")
   #:home-page "https://github.com/ai/nanoid"
   #:synopsis "Generator of short unique identifiers"
   #:description
   "Nano ID makes short random identifiers that are safe to use
in a URL."
   #:license license:expat))

(define-public node-picocolors
  (npm-package
   #:name "node-picocolors"
   #:npm-name "picocolors"
   #:version "1.1.1"
   #:hash (base32 "1nc2z3w16wpz2840srcwyxd747khwfvh66yigyrpwywn0wldpbnk")
   #:home-page "https://github.com/alexeyraspopov/picocolors"
   #:synopsis "Terminal colors for Node.js programs"
   #:description
   "This library formats the output of Node.js programs with
ANSI colors."
   #:license license:isc))

(define-public node-postcss
  (npm-package
   #:name "node-postcss"
   #:npm-name "postcss"
   #:version "8.5.28"
   #:hash (base32 "19j1jr797b4rmq4wjd9x6924w9n02zvmmn5dhg89r618rsdnsggn")
   #:dependencies (list node-nanoid
                        node-picocolors
                        node-source-map-js)
   #:home-page "https://postcss.org/"
   #:synopsis "Transform style sheets with JavaScript"
   #:description
   "PostCSS parses a style sheet, lets JavaScript plugins
change it, and writes it again."
   #:license license:expat))

(define-public node-vue-compiler-sfc
  (npm-package
   #:name "node-vue-compiler-sfc"
   #:npm-name "@vue/compiler-sfc"
   #:version "3.5.43"
   #:hash (base32 "16ib2rnx1hfj392fiifw37gbb2rfywcp3qq99hf8sbkz6apnggwb")
   #:dependencies (list node-babel-parser
                        node-vue-compiler-core
                        node-vue-compiler-dom
                        node-vue-compiler-ssr
                        node-vue-shared
                        node-estree-walker
                        node-magic-string
                        node-postcss
                        node-source-map-js)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/compiler-sfc"
   #:synopsis "Compiler of Vue single-file components"
   #:description
   "This package compiles @file{.vue} files, which hold the
template, script and style of one component."
   #:license license:expat))

(define-public node-vue-reactivity
  (npm-package
   #:name "node-vue-reactivity"
   #:npm-name "@vue/reactivity"
   #:version "3.5.43"
   #:hash (base32 "1rvm00cq1p6azmc8lk8s7s1ss681hss53b0n91i8xr2lb35ylzzg")
   #:dependencies (list node-vue-shared)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/reactivity"
   #:synopsis "Reactivity system of Vue"
   #:description
   "This package is the reactivity system of Vue: values whose
changes run the code that depends on them."
   #:license license:expat))

(define-public node-vue-runtime-core
  (npm-package
   #:name "node-vue-runtime-core"
   #:npm-name "@vue/runtime-core"
   #:version "3.5.43"
   #:hash (base32 "0w9l8wdjkgk6lpvy8zb86p1rh5a7abrr1f63zwypx0l6378sqw3v")
   #:dependencies (list node-vue-reactivity
                        node-vue-shared)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/runtime-core"
   #:synopsis "Platform-independent run time of Vue"
   #:description
   "This package is the part of the Vue run time that does not
depend on the browser."
   #:license license:expat))

(define-public node-csstype
  (npm-package
   #:name "node-csstype"
   #:npm-name "csstype"
   #:version "3.2.3"
   #:hash (base32 "18r7fhq1k5apllflcqljwmkh8b0n649c28nbzrl7agy7w671yl7k")
   #:home-page "https://github.com/frenic/csstype"
   #:synopsis "TypeScript definitions of CSS properties"
   #:description
   "This package has TypeScript and Flow definitions of the CSS
properties and their values.  It holds no code."
   #:license license:expat))

(define-public node-vue-runtime-dom
  (npm-package
   #:name "node-vue-runtime-dom"
   #:npm-name "@vue/runtime-dom"
   #:version "3.5.43"
   #:hash (base32 "1mg9gl8vklxjky53wg7wna0lik5g01k0vyaxhwi822nhxpx6jv1c")
   #:dependencies (list node-vue-reactivity
                        node-vue-runtime-core
                        node-vue-shared
                        node-csstype)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/runtime-dom"
   #:synopsis "Run time of Vue for the browser"
   #:description
   "This package is the Vue run time for the browser."
   #:license license:expat))

(define-public node-vue-server-renderer
  (npm-package
   #:name "node-vue-server-renderer"
   #:npm-name "@vue/server-renderer"
   #:version "3.5.43"
   #:hash (base32 "01klliq9fynj0scmhb8db2qzy4c9fr5rispvazgdm5zxjihkwmk3")
   #:dependencies (list node-vue-compiler-ssr
                        node-vue-runtime-dom
                        node-vue-shared)
   #:home-page "https://github.com/vuejs/core/tree/main/packages/server-renderer"
   #:synopsis "Render Vue applications to HTML on a server"
   #:description
   "This package renders Vue applications to HTML on a server."
   #:license license:expat))

(define-public node-vue
  (npm-package
   #:name "node-vue"
   #:npm-name "vue"
   #:version "3.5.43"
   #:hash (base32 "1ihi8pwv7cr30wjj9240v1cjq758ncmn56h3fh0pzvx042rx7d4s")
   #:dependencies (list node-vue-compiler-dom
                        node-vue-compiler-sfc
                        node-vue-runtime-dom
                        node-vue-server-renderer
                        node-vue-shared)
   #:home-page "https://vuejs.org/"
   #:synopsis "Framework for web user interfaces"
   #:description
   "Vue is a framework to build web user interfaces from
components with declarative templates and reactive state."
   #:license license:expat))

(define-public node-lit-labs-vue-utils
  (npm-package
   #:name "node-lit-labs-vue-utils"
   #:npm-name "@lit-labs/vue-utils"
   #:version "0.1.3"
   #:hash (base32 "1p151443xdpd278k7pklly3j5kzhkgqskwrl368c0ndn7im6h0xi")
   #:dependencies (list node-vue)
   #:home-page "https://lit.dev/"
   #:synopsis "Wrap Lit components as Vue components"
   #:description
   "This package has the functions that Vue wrappers of Lit
components use, such as the assignment of slots."
   #:license license:bsd-3))
