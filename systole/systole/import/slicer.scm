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

;;; Commentary:
;;;
;;; Draft a package definition for a 3D Slicer extension from its entry in the
;;; Slicer ExtensionsIndex and its source.  This is the code behind the
;;; 'guix slicer-import' command; see doc/slicer-import.md.
;;;
;;; What the source states plainly goes in the draft: the pinned commit and its
;;; hash, the name, home page and description, the extensions the index says it
;;; depends on, the Slicer modules its CMake files link to, and the superbuild
;;; switch.  What takes judgement is only reported, as comments above the draft.
;;;
;;; The source is untrusted: it is read as text, never run, symbolic links are
;;; not followed, and what is quoted from it is stripped of control characters.
;;;
;;; Code:

(define-module (systole import slicer)
  #:use-module ((guix build utils) #:select (find-files))
  #:use-module (guix diagnostics)
  #:use-module (guix discovery)
  #:use-module ((guix git) #:select (remote-refs))
  #:use-module (guix i18n)
  #:use-module ((guix import json) #:select (json-fetch))
  #:use-module ((guix import utils) #:select (download-git-repository))
  #:use-module (guix packages)
  #:use-module ((guix ui) #:select (fill-paragraph))
  #:use-module ((guix utils) #:select (version-major+minor))
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-26)
  #:use-module (srfi srfi-71)
  #:export (parse-cmake
            cmake-variables
            cmake-expand
            license-guesses
            extension-name->package-name
            channel-packages
            index-entry
            slicer-extension-draft
            import-slicer-extension))

;;;
;;; CMake files, as text.
;;;

(define (parse-cmake text)
  "Return the commands of TEXT, the content of a CMake file, as a list
of (NAME ARGUMENT ...) lists of strings, NAME in lower case.  Variable
references are left as they are."
  (define end (string-length text))
  (define (at i) (if (< i end) (string-ref text i) #\nul))
  (define (skip-line i) (or (string-index text #\newline i) end))
  (define (word? c)
    (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))
  (define (bracket i)
    ;; The position of the content of the bracket argument at I and its closing
    ;; delimiter, or #f.
    (and (char=? (at i) #\[)
         (let ((j (or (string-skip text #\= (+ i 1)) end)))
           (and (char=? (at j) #\[)
                (cons (+ j 1)
                      (string-append "]" (make-string (- j i 1) #\=) "]"))))))
  (define (skip-comment i)
    (match (bracket (+ i 1))
      (#f (skip-line i))
      ((start . close)
       (let ((stop (string-contains text close start)))
         (if stop (+ stop (string-length close)) end)))))
  (define (quoted i)
    ;; The quoted argument whose content starts at I, and the next position.
    (let loop ((i i) (chars '()))
      (cond ((or (>= i end) (char=? (at i) #\"))
             (values (reverse-list->string chars) (min end (+ i 1))))
            ((and (char=? (at i) #\\) (< (+ i 1) end))
             (loop (+ i 2)
                   (match (at (+ i 1))
                     (#\newline chars)
                     (c (cons c chars)))))
            (else (loop (+ i 1) (cons (at i) chars))))))
  (define (arguments i)
    ;; The arguments from I, after the opening parenthesis, and the position
    ;; after the closing one.
    (let loop ((i i) (depth 0) (args '()))
      (if (>= i end)
          (values (reverse args) end)
          (match (at i)
            ((or #\space #\tab #\newline #\return #\;)
             (loop (+ i 1) depth args))
            (#\# (loop (skip-comment i) depth args))
            (#\( (loop (+ i 1) (+ depth 1) args))
            (#\) (if (zero? depth)
                     (values (reverse args) (+ i 1))
                     (loop (+ i 1) (- depth 1) args)))
            (#\" (let ((arg next (quoted (+ i 1))))
                   (loop next depth (cons arg args))))
            (_
             (match (bracket i)
               ((start . close)
                (let ((stop (or (string-contains text close start) end)))
                  (loop (min end (+ stop (string-length close))) depth
                        (cons (substring text start stop) args))))
               (#f
                (let ((stop (or (string-index text
                                              (char-set #\space #\tab #\newline
                                                        #\return #\; #\( #\)
                                                        #\" #\#)
                                              i)
                                end)))
                  (loop stop depth (cons (substring text i stop) args))))))))))
  (let loop ((i 0) (commands '()))
    (cond ((>= i end) (reverse commands))
          ((char=? (at i) #\#) (loop (skip-comment i) commands))
          ((word? (at i))
           (let* ((stop (or (string-skip text word? i) end))
                  (open (or (string-skip text char-set:whitespace stop) end)))
             (if (char=? (at open) #\()
                 (let ((args next (arguments (+ open 1))))
                   (loop next
                         (cons (cons (string-downcase (substring text i stop))
                                     args)
                               commands)))
                 (loop stop commands))))
          (else (loop (+ i 1) commands)))))

(define (cmake-variables commands)
  "Return an alist of the variables COMMANDS set or append to and the values
they are given, in order: a variable set in the branches of a condition has
several."
  (define (value args)
    (string-join (take-while (negate (cut member <> '("CACHE" "PARENT_SCOPE" "QUIET")))
                             args)))
  (fold-right (lambda (command result)
                (match command
                  ((or ((or "set" "externalproject_setifnotdefined")
                        name args ...)
                       ("list" "APPEND" name args ...))
                   (let ((values (or (assoc-ref result name) '())))
                     (alist-cons name (delete-duplicates
                                       (cons (value args) values))
                                 (alist-delete name result))))
                  (_ result)))
              '()
              commands))

(define* (cmake-expand str variables #:optional (depth 5))
  "Return the possible values of STR, given VARIABLES as returned by
'cmake-variables'.  References to unknown variables are left as they are."
  (define whole
    ;; "${NAME}", where NAME may hold references itself.
    (and (string-prefix? "${" str) (string-suffix? "}" str)
         (assoc-ref variables (substring str 2 (- (string-length str) 1)))))
  (cond ((zero? depth) (list str))
        (whole
         (delete-duplicates
          (append-map (cut cmake-expand <> variables (- depth 1)) whole)))
        (else
         (let ((new (regexp-substitute/global
                     #f "\\$\\{([A-Za-z0-9_]+)\\}" str 'pre
                     (lambda (m)
                       (match (assoc-ref variables (match:substring m 1))
                         ((value . _) value)
                         (_ (match:substring m 0))))
                     'post)))
           (if (string=? new str)
               (list str)
               (cmake-expand new variables (- depth 1)))))))

;;;
;;; Source files.
;;;

(define %maximum-file-size (expt 2 20))

(define (file-text file)
  "Return the content of FILE as a string, whatever its encoding, or the empty
string if it is not a regular file of a reasonable size."
  (let ((stat (lstat file)))
    (if (and (eq? 'regular (stat:type stat))
             (<= (stat:size stat) %maximum-file-size))
        (call-with-input-file file
          (lambda (port)
            (set-port-encoding! port "UTF-8")
            (set-port-conversion-strategy! port 'substitute)
            (get-string-all port)))
        "")))

(define (source-files directory regexp)
  "Return the files of DIRECTORY whose base name matches REGEXP, relative to it
and without those of its tests and documentation."
  (define prefix (+ 1 (string-length directory)))
  (filter-map (lambda (file)
                (let ((relative (string-drop file prefix)))
                  (and (not (any (cut member <> '("Testing" "Tests" "tests"
                                                  "Doc" "Docs" "docs" ".git"))
                                 (string-split relative #\/)))
                       relative)))
              (find-files directory regexp #:stat lstat)))

(define (top-files directory)
  "Return the names of the regular files at the top of DIRECTORY."
  (scandir directory
           (lambda (file)
             (eq? 'regular
                  (stat:type (lstat (string-append directory "/" file)))))))

(define* (clean str #:optional (width 100))
  "Return STR, text from the source, fit for one line of a comment: without
control or invisible formatting characters, and at most WIDTH characters long."
  (let ((str (string-join
              (string-tokenize
               (string-map (lambda (c)
                             (case (char-general-category c)
                               ((Cc Cf Cs Co Cn Zl Zp) #\space)
                               (else c)))
                           str)))))
    (if (> (string-length str) width)
        (string-append (string-take str (- width 3)) "...")
        str)))

;; A line of a source file matched by a pattern.
(define-record-type <hit>
  (hit file line text)
  hit?
  (file hit-file)
  (line hit-line)
  (text hit-text))

(define (hit->string hit)
  (string-append (clean (hit-file hit)) ":" (number->string (hit-line hit))
                 ": " (clean (hit-text hit) 70)))

(define (fold-source-lines proc init directory files)
  "Call (PROC FILE NUMBER LINE RESULT) for each line of FILES, relative to
DIRECTORY, that is not a comment."
  (fold (lambda (file result)
          (define comment
            (if (string-suffix? ".py" file) "#" "//"))
          (let loop ((lines (string-split
                             (file-text (string-append directory "/" file))
                             #\newline))
                     (number 1)
                     (result result))
            (match lines
              (() result)
              ((line . rest)
               (loop rest (+ number 1)
                     (if (string-prefix? comment (string-trim line))
                         result
                         (proc file number line result)))))))
        init files))

;;;
;;; Licenses.
;;;

(define (license-guesses text)
  "Return the symbols, in (guix licenses), of the licenses whose wording is in
TEXT, or '().  It says nothing about 'or later' clauses or bundled files."
  (define words (string-join (string-tokenize text)))
  (define (has? str) (string-contains-ci words str))
  (filter-map
   (match-lambda ((matches? . license) (and matches? license)))
   `((,(has? "CeCILL-B FREE SOFTWARE") . cecill-b)
     (,(has? "CeCILL-C FREE SOFTWARE") . cecill-c)
     (,(has? "Apache License Version 2.0") . asl2.0)
     (,(has? "Mozilla Public License Version 2.0") . mpl2.0)
     (,(has? "GNU AFFERO GENERAL PUBLIC LICENSE Version 3") . agpl3)
     (,(has? "GNU LESSER GENERAL PUBLIC LICENSE Version 3") . lgpl3)
     (,(has? "GNU LESSER GENERAL PUBLIC LICENSE Version 2.1") . lgpl2.1)
     (,(has? "GNU GENERAL PUBLIC LICENSE Version 3") . gpl3)
     (,(has? "GNU GENERAL PUBLIC LICENSE Version 2") . gpl2)
     (,(has? "Permission is hereby granted, free of charge, to any person")
      . expat)
     (,(and (has? "Redistribution and use in source and binary forms")
            (has? "endorse or promote"))
      . bsd-3)
     (,(and (has? "Redistribution and use in source and binary forms")
            (not (has? "endorse or promote")))
      . bsd-2))))

;;;
;;; Packages of the channel.
;;;

(define-record-type <channel-package>
  (channel-package name version variable module slicer-module inputs)
  channel-package?
  (name channel-package-name)
  (version channel-package-version)
  (variable channel-package-variable)           ;symbol
  (module channel-package-module)               ;list of symbols
  (slicer-module channel-package-slicer-module) ;string | #f
  (inputs channel-package-inputs))              ;names of the propagated inputs

(define (channel-packages)
  "Return the packages this channel exports, as <channel-package> records."
  (define root
    (dirname (dirname (dirname (search-path
                                %load-path
                                "systole/packages/slicer-project.scm")))))
  (fold-module-public-variables*
   (lambda (module symbol variable result)
     (let ((value (false-if-exception (variable-ref variable))))
       (if (and (package? value) (not (package-superseded value)))
           (cons (channel-package (package-name value) (package-version value)
                                  symbol (module-name module)
                                  (and=> (assq-ref (package-properties value)
                                                   'slicer-module)
                                         car)
                                  (filter-map
                                   (match-lambda
                                     ((_ (? package? input) . _)
                                      (package-name input))
                                     (_ #f))
                                   (package-propagated-inputs value)))
                 result)
           result)))
   '()
   (all-modules (list (cons root "systole/packages")))))

(define (find-package packages . names)
  "Return the first of PACKAGES with one of NAMES, in the order of NAMES."
  (any (lambda (name)
         (find (compose (cut string=? name <>) channel-package-name) packages))
       names))

(define-record-type <series>
  (series suffix branch slicer version bundle)
  series?
  (suffix series-suffix)               ;of package names
  (branch series-branch)               ;of the ExtensionsIndex
  (slicer series-slicer)               ;name of the Slicer package
  (version series-version)             ;expression of #:slicer-version
  (bundle series-bundle))              ;package with the modules, or #f

(define (lookup-series name)
  (match name
    ("preview"
     ;; The channel exports the modules of the preview only as a bundle.
     (series "-preview" "main" "slicer-preview"
             "(version-major+minor (package-version slicer-preview))"
             "slicer-bundle-preview"))
    ((? (cut string-match "^[0-9]+\\.[0-9]+$" <>))
     (series (string-append "-" name) name (string-append "slicer-" name)
             (string-append "\"" name "\"") #f))
    (_ (leave (G_ "~a: not a Slicer series; try 5.12 or preview~%") name))))

(define (extension-name->package-name name suffix)
  "Return the name of the package of the extension NAME of the index, for the
Slicer series of SUFFIX (e.g. \"-5.12\")."
  (let* ((name (string-downcase name))
         (base (if (string-prefix? "slicer" name)
                   (string-trim (string-drop name 6) #\-)
                   name)))
    (string-append "slicer-" (if (string-null? base) name base) suffix)))

(define (find-extension packages name series)
  "Return the package of the extension NAME of the index for SERIES, or #f."
  (or (find-package packages
                    (extension-name->package-name name (series-suffix series)))
      ;; Some extension packages have no series in their names yet.
      (let ((package (find-package packages
                                   (extension-name->package-name name ""))))
        (and package
             (member (series-slicer series) (channel-package-inputs package))
             package))))

;;;
;;; Slicer modules used by the source.
;;;

(define %class-modules
  ;; Prefixes, after vtkMRML, vtkSlicer, qMRML or qSlicer, of the classes the
  ;; modules of Slicer 5.12 provide, where they are not the name of the module
  ;; itself; longest first.  Checked against all headers of Slicer 5.12.4.
  (sort
   (append-map
    (match-lambda
      ((module . prefixes) (map (cut cons <> module) prefixes)))
    '(("Annotations" "Annotation")
      ("Colors" "ColorLegend" "ColorListView" "ColorLogic" "ColorPickerWidget"
       "ColorTableTerminology" "ColorTableView" "ScalarBarActor"
       "TerminologyEditor")
      ("DICOMLib" "DICOM")
      ("Data" "SceneIOOptions" "SceneReader" "SceneWriter")
      ("GeneralizedReformat" "AbstractVolumeResampler"
       "ScalarVectorDWIVolumeResampler")
      ("Markups" "AngleRepresentation" "AngleWidget" "AnnotationsIOOptions"
       "AnnotationsReader" "CurveRepresentation" "CurveWidget"
       "LineRepresentation" "LineWidget" "PlaneRepresentation" "PlaneWidget"
       "PointsRepresentation" "PointsWidget" "ROIRepresentation" "ROIWidget"
       "SimpleMarkupsWidget")
      ("Models" "ModelDisplayNodeWidget")
      ("Plots" "PlotChartPropertiesWidget" "PlotSeriesPropertiesWidget")
      ("SceneViews" "CaptureToolBar" "SceneViewMenu")
      ("Segmentations" "DoubleSpinBoxDelegate" "SegmentEditor"
       "SegmentationConversion" "SegmentationDisplayNodeWidget"
       "SegmentationFileExport" "SegmentationGeometry"
       "SegmentationRepresentations" "SegmentationShow3DButton"
       "SegmentsModel" "SegmentsTableView" "SortFilterSegments")
      ("Sequences" "SequenceBrowser" "SequenceEditWidget")
      ("SlicerWelcome" "WelcomeModule")
      ("SubjectHierarchy" "SortFilterSubjectHierarchy")
      ("Tables" "TableColumnPropertiesWidget")
      ("Terminologies" "SimpleColorTableView" "TerminologyCategory"
       "TerminologyEntry" "TerminologyNavigator" "TerminologySelector"
       "TerminologyType")
      ("Texts" "TextWidget")
      ("Transforms" "LinearTransformsDisplayableManager"
       "TransformDisplayNodeWidget" "TransformHandle" "TransformInfoWidget"
       "TransformLogic")
      ("Units" "SettingsUnitWidget" "UnitWidget")
      ("VolumeRendering" "CPURayCast" "GPUMemory" "GPURayCast"
       "MultiVolumeRendering" "PresetComboBox" "ShaderProperty"
       "VolumeProperty")
      ("Volumes" "DTISliceDisplayWidget" "DiffusionTensorVolumeDisplayWidget"
       "DiffusionWeightedVolumeDisplayWidget" "LabelMapVolumeDisplayWidget"
       "ScalarVolumeDisplayWidget" "VolumeDisplayWidget")))
   (lambda (a b)
     (> (string-length (car a)) (string-length (car b))))))

(define %python-modules
  ;; Python packages installed by Slicer modules of other names.
  '(("SegmentEditorEffects" . "Segmentations")
    ("SubjectHierarchyPlugins" . "SubjectHierarchy")
    ("MarkupsLib" . "Markups")))

(define class-rx
  (make-regexp "(vtkMRML|vtkSlicer|qMRML|qSlicer)([A-Z][A-Za-z0-9]+)"))
(define core-class-rx
  ;; Classes of the Slicer libraries named after a module.
  (make-regexp "^(vtkMRMLMarkups[A-Za-z]*Node|vtkMRMLSubjectHierarchy(LegacyNode|Node|Constants)|(vtk|q)MRMLColors|vtkMRMLColorLogic|qMRMLROIWidget|qSlicer(Data|Models)Dialog)$"))
(define module-attribute-rx
  (make-regexp "slicer\\.modules\\.([a-z0-9_]+)([^A-Za-z0-9_]|$)"))
(define module-call-rx
  (make-regexp "(getModule[A-Za-z]*|selectModule|[^A-Za-z_]module)\\([\"']([A-Za-z0-9_]+)[\"']"))
(define module-import-rx
  (make-regexp "^ *(from|import) +([A-Za-z0-9_]+)"))
(define dependencies-rx
  ;; What a scripted module declares; Slicer does not load it without them.
  (make-regexp "\\.dependencies *=(.*)"))
(define string-rx (make-regexp "[\"']([A-Za-z0-9_]+)[\"']"))
(define target-rx
  (make-regexp "(vtk|q)Slicer([A-Za-z0-9]+)Module(Logic|MRML|Widgets|VTKWidgets|SubjectHierarchyPlugins)"))

(define (matches rx line n)
  (map (cut match:substring <> n) (list-matches rx line)))

(define (module-table packages)
  "Return the alist mapping the lower-case names of the Slicer modules packaged
in PACKAGES to their names."
  (filter-map (lambda (package)
                (and=> (channel-package-slicer-module package)
                       (lambda (name) (cons (string-downcase name) name))))
              packages))

(define (class->module name own table)
  "Return the Slicer module of the class NAME, or #f if it is of none or of one
of the modules OWN."
  (match (regexp-exec class-rx name)
    (#f #f)
    (m
     (let ((stem (match:substring m 2)))
       (and (or (string-contains name "Json") ;storage nodes of Markups
                (not (regexp-exec core-class-rx name)))
            (or (any (match-lambda
                       ((prefix . module)
                        (and (string-prefix? prefix stem) module)))
                     %class-modules)
                (match (sort (filter (cut string-prefix? <> stem)
                                     (append own (map cdr table)))
                             (lambda (a b)
                               (> (string-length a) (string-length b))))
                  ((module . _) (and (not (member module own)) module))
                  (() #f))))))))

(define (used-modules directory own table)
  "Return an alist of the Slicer modules the source in DIRECTORY uses and the
<hit> of their first use.  A module that is not in TABLE is named as the source
writes it.  OWN are the names of the extension's own modules, left out."
  (define own* (map string-downcase own))
  (define (known name)
    (let ((key (string-downcase name)))
      (and (not (member key own*))
           (not (member key '("loadable")))
           (or (assoc-ref table key) name))))
  (define (names line)
    (define (contains? str) (string-contains line str))
    (append
     (if (contains? "slicer.modules.")
         (matches module-attribute-rx line 1) '())
     (if (contains? "odule") (matches module-call-rx line 2) '())
     (if (contains? ".dependencies")
         (append-map (cut matches string-rx <> 1)
                     (matches dependencies-rx line 1)) '())
     ;; What a loadable module returns as its dependencies; its categories and
     ;; node types look the same.
     (if (contains? "QStringList() <<")
         (filter (lambda (name)
                   (assoc-ref table (string-downcase name)))
                 (matches string-rx line 1)) '())
     ;; An import of anything else is not about Slicer modules.
     (if (contains? "import")
         (filter-map (lambda (name)
                       (or (assoc-ref %python-modules name)
                           (let ((module (assoc-ref table
                                                    (string-downcase name))))
                             (and module (string=? module name) module))))
                     (matches module-import-rx line 2)) '())
     (if (or (contains? "MRML") (contains? "Slicer"))
         (filter-map (cut class->module <> own table)
                     (matches class-rx line 0)) '())))
  (reverse
   (fold-source-lines
    (lambda (file number line result)
      (fold (lambda (name result)
              (if (assoc name result)
                  result
                  (alist-cons name (hit file number line) result)))
            result
            (filter-map known (names line))))
    '() directory
    (source-files directory "\\.(py|ui|cxx|cpp|h|txx)$"))))

(define (linked-modules files own)
  "Return the names of the modules whose libraries the CMake FILES, a list of
parsed files, name, except OWN."
  (delete-duplicates
   (remove (cut member <> own)
           (append-map
            (lambda (commands)
              (append-map (match-lambda
                            ((_ args ...)
                             (append-map (cut matches target-rx <> 2) args)))
                          commands))
            files))))

;;;
;;; Other findings.
;;;

(define pip-rx
  (make-regexp "pip_install *\\(|pip_ensure *\\(|-m pip |[\"']pip[\"']"))
(define path-rx
  ;; A string that starts with or joins "..", or a look-up of a program.
  (make-regexp "[\"']/?\\.\\.[/\"']|which\\(|findExecutable|applicationDirPath|slicerHome"))

(define (hits rx directory regexp)
  (reverse
   (fold-source-lines (lambda (file number line result)
                        (if (regexp-exec rx line)
                            (cons (hit file number line) result)
                            result))
                      '() directory (source-files directory regexp))))

(define (superbuild-downloads directory)
  "Return what the superbuild of the source in DIRECTORY downloads, as a list
of (NAME URLS VERSIONS)."
  (define (argument-after keyword args)
    (match (member keyword args)
      ((_ value . _) (list value))
      (_ '())))
  (append-map
   (lambda (file)
     (let* ((commands (parse-cmake
                       (file-text (string-append directory "/" file))))
            (variables (cmake-variables commands)))
       (filter-map
        (match-lambda
          (("externalproject_add" name args ...)
           (define (expand keyword)
             (append-map (cut cmake-expand <> variables)
                         (argument-after keyword args)))
           (let ((urls (append (expand "GIT_REPOSITORY") (expand "URL"))))
             (and (pair? urls)
                  (list (match (cmake-expand name variables)
                          (((? (cut string-contains <> "$")) . _)
                           ;; "${proj}", from the name of the file.
                           (regexp-substitute/global
                            #f "^External_|\\.cmake$" (basename file)
                            'pre 'post))
                          ((name . _) name))
                        urls (expand "GIT_TAG")))))
          (_ #f))
        commands)))
   (source-files directory "\\.cmake$")))

(define (readme-paragraph text)
  "Return the first paragraph of prose of TEXT, a Markdown file, or #f."
  (find (lambda (paragraph)
          (and (not (string-null? paragraph))
               (char-alphabetic? (string-ref paragraph 0))
               (> (string-length paragraph) 40)))
        (map (lambda (lines) (string-trim-both (string-join lines)))
             (let loop ((lines (string-split text #\newline)) (current '()))
               (match lines
                 (() (list (reverse current)))
                 ((line . rest)
                  (if (or (string-null? (string-trim-both line))
                          (string-prefix? "#" line))
                      (cons (reverse current) (loop rest '()))
                      (loop rest (cons line current)))))))))

(define (prose str)
  "Return STR, a description from the source, as the Texinfo text of a package
description."
  (define (substitute rx new str)
    (regexp-substitute/global #f rx str 'pre new 'post))
  (let* ((str (clean str 2000))
         (str (substitute "<[^>]*>" "" str))
         (str (substitute "!?\\[([^]]*)\\]\\([^)]*\\)" (cut match:substring <> 1)
                          str))
         (str (string-filter (char-set-complement (char-set #\{ #\} #\* #\`))
                             str))
         (str (substitute "@" "@@" str))
         (str (substitute "([a-z)])\\. +([A-Z])"
                          (lambda (m)
                            (string-append (match:substring m 1) ".  "
                                           (match:substring m 2)))
                          str)))
    (fill-paragraph (if (string-suffix? "." str) str (string-append str "."))
                    76)))

;;;
;;; The draft.
;;;

(define (scheme-string str)
  "Return STR as a Scheme string literal, line breaks kept."
  (string-append "\""
                 (string-concatenate
                  (map (lambda (c)
                         (case c
                           ((#\" #\\) (string #\\ c))
                           (else (string c))))
                       (string->list str)))
                 "\""))

(define* (slicer-extension-draft name entry directory commit hash
                                 #:key (series "5.12")
                                 (packages (channel-packages)))
  "Return, as a string, the draft of the package of the extension NAME for the
Slicer SERIES, preceded by a report in comments.  ENTRY is its entry in the
index, an alist, DIRECTORY its source at COMMIT, whose base32 hash is HASH, and
PACKAGES the packages of this channel."
  (define series* (lookup-series series))
  (define suffix (series-suffix series*))
  (define report '())
  (define (note! fmt . args)
    (set! report (cons (string-trim-right
                        (string-append ";;; " (apply format #f fmt args)))
                       report)))
  (define* (section! title items #:optional (maximum 12))
    ;; Report TITLE and ITEMS, strings, if there are any.
    (unless (null? items)
      (note! "")
      (for-each (cut note! "~a" <>) (string-split title #\newline))
      (for-each (cut note! "  - ~a" <>)
                (if (> (length items) maximum) (take items maximum) items))
      (when (> (length items) maximum)
        (note! "  ... and ~a more" (- (length items) maximum)))))

  (define (read-file file)
    (let ((file (string-append directory "/" file)))
      (if (false-if-exception (lstat file)) (file-text file) "")))
  (define root (parse-cmake (read-file "CMakeLists.txt")))
  (define root-variables (cmake-variables root))
  (define cmake-files
    (map (compose parse-cmake file-text (cut string-append directory "/" <>))
         (source-files directory "^CMakeLists\\.txt$")))
  (define project
    (match (or (assoc-ref root-variables "EXTENSION_NAME")
               (filter-map (match-lambda
                             (("project" name _ ...) name)
                             (_ #f))
                           root))
      ((name . _) name)
      (() name)))
  (define variables
    (alist-cons "EXTENSION_NAME" (list project) root-variables))
  (define (metadata variable)
    ;; The values of EXTENSION_<VARIABLE>.
    (remove (cut member <> '("" "NA"))
            (append-map (cut cmake-expand <> variables)
                        (or (assoc-ref variables
                                       (string-append "EXTENSION_" variable))
                            '()))))

  (define own-modules
    (delete-duplicates
     (append-map (lambda (commands)
                   (append-map
                    (match-lambda
                      (("set" "MODULE_NAME" name _ ...) (list name))
                      (_ '()))
                    commands))
                 cmake-files)))
  (define table (module-table packages))

  ;; Dependencies.
  (define dependencies
    (vector->list (or (assoc-ref entry "build_dependencies") #())))
  (define declared
    (string-tokenize (string-map (lambda (c) (if (char=? c #\;) #\space c))
                                 (string-join (metadata "DEPENDS")))))
  (define missing-extensions
    (remove (cut find-extension packages <> series*) dependencies))
  (define extension-inputs
    (filter-map (cut find-extension packages <> series*) dependencies))
  (define linked (linked-modules cmake-files own-modules))
  (define used (used-modules directory own-modules table))
  (define (module-package module)
    (find (lambda (package)
            (and=> (channel-package-slicer-module package)
                   (cut string=? module <>)))
          packages))
  (define module-inputs (filter-map module-package linked))
  (define propagated
    (append extension-inputs
            (if (and (series-bundle series*) (pair? module-inputs))
                (list (find-package packages (series-bundle series*)))
                module-inputs)))
  (define slicer-package
    (or (find-package packages (series-slicer series*))
        (leave (G_ "this channel has no ~a~%") (series-slicer series*))))
  (define (module-package-name module)
    (match (module-package module)
      (#f #f)
      (package (if (series-bundle series*)
                   (string-append module " (in " (series-bundle series*) ")")
                   (channel-package-name package)))))

  ;; The build.
  (define (command? name . args)
    (any (match-lambda
           ((command command-args ...)
            (and (string=? command name)
                 (<= (length args) (length command-args))
                 (equal? args (take command-args (length args))))))
         root))
  (define options
    (filter-map (match-lambda
                  (("option" name _ ...)
                   (first (cmake-expand name variables)))
                  (_ #f))
                root))
  (define superbuild (string-append project "_SUPERBUILD"))
  (define superbuild? (member superbuild options))
  (define git? (command? "find_package" "Git"))
  (define downloads (superbuild-downloads directory))

  ;; Metadata.
  (define url
    (let ((url (assoc-ref entry "scm_url")))
      (if (string-suffix? ".git" url) (string-drop-right url 4) url)))
  (define home-page
    (match (filter (cut string-match "^https?://[^ \"]+$" <>)
                   (metadata "HOMEPAGE"))
      ((page . _) (string-trim-right page #\/))
      (() url)))
  (define license-files
    (filter (cut string-match "^(LICEN[CS]E|License|license|COPYING)" <>)
            (top-files directory)))
  (define licenses
    (append-map (lambda (file)
                  (map (cut cons file <>)
                       (license-guesses (read-file file))))
                license-files))
  (define readme
    (or (find (lambda (file) (string-match "^(README|Readme|readme)" file))
              (top-files directory))
        "README.md"))
  (define description
    (match (metadata "DESCRIPTION")
      ((description . _) description)
      (() (readme-paragraph (read-file readme)))))
  (define package-name (extension-name->package-name name suffix))
  (define base-name
    (string-drop-right package-name (string-length suffix)))

  (note! "Draft by 'guix slicer-import --series=~a ~a'." series name)
  (note! "Check everything below, then delete this report.")
  (note! "")
  (note! "Index entry: category ~a, tier ~a, revision ~a."
         (clean (or (assoc-ref entry "category") "?"))
         (or (assoc-ref entry "tier") "?")
         (clean (or (assoc-ref entry "scm_revision") "?")))
  (note! "Modules to import: (guix gexp), (guix git-download), (guix packages),")
  (note! "  ~a."
         (string-join
          (delete-duplicates
           (append
            '("((guix licenses) #:prefix license:)")
            (if git? '("(gnu packages version-control)") '())
            (if (series-bundle series*) '("(guix utils)") '())
            '("(systole packages slicer-project)")
                 (map (compose object->string channel-package-module)
                      (cons slicer-package propagated))))
          ",\n;;;   "))

  (section! "LICENSE: a guess from the wording of the license files.  Read them,
and look for files under other licenses."
            (append
             (if (null? license-files)
                 '("no license file at the top of the source") '())
             (map (match-lambda
                    ((file . license) (format #f "~a: ~a" (clean file) license)))
                  licenses)
             (filter-map (lambda (file)
                           (and (not (assoc file licenses))
                                (format #f "~a: not recognised" (clean file))))
                         license-files)
             (filter-map (lambda (line)
                           (and (string-match "[Ll]icen[sc]ed? *(:|under)" line)
                                (string-append (clean readme) " says: "
                                               (clean line 80))))
                         (string-split (read-file readme) #\newline))))
  (section! "MISSING: extensions of the index's build_dependencies that this
channel does not package.  The draft leaves them out."
            (map (lambda (name)
                   (format #f "~a, would be ~a" (clean name)
                           (extension-name->package-name (clean name) suffix)))
                 missing-extensions))
  (section! "Extensions that EXTENSION_DEPENDS names and the index does not."
            (map clean (lset-difference string=? declared dependencies)))
  (section! "Modules or extensions whose libraries are linked to, and that this
channel does not package as Slicer modules."
            (map clean (remove module-package linked)))
  (section! "RUN TIME: Slicer modules the source uses that are neither linked to nor
declared in the index, with the first use.  Add those it needs to
#:propagated-inputs, and test without the bundle (doc/slicer-import.md)."
            (filter-map
             (match-lambda
               ((module . hit)
                (and (not (member module linked))
                     (and=> (module-package-name module)
                            (lambda (package)
                              (format #f "~a  ~a" package
                                      (hit->string hit)))))))
             used)
            40)
  (section! "RUN TIME: other names used as modules; perhaps of another extension."
            (filter-map
             (match-lambda
               ((module . hit)
                (and (not (module-package module))
                     (format #f "~a  ~a" module (hit->string hit)))))
             used))
  (section! "SUPERBUILD: what it would download.  A build here cannot, so whatever the
extension needs of this must be an input."
            (map (match-lambda
                   ((name urls versions)
                    (format #f "~a ~a from ~a~a" (clean name)
                            (match versions
                              (() "(version in the URL)")
                              (_ (string-join (map clean versions) " or ")))
                            (string-join (map clean urls) " or ")
                            (match (find-package
                                    packages
                                    (string-append (string-downcase name)
                                                   "-for-slicer" suffix)
                                    (string-append (string-downcase name)
                                                   "-for-slicer")
                                    (string-downcase name))
                              (#f "")
                              (package
                               (format #f "; channel: ~a ~a"
                                       (channel-package-name package)
                                       (channel-package-version package)))))))
                 downloads)
            40)
  (section! "Other CMake packages it looks for."
            (delete-duplicates
             (append-map
              (cut filter-map
                   (match-lambda
                     (("find_package" name _ ...)
                      (and (not (member name '("Slicer" "Git")))
                           (not (member name dependencies))
                           (clean name)))
                     (_ #f))
                   <>)
              cmake-files)))
  (section! "Options of the build."
            (map clean (delete superbuild options)))
  (section! "PIP: Python packages it may install at run time."
            (map hit->string (hits pip-rx directory "\\.py$")))
  (section! "PATHS: places that look for programs or files by relative path or in
PATH.  Check that they find the inputs in the store."
            (map hit->string (hits path-rx directory "\\.(py|cxx|cpp)$")))
  (when (false-if-exception (lstat (string-append directory "/.gitmodules")))
    (section! "The repository has Git submodules, which the draft does not fetch."
              '("see .gitmodules")))

  (string-append
   (string-join (reverse report) "\n")
   "\n\n"
   "(define-public " package-name "
  (let ((commit \"" commit "\")
        (revision \"0\"))
    (make-slicer-extension
     #:name \"" package-name "\"
     #:version (git-version \"0\" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url " (scheme-string url) ")
             (commit commit)))
       (file-name (git-file-name \"" base-name "\" commit))
       (sha256
        (base32 \"" hash "\")))
     #:slicer " (series-slicer series*) "
     #:slicer-version " (series-version series*) "\n"
   (if superbuild?
       (string-append "     #:configure-flags #~(list "
                      (scheme-string (string-append "-D" superbuild "=OFF"))
                      ")\n")
       "")
   (if git? "     #:native-inputs (list git-minimal)\n" "")
   (match propagated
     (() "")
     (_ (string-append
         "     #:propagated-inputs (list "
         (string-join (delete-duplicates
                       (map (compose symbol->string channel-package-variable)
                            propagated))
                      (string-append "\n" (make-string 31 #\space)))
         ")\n")))
   "     ;; FIXME: Say what it does.
     #:synopsis " (scheme-string
                   (string-append (clean name) " extension for 3D Slicer")) "
     #:description
     " (scheme-string (if description
                          (prose description)
                          "FIXME: The source has no description.")) "
     #:home-page " (scheme-string home-page) "
     ;; FIXME: " (if (null? licenses)
                     "Unknown license; see the report."
                     "A guess; see the report.") "
     #:license " (match licenses
                   (((_ . license) . _)
                    (string-append "license:" (symbol->string license)))
                   (() "#f")) ")))\n"))

;;;
;;; Network.
;;;

(define (index-entry name series)
  "Return the entry NAME of the ExtensionsIndex for SERIES, or #f."
  (unless (string-match "^[A-Za-z0-9_-]+$" name)
    (leave (G_ "~a: invalid extension name~%") name))
  (json-fetch (string-append
               "https://raw.githubusercontent.com/Slicer/ExtensionsIndex/"
               (series-branch (lookup-series series)) "/" name ".json")))

(define* (import-slicer-extension name #:key (series "5.12"))
  "Fetch the extension NAME of the ExtensionsIndex for SERIES, and return the
draft of its package, a string."
  (let* ((entry (or (index-entry name series)
                    (leave (G_ "~a: not in the extensions index for ~a; names \
are case-sensitive, see https://github.com/Slicer/ExtensionsIndex~%")
                           name series)))
         (url (or (assoc-ref entry "scm_url") ""))
         (revision (or (assoc-ref entry "scm_revision") "")))
    (unless (string-prefix? "https://" url)
      (leave (G_ "~a: only https repositories are supported: ~a~%")
             name (clean url)))
    (let ((commit directory hash
                  (download-git-repository
                   url
                   (cond ((string-null? revision) '())
                         ((string-match "^[0-9a-f]{40}$" revision)
                          `(commit . ,revision))
                         ((member (string-append "refs/heads/" revision)
                                  (remote-refs url))
                          `(branch . ,revision))
                         (else `(tag-or-commit . ,revision))))))
      (slicer-extension-draft name entry directory commit hash
                              #:series series))))
