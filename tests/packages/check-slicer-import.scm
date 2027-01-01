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
;;; Unit tests of (systole import slicer): recorded entries of the
;;; ExtensionsIndex and small made-up sources, no network.  Run by
;;; test-slicer-import.sh, in 'guix repl' script mode.
;;;
;;; Code:

(use-modules (systole import slicer)
             (gnu packages version-control)
             (guix build utils)
             (guix gexp)
             (guix git-download)
             ((guix licenses) #:prefix license:)
             (guix packages)
             ((guix utils) #:select (call-with-temporary-directory
                                     version-major+minor))
             (json)
             (srfi srfi-1)
             (srfi srfi-64)
             (systole packages slicer-5-12)
             (systole packages slicer-extensions)
             (systole packages slicer-preview)
             (systole packages slicer-project))

(define packages (channel-packages))
(define commit "0123456789abcdef0123456789abcdef01234567")
(define hash "1sfxncpxmh8da6v681psgi4rv0dqwanyng9q9fwrh9jxpp98ccq7")

(define elastix-entry
  ;; SlicerElastix.json of the 5.12 branch, 2026-12-27.
  (json-string->scm "{
  \"build_dependencies\": [],
  \"build_subdirectory\": \"inner-build\",
  \"category\": \"Registration\",
  \"scm_revision\": \"master\",
  \"scm_url\": \"https://github.com/lassoan/SlicerElastix.git\",
  \"tier\": 5
}"))

(define effects-entry
  ;; SegmentEditorExtraEffects.json, with a second dependency.
  (json-string->scm "{
  \"build_dependencies\": [\"MarkupsToModel\", \"NotPackaged\"],
  \"build_subdirectory\": \".\",
  \"category\": \"Segmentation\",
  \"scm_revision\": \"master\",
  \"scm_url\": \"https://github.com/lassoan/SlicerSegmentEditorExtraEffects\",
  \"tier\": 5
}"))

(define* (draft name entry files #:key (series "5.12") (prepare (const #t)))
  "Return the draft for a source made of FILES, an alist of names and contents."
  (call-with-temporary-directory
   (lambda (directory)
     (for-each (lambda (file)
                 (let ((name (string-append directory "/" (car file))))
                   (mkdir-p (dirname name))
                   (call-with-output-file name
                     (lambda (port) (display (cdr file) port)))))
               files)
     (prepare directory)
     (slicer-extension-draft name entry directory commit hash
                             #:series series #:packages packages))))

(define (draft->package text)
  "Evaluate TEXT, a draft, and return the package it defines."
  ;; (define-public NAME VALUE)
  (eval (third (call-with-input-string text read)) (current-module)))

(define (has? text . strings)
  (every (lambda (str) (->bool (string-contains text str))) strings))

(define inputs (compose (lambda (inputs) (map car inputs))
                        package-propagated-inputs))

(test-begin "slicer-import")

;;; CMake.

(test-equal "parse-cmake"
  '(("set" "A" "one two" "x")
    ("if" "NOT" "A" "OR" "B")
    ("set" "C" "say \"hi\"" "raw ) text"))
  (parse-cmake "# set(NO 1)
SET(A \"one two\" x) # a comment )
#[[ set(NO 2)
]]
if(NOT (A OR B))
set(C \"say \\\"hi\\\"\" [=[raw ) text]=])"))

(test-equal "parse-cmake, unterminated"
  '(("set" "A" "b"))
  (parse-cmake "set(A \"b"))

(test-equal "cmake-expand: superbuild idiom, all branches"
  '("5.3.1" "5.1.0")
  (cmake-expand "${${P}_${proj}_GIT_TAG}"
                (cmake-variables
                 (parse-cmake "set(TAG \"5.3.1\")
set(TAG \"5.1.0\")
ExternalProject_SetIfNotDefined(${P}_${proj}_GIT_TAG ${TAG} QUIET)"))))

(test-equal "cmake-expand ends on a variable set to itself"
  '("${A}")
  (cmake-expand "${A}" '(("A" "${A}"))))

;;; Names and licenses.

(test-equal "extension-name->package-name"
  '("slicer-elastix-5.12" "slicer-markupstomodel-5.12" "slicer-liver-preview")
  (list (extension-name->package-name "SlicerElastix" "-5.12")
        (extension-name->package-name "MarkupsToModel" "-5.12")
        (extension-name->package-name "Slicer-Liver" "-preview")))

(test-equal "license-guesses"
  '((expat) (bsd-3) (bsd-2) (asl2.0) ())
  (map license-guesses
       '("MIT License\nPermission is hereby granted, free of\ncharge, to any person"
         "Redistribution and use in source and binary forms ... to endorse or
promote products"
         "Redistribution and use in source and binary forms"
         "Apache License\n     Version 2.0, January 2004"
         "All rights reserved.")))

;;; Drafts.

(define elastix-draft
  (draft "SlicerElastix" elastix-entry
         '(("CMakeLists.txt" . "project(SlicerElastix)
set(EXTENSION_HOMEPAGE \"https://github.com/lassoan/SlicerElastix\")
set(EXTENSION_DESCRIPTION \"Registers <b>images</b> \\\"well\\\" {a@b}. It is fast\")
set(EXTENSION_DEPENDS \"NA\")
find_package(Slicer REQUIRED)
find_package(Git REQUIRED)
option(${EXTENSION_NAME}_SUPERBUILD \"Build it.\" ON)
option(${EXTENSION_NAME}_BUILD_ELASTIX \"Build elastix.\" ON)
add_subdirectory(Elastix)")
           ("LICENSE" . "MIT License
Permission is hereby granted, free of charge, to any person")
           ("Elastix/CMakeLists.txt" . "set(MODULE_NAME Elastix)")
           ("Elastix/Elastix.py" . "import SubjectHierarchyPlugins
# slicer.modules.plots
logic = slicer.modules.volumes.logic()
slicer.vtkSlicerTransformLogic()
slicer.modules.elastix
from slicer import vtkMRMLSequenceBrowserNode
slicer.vtkMRMLVolumePropertyNode()
slicer.util.pip_install('itk')
node = slicer.vtkMRMLMarkupsFiducialNode()
path = os.path.join(here, '../../../bin')\x1b[31m")
           ("Elastix/Testing/test.py" . "slicer.modules.tables")
           ("Elastix/Resources/UI/E.ui" . "<widget class=\"qMRMLTextWidget\">")
           ("SuperBuild/External_elastix.cmake" . "set(proj elastix)
set(TAG \"5.3.1\")
ExternalProject_Add(${proj}
  GIT_REPOSITORY https://github.com/SuperElastix/elastix.git
  GIT_TAG ${TAG})"))))

(define elastix-package (draft->package elastix-draft))

(test-equal "draft: name, version, home page, license"
  (list "slicer-elastix-5.12" (git-version "0" "0" commit)
        "https://github.com/lassoan/SlicerElastix" license:expat)
  (list (package-name elastix-package) (package-version elastix-package)
        (package-home-page elastix-package) (package-license elastix-package)))

(test-equal "draft: description"
  "Registers images \"well\" a@@b.  It is fast."
  (string-join (string-split (package-description elastix-package) #\newline)))

(test-assert "draft: superbuild off, git as native input"
  (and (has? elastix-draft "#~(list \"-DSlicerElastix_SUPERBUILD=OFF\")"
             "SlicerElastix_BUILD_ELASTIX")
       (equal? '("git-minimal")
               (map car (package-native-inputs elastix-package)))))

(test-assert "report: undeclared modules, reported but not added"
  (and (has? elastix-draft "- slicer-volumes-5.12" "- slicer-transforms-5.12"
             "- slicer-texts-5.12" "- slicer-subjecthierarchy-5.12"
             "- slicer-sequences-5.12" "- slicer-volumerendering-5.12")
       (equal? '("slicer-5.12") (inputs elastix-package))))

(test-assert "report: no comments, tests, own modules or core classes"
  (not (any (lambda (str) (string-contains elastix-draft str))
            '("slicer-plots" "slicer-tables" "slicer-markups" "- elastix  "))))

(test-assert "report: superbuild, pip, paths"
  (has? elastix-draft
        "- elastix 5.3.1 from https://github.com/SuperElastix/elastix.git"
        "Elastix/Elastix.py:8: slicer.util.pip_install('itk')"
        "Elastix/Elastix.py:10: path = "))

(test-assert "report: no control characters of the source"
  (not (string-index elastix-draft #\esc)))

(define effects-files
  '(("CMakeLists.txt" . "project(SegmentEditorExtraEffects)
set(EXTENSION_DEPENDS MarkupsToModel Another)
target_link_libraries(x vtkSlicerMarkupsModuleMRML vtkSlicerForeignModuleLogic)")
    ("README.md" . "# Title\n\nEffects for the *Segment Editor* of 3D Slicer, all of them new\n")
    ("LICENSE" . "Ask us.")))

(define effects-draft
  (draft "SegmentEditorExtraEffects" effects-entry effects-files))

(test-equal "draft: extensions of the index and linked modules as inputs"
  '("slicer-5.12" "slicer-markups-5.12" "slicer-markupstomodel-5.12")
  (sort (inputs (draft->package effects-draft)) string<?))

(test-assert "report: what the channel or the index misses"
  (has? effects-draft "- NotPackaged, would be slicer-notpackaged-5.12"
        "- Another" "- Foreign"))

(test-assert "draft: unknown license is not guessed"
  (and (has? effects-draft "- LICENSE: not recognised")
       (not (package-license (draft->package effects-draft)))))

(test-equal "draft: description from the README"
  "Effects for the Segment Editor of 3D Slicer, all of them new."
  (package-description (draft->package effects-draft)))

(let ((text (draft "SegmentEditorExtraEffects" effects-entry effects-files
                   #:series "preview")))
  (test-equal "preview: modules from the bundle, no 5.12 extension"
    '("slicer-bundle-preview" "slicer-preview")
    (sort (inputs (draft->package text)) string<?))
  (test-assert "preview: missing extension"
    (has? text "- MarkupsToModel, would be slicer-markupstomodel-preview")))

(let* ((secret (search-path %load-path "systole/import/slicer.scm"))
       (text (draft "SegmentEditorExtraEffects" effects-entry '()
                    #:prepare
                    (lambda (directory)
                      (for-each (lambda (name)
                                  (symlink secret
                                           (string-append directory "/" name)))
                                '("LICENSE" "README.md" "x.py"))
                      (symlink (dirname secret)
                               (string-append directory "/lib"))))))
  (test-assert "symbolic links are not followed"
    (and (has? text "- no license file at the top of the source"
               "FIXME: The source has no description.")
         (not (string-contains text "PATHS:")))))

(let ((failures (test-runner-fail-count (test-runner-current))))
  (test-end "slicer-import")
  (exit (zero? failures)))
