;;; Channel news for guix-systole.
;;; Displayed by 'guix pull --news'; see "Writing Channel News" in the
;;; Guix manual.  Newest entries first.  Entry commits must be ancestors
;;; on the channel branch users pull.

(channel-news
 (version 0)

 (entry (commit "79167cd2bf19d51ba9256026f74f96f693341281")
        (title (en "Plus is built locally and comes with fewer recordings"))
        (body
         (en "@code{pluslib} and @code{plusapp} contain code that may be
distributed on non-commercial terms only.  They are now marked as non-free and
our substitute server no longer publishes them, so Guix builds them on your
computer.

@code{pluslibdata} keeps only recordings of phantoms, water tanks and
calibrations, and simulated ones.  Recordings that show a person, or for which
no file says what was recorded, are removed.")))

 (entry (commit "7b836a72294cd167d07333d10ed2cc6a54da775c")
        (title (en "SlicerElastix, and a command to package Slicer extensions"))
        (body
         (en "The registration extension SlicerElastix is available for Slicer
5.12 as @code{slicer-elastix-5.12}.  It is not part of
@code{slicer-bundle-5.12}; install it beside it.

The new command @command{guix slicer-import} drafts the package of an extension
of the Slicer ExtensionsIndex, for example:

@example
guix slicer-import SlicerElastix
@end example

The draft still has to be completed and tested by hand; see
@file{doc/slicer-import.md} in the channel's repository.")))

 (entry (commit "b5793cfd577513f44e4340ffb747e2000a231c44")
        (title (en "Slicer packages are named by one rule"))
        (body
         (en "Slicer modules and extensions are now all named after the Slicer
series they are built for, and libraries adapted for Slicer end in
@code{-for-slicer}, or @code{-for-slicer-5.12} if they are tied to that
series:

@itemize
@item @code{slicer-igt}, @code{slicer-igsio}, @code{slicer-liver},
@code{slicer-openigtlink} and @code{slicer-sofa} are now
@code{slicer-igt-5.12} and so on;
@item @code{slicer-ros2-module-jazzy} is now @code{slicer-ros2-jazzy-5.12};
@item @code{vtk-slicer-9.6} and @code{itk-slicer} are now
@code{vtk-for-slicer-5.12} and @code{itk-for-slicer-5.12};
@item @code{teem-slicer}, @code{libarchive-slicer} and @code{netcdf-slicer} are
now @code{teem-for-slicer}, @code{libarchive-for-slicer} and
@code{netcdf-for-slicer}.
@end itemize

The old names still work and print a warning.  If a package of your own
inherits from one of them, change it to the new name: otherwise it is
deprecated too, and Guix installs the channel's package in its place.")))

 (entry (commit "7444663e261a2fa5293fc37d28dc2ce3800e1065")
        (title (en "systole-wallpapers is removed"))
        (body
         (en "The package @code{systole-wallpapers} is removed: its source is
not public, so it could not be built outside the project.  There is no
replacement package.  If a manifest or system configuration names it, or uses
the module @code{(systole packages wallpapers)}, remove the reference.  The
images are in the public repository
@url{https://github.com/SystoleOS/guix-systole-artwork}.")))

 (entry (commit "ebe0e865304f6ca342d9a573e37dfed9a59b53d0")
        (title (en "slicer-all-5.12 is now slicer-bundle-5.12; Slicer comes with numpy"))
        (body
         (en "@code{slicer-5.12} now comes with the Python packages Slicer
bundles (numpy, SimpleITK, scipy, requests, pydicom and pip), so a profile
with Slicer and only some of its modules or extensions has them too.  The
meta-package of Slicer and all its modules is renamed
@code{slicer-bundle-5.12} (@code{slicer-bundle-preview} for the preview);
@code{slicer-all-5.12} and @code{slicer-all-preview} are deprecated names of
these packages.")))

 (entry (commit "776e78f24d8d166a489027ede2155db077f7d2d1")
        (title (en "Slicer 5.8 and 5.10 are retired"))
        (body
         (en "Slicer 5.8 and 5.10 are retired: their packages
(@code{slicer-5.8}, @code{slicer-all-5.10}, @code{slicer-markups-5.8}, ...)
and those of their dependencies (@code{ctk}, @code{vtk-slicer},
@code{vtkaddon}, @code{itk-slicer}, @code{pythonqt-commontk},
@code{slicerexecutionmodel} and the @code{-for-slicer-5.10} variants) are
now deprecated names of the Slicer 5.12 packages, and will be removed in a
later release.  Please use the Slicer 5.12 names, such as
@code{slicer-all-5.12}; command-line modules lost their inner dashes
(@code{slicer-add-scalar-volumes-5.8} is
@code{slicer-addscalarvolumes-5.12}).

@code{make-slicer-application} now builds applications on Slicer 5.12.
An application's launcher selects its modules and names its startup file
with @env{SLICERRC}, which applies its stylesheet and runs its init
script; the custom splash screen is no longer supported.")))

 (entry (commit "c459f3519b151a91e7a81e5fbe8fa3af2da5c9a1")
        (title (en "SlicerIGT and SlicerIGSIO are Slicer 5.12 extensions"))
        (body
         (en "SlicerIGT is now one package, @code{slicer-igt}, built as an
extension against Slicer 5.12, as is SlicerIGSIO (@code{slicer-igsio}).
The per-module names (@code{slicer-igt-breachwarning},
@code{slicer-igt-pivotcalibration}, ...) and @code{slicer-igsio-common}
are deprecated names of these packages.")))

 (entry (commit "b62611c58991d08f8e2e7b2f930332efc8f34507")
        (title (en "Slicer 5.12: command-line modules, CropVolume and the Extension Wizard"))
        (body
         (en "@code{slicer-all-5.12} now also installs the 33 command-line
(CLI) modules Slicer builds by default, such as Threshold Scalar Volume,
Grayscale Model Maker and N4ITK Bias Field Correction, each as its own
@code{slicer-@var{name}-5.12} package, the CropVolume module, and the
Extension Wizard (@code{slicer-extensionwizard-5.12}).

With the @command{slicerExtensionWizard} command of @code{slicer-5.12} you
can create an extension with scripted, loadable and CLI modules and build
it against the packages with CMake alone; see
@file{doc/slicer-development.md}.")))

 (entry (commit "2073d05491bef302e531f5e82d0c494e8052fad5")
        (title (en "@code{slicer-next} is now @code{slicer-preview}; Slicer 5.12 is a development kit"))
        (body
         (en "The Slicer preview stack, which follows Slicer main, is now
called @code{slicer-preview} (and @code{slicer-all-preview}), with version
@code{5.13.0+@var{date}}, the date of the Slicer commit it builds.  The
@code{slicer-next} names are gone: please update your manifests.

The installed @code{slicer-5.12} is now a Slicer development kit as well as
the application: modules and extensions build against it with CMake, as
against a Slicer build tree, and the same packages make up the runtime.
Slicer runs without its launcher and installs Python packages with
@code{pip_install} into your user directory.  Slicer-Liver, LayerDM and
SlicerSOFA are built this way.")))

 (entry (commit "75f81361b5f2db0cfdf8112bec36765ad138885f")
        (title (en "Channel signing keys: hardware-held signer, one key retired"))
        (body
         (en "Commits to this channel are now signed day to day with
Rafael Palomar's personal signing subkey @code{6535 1744 FC42 6D6D E571
B84A 3553 0619 B58A D70A}, which is held on hardware tokens, so every
signature needs a physical touch.  The SystoleOS maintainer key becomes an
offline backup signer, and the SystoleOS automation key keeps signing for
CI.

The subkey @code{53A2 D043 E0DC 9249 DF75 ABB6 65D8 96E0 0C10 1DDF} is no
longer authorized to sign.  It signed the channel introduction, and that
introduction stays valid: @command{guix pull} checks the introduction
signer only on the introduction commit.  Nothing changes for you; keep
your @code{channels.scm} as it is.")))

 (entry (commit "346e02e5bcd67e57cf201549fd4bc15c7729510c")
        (title (en "vtkAddon variants renamed after their Slicer stack"))
        (body
         (en "@code{vtkaddon-9.5} and @code{vtkaddon-9.6} are now
@code{vtkaddon-for-slicer-5.10} and @code{vtkaddon-for-slicer-5.12}.
vtkAddon has no releases of its own; the old suffix named the VTK version
each variant links against.  The new names match
@code{ctk-for-slicer-5.12} and @code{pythonqt-commontk-for-slicer-5.12}.
The old names still work as deprecated aliases, so manifests keep
working, but please update them.  Packages that depend on vtkAddon
rebuild because the package name is part of the store path; nothing else
changes.")))

 (entry (commit "2c00922dbe4b16e2b250c42f4bf77cbe1d00635e")
        (title (en "Slicer 5.8 and 5.10 stacks are frozen"))
        (body
         (en "Only two Slicer stacks are maintained from now on: the stable
@code{slicer-5.12}/@code{slicer-all-5.12}, which follows upstream 5.12.x
releases, and the @code{slicer-next} preview, which follows Slicer main.

The @code{slicer-5.8} and @code{slicer-5.10} stacks are frozen: their
packages stay in the channel and keep evaluating, but they get no further
updates or fixes.  Please move to @code{slicer-all-5.12}.

The 5.12 stack also gets two fixes that rebuild it: SlicerExecutionModel is
now built against the stack's own ITK (5.4.6), so Slicer no longer loads a
second ITK (5.4.0) and VTK (9.2) alongside its own, and the whole stack now
uses one MPI implementation (Open MPI) instead of mixing MPICH and Open
MPI.  The frozen stacks keep both problems.")))

 (entry (commit "d8ba47c2fbfc060342332bacec5c3fe0ce6d683e")
        (title (en "Slicer 5.12.4, now with SimpleITK"))
        (body
         (en "@code{slicer-5.12} and its modules move to upstream's 5.12.4
bug-fix release (markups, segment editor, layout and rendering fixes), with
@code{vtk-slicer-9.6} following Slicer's VTK fork to its matching commit.
The whole 5.12 stack rebuilds as a consequence.

This update also fixes @code{slicer-all-5.12} profiles in which Slicer could
not import its own Python modules or VTK and crashed at startup: the CTK
packages no longer declare a @env{SLICER_PYTHONPATH} search path that
overrode Slicer's.

@code{slicer-all-5.12} now includes SimpleITK through the new
@code{python-simpleitk-bin} package.  Since 5.12, upstream Slicer no longer
builds its own SimpleITK fork: it installs the stock SimpleITK wheel from
PyPI, with ITK linked statically inside it, and @code{sitkUtils} exchanges
images with Slicer through numpy.  @code{python-simpleitk-bin} installs that
same wheel (2.5.5, with the hashes Slicer pins) rather than building it from
source, so Slicer's embedded Python sees exactly what upstream ships; it is
available on x86_64 and aarch64 only.  The Slicer 5.8 and 5.10 stacks are
unchanged and still ship without SimpleITK.")))

 (entry (commit "95b6be5bd1f0f44d6860add5fdb105667f454713")
        (title (en "Slicer 5.12.2 stack and slicer-next preview (scaffold)"))
        (body
         (en "New packages @code{slicer-5.12} and @code{slicer-all-5.12} track
upstream's current stable 5.12.2, with the matching dependency variants
(@code{vtk-slicer-9.6}, @code{itk-slicer} 5.4.6, @code{ctk-for-slicer-5.12}).
@code{slicer-next} tracks the 5.13 preview (Slicer main) on the same
dependency stack.  All patches are rebased and apply cleanly, but binary
verification on the build farm is still pending -- consider these packages
experimental until then.")))

 (entry (commit "8395c62440fd096b147b3918fc7a85b6aad32b61")
        (title (en "Slicer packages no longer set PYTHONPATH"))
        (body
         (en "The @code{slicer-5.8} and @code{slicer-5.10} packages no longer
declare a @env{PYTHONPATH} native search path.  Guix dropped profile-level
@env{PYTHONPATH} in 2021; a profile containing Slicer would force Slicer's
Python 3.11/3.12 module paths onto every other Python interpreter in that
profile.  Slicer's own module discovery is unaffected: the
@env{SLICER_PYTHONPATH} search path remains and Slicer builds its in-process
Python path from it at startup.  To use Slicer's Python modules from a plain
@command{python3}, set @env{PYTHONPATH} from @env{SLICER_PYTHONPATH}
explicitly.")))

 (entry (commit "89c36d9555e196fc820e2ac7f444d88b5bf4b5d9")
        (title (en "guix.moe substitutes are now opt-in"))
        (body
         (en "The @code{systole-transformation-guix} procedure no longer
authorizes the community-run @code{cache-cdn.guix.moe} substitute server by
default.  Pass @code{#:community-substitutes? #t} to keep using it.  The
public installer images still opt in so that binary substitutes for the
Slicer stack remain available; systems built directly from the
transformations now default to nonguix substitutes only.")))

 (entry (commit "3ab96c4050668d958364b1960c8070b4409aa496")
        (title (en "Security update: libarchive 3.8.1 and teem r7265"))
        (body
         (en "@code{libarchive-slicer} moves from the 2022 3.6.1 snapshot to
Slicer's @code{slicer-v3.8.1-2025-06-01} branch, picking up CVE-2022-36227
and the 2025 RAR series fixes (CVE-2025-5914 through CVE-2025-5918).
@code{teem-slicer} moves from a 2015 snapshot to
@code{slicer-2025-05-18-r7265}.  Both pins match what upstream Slicer
requires from 5.10 on.  Slicer packages rebuild as a consequence.")))

 (entry (commit "5ad4d83dd58fe755570daebecc74aad4e6756f20")
        (title (en "Slicer 5.10 stack available"))
        (body
         (en "A complete, parallel 3D Slicer 5.10.0 stack is now available:
@code{slicer-5.10}, per-module packages, and the @code{slicer-all-5.10}
meta-package, together with the matching dependency variants
(@code{vtk-slicer-9.5}, @code{itk-slicer} 5.4.4, @code{ctk-for-slicer-5.10},
Python 3.12).  The 5.8 stack is unchanged.")))

 (entry (commit "6bfc86f699eb74dca9027c1f6b2e69b6a983d1e1")
        (title (en "Python-enabled packages are now canonical; -python names removed"))
        (body
         (en "Python support became a hard requirement across the Slicer
stack, and the separate @code{-python} package family was folded into the
canonical names: use @code{ctk}, @code{vtk-slicer}, @code{vtkaddon},
@code{slicer-5.8}, @code{igsio}, @code{slicer-igt}, etc.  The former
@code{*-python} names (e.g. @code{slicer-python-5.8},
@code{slicer-python-all-5.8}) no longer exist; non-Python private bases are
unexported.")))
 )
