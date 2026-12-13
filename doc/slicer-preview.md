# Slicer preview

`slicer-preview` is 3D Slicer built from its `main` branch (the next
release in development) with the patch series of `slicer-5.12` rebased
onto it, against the Slicer 5.12 dependency stack.  `slicer-all-preview`
adds every module of that source (the `slicer-<module>-preview` packages,
built like their 5.12 counterparts) and the Python packages Slicer
bundles; install it, as `slicer-all-5.12` for the release.

## Using it

The channel's `main` branch pins a preview that a maintainer updated by
hand.  The `preview` branch follows Slicer main daily; to use it, point
the guix-systole channel at that branch (same channel, same
introduction):

```scheme
(channel
 (name 'guix-systole)
 (url "https://github.com/systoleos/guix-systole")
 (branch "preview")
 (introduction
  (make-channel-introduction
   "0898d41446ecbd6eddcbf5d78beae63f7e8a4069"
   (openpgp-fingerprint
    "53A2 D043 E0DC 9249 DF75  ABB6 65D8 96E0 0C10 1DDF"))))
```

`preview` is `main` plus the newest preview pin, and only moves forward:
switching between `main` and `preview` is a branch change, not a
downgrade.  Substitutes for the preview are on substitutes.systoleos.io
from the morning after each update.

## The daily update

Every day at 18:00 the build hub (hamming) runs
`scripts/slicer-preview-update`
([ADR-0016](https://github.com/OUH-MESHLab/ivs-infrastructure/blob/main/Docs/adr/0016-daily-slicer-preview.md)
of ivs-infrastructure):

1. merge `main` into `preview`;
2. rebase the `Systole-patches-preview` branch of the
   [SystoleOS Slicer fork](https://github.com/SystoleOS/Slicer) onto the
   newest Slicer main;
3. regenerate `patches/slicer-preview/` and the pin of
   `(systole packages slicer-preview)`;
4. build `slicer-all-preview` and run `tests/slicer/smoke-test.py` in it,
   headless;
5. commit to `preview` (signed with the job's own key, authorized in
   `.guix-authorizations`) and push it and the fork branch.

Nothing is pushed unless every step passes.  The job's status is
published as
[slicer-preview-status.json](https://substitutes.systoleos.io/slicer-preview-status.json);
the `preview-health` workflow turns a failure (a patch that no longer
applies, a failed build or smoke test, a job that stopped running) into
an issue labelled `slicer-preview`, and closes it when the update works
again.  The status also lists the dependency pins of Slicer main that
differ from the 5.12 stack: moving that stack is maintainer work on
`main`.

## Fixing a broken update

When a patch stops applying to Slicer main, rebase
`Systole-patches-preview` by hand, resolve the conflict, push the branch,
and let the next run (or `scripts/slicer-preview-update` run locally,
without `--push`) pick it up.  If the fix belongs in the 5.12 series
too, make it there first (doc/forks.md).

To try an update locally:

```bash
scripts/slicer-preview-update --status /tmp/status.json
```

It checks out a local `preview` branch, builds and tests, and commits
locally; it pushes nothing without `--push`.
