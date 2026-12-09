# Channel authentication

Guix channels can be cryptographically authenticated: every commit is
signed by an authorized key, and users pull with a *channel
introduction* (first authorized commit + signer fingerprint) that lets
`guix pull` verify the whole history.  For a medical-imaging OS channel
this is a headline supply-chain property — without it, anyone who can
push (or MITM the transport) can change what every deployment builds.

The repository already carries the two required files:

- `.guix-authorizations` — the set of OpenPGP keys allowed to sign
  commits.  These are the `[S]` **subkey** fingerprints of the SystoleOS
  signing identities (see *Signing identities* below).  During the
  Since 2026-12-09 the day-to-day signer is Rafael's personal `[S]`
  subkey `6535 1744 … B58A D70A` (of `6513 C724 8D7B ECE2 EC1B D34B 7035
  0DAD 507F A72F`), held on two hardware tokens so every signature needs a
  touch.  The SystoleOS maintainer key is an offline backup signer; the
  automation key signs for agents and CI.  The personal `[SA]` subkey
  that signed the introduction was removed; the introduction remains
  valid, since guix checks the introduction signer only on the
  introduction commit.
- This runbook.

**ACTIVATED 2026-07-24**: introduction commit
`0898d41446ecbd6eddcbf5d78beae63f7e8a4069`, fingerprint
`53A2 D043 E0DC 9249 DF75  ABB6 65D8 96E0 0C10 1DDF` (the ed25519 [SA]
signing subkey -- guix authenticates against the fingerprint of the key
that actually signs, i.e. the SUBKEY, not the primary; both signing
subkeys are authorized in `.guix-authorizations`, the primary key is
published on the `keyring` branch).  `guix git authenticate` passes and
its pre-push/post-merge hooks are installed in maintainers' clones.
The runbook below is kept for reference and for key additions/rotations:

## Activation runbook

1. Decide which key signs the channel.  A personal key works; a
   dedicated project key (kept offline, subkeys for signing) is better
   for bus-factor and rotation.  Update `.guix-authorizations` if the
   choice differs from the current entry.

2. Publish the public key.  Convention is a `keyring` branch holding
   the armored export:

   ```sh
   gpg --export --armor 6513C7248D7BECE2EC1BD34B70350DAD507FA72F > rafael.key
   git checkout --orphan keyring
   git rm -rf . && git add rafael.key && git commit -m "Add rafael's key"
   git push origin keyring
   git checkout main
   ```

3. Enable commit signing for this repository:

   ```sh
   git config user.signingkey 6513C7248D7BECE2EC1BD34B70350DAD507FA72F
   git config commit.gpgsign true
   ```

4. Make the **introduction commit**: the first *signed* commit that
   contains `.guix-authorizations`.  Any signed commit touching the
   file after signing is enabled qualifies:

   ```sh
   git commit --allow-empty -S -m "[ENH][channel] Introduce channel authentication"
   INTRO=$(git rev-parse HEAD)
   gpg --fingerprint 6513C7248D7BECE2EC1BD34B70350DAD507FA72F
   ```

5. Publish the introduction in `README.md` and everywhere the channel
   is configured, e.g.:

   ```scheme
   (channel
    (name 'guix-systole)
    (url "https://github.com/systoleos/guix-systole")
    (branch "main")
    (introduction
     (make-channel-introduction
      "<INTRO commit hash>"
      (openpgp-fingerprint
       "6513 C724 8D7B ECE2 EC1B  D34B 7035 0DAD 507F A72F"))))
   ```

   Update: `channels-lock.scm`, `%guix-systole-channel` in
   `systole/systole/transformations.scm` (it currently installs the
   channel *without* an introduction, unlike the nonguix entry next to
   it), the ivs-infrastructure Cuirass specification, and the docs.

6. From that commit on, **every** commit to `main` must be signed by an
   authorized key, including merge commits.  CI note: GitHub's
   squash/rebase buttons produce commits signed by GitHub's key (not
   authorized) — merge locally and push, or add a CI check that
   `guix git authenticate` passes:

   ```sh
   guix git authenticate $INTRO \
     "6513 C724 8D7B ECE2 EC1B  D34B 7035 0DAD 507F A72F"
   ```

7. Key management: to add a signer, add their fingerprint to
   `.guix-authorizations` in a commit signed by an *already-authorized*
   key (and export their key to the keyring branch).  Removal works the
   same way.  There is no revocation of history — protect the private
   key accordingly.

## Signing identities

The channel is signed by dedicated **SystoleOS** keys rather than a
personal key.  Each identity has an ed25519 `[C]` primary kept offline
and an ed25519 `[S]` subkey that does the signing.  Guix checks the
fingerprint of the key that made the signature, so
`.guix-authorizations` lists the **subkeys**.

| Identity | Primary `[C]` | Signing subkey `[S]` (authorized) | Expires |
|---|---|---|---|
| `systole-maintainer`: Rafael Palomar (SystoleOS) <rafael.palomar@ous-research.no> | `8E7F 490D 73D8 D873 C191  9D84 7719 CCA4 C78C EBEA` | `C9BB 8076 BC2B 5DDB ECA9  EC02 D5A6 8127 FEA4 6FE1` | 2028-11-09 |
| `systole-automation`: SystoleOS automation <rafael.palomar@ous-research.no> (agents/CI) | `03E1 D895 EB03 768A B21D  B0C1 5479 B8F0 34BC 265C` | `5948 EF7B 52C5 212B 16AD  1EF2 2A70 6BA9 58F6 B1F3` | 2027-11-10 |

The public keys are on the `keyring` branch (`systole-maintainer.key`,
`systole-automation.key`).  The maintainer primary certifies the
automation UID.

**Signing as the maintainer** (in a maintainer clone):

```sh
git config user.signingkey C9BB8076BC2B5DDBECA9EC02D5A68127FEA46FE1!
git config commit.gpgsign true
```

**Transition from the personal key.**

1. A commit signed by a personal subkey (`rafael-s`) adds the two
   SystoleOS subkeys, and the keyring branch gains their public keys.
2. Maintainer and automation commits land on `main`; check that
   `guix git authenticate` passes after each one.
3. A commit signed by the **maintainer** subkey removes the
   personal `rafael` and `rafael-s` entries.

The introduction (`0898d41…`, signer `53A2 D043 …`) does **not**
change.  It only anchors the first commit, and `rafael.key` stays on the
keyring branch so that history remains verifiable.

**Rotation and revocation.**  Guix ignores OpenPGP expiry and revocation.
The only revocation it honours is removing a fingerprint from
`.guix-authorizations`.
- Before an `[S]` subkey expires, issue its successor from the offline
  primary.
- Add the successor here in a commit signed by a key that is still
  authorized.
- Remove the old subkey only after the successor has signed.

Calendar: the automation subkey around 2027-10, the maintainer subkey
around 2028-10.  If the automation key is compromised, remove its line
in a maintainer-signed commit, then revoke the subkey (or its primary).

## Why not activated automatically

Choosing the signing identity and taking on the "every commit signed
forever" commitment is an operator decision; a half-activated channel
(introduction published, then unsigned commits pushed) breaks `guix
pull` for everyone who configured the introduction.  Activate when
ready, then never push unsigned again.
