# SCMUtilsBundle

This bundle vendors MIT SCMUtils into the shared package workspace in a form we can
adapt for `LispPadDev`, future visionOS work, and later Emmy-derived Scheme
integration.

Layout:

- `Upstream/scmutils-20230902`
  Source snapshot imported from MIT SCMUtils. Compiled MIT Scheme artifacts such
  as `.bci` files and `mechanics.com` are intentionally left out because the
  current port effort is source-based.
- `LispKit/scmutils-20230902`
  LispKit-facing working copy generated from `Upstream`.
- `Bootstrap/scmutils_lispkit_bootstrap.scm`
  Bootstrap loader that drives the LispKit copy directly instead of going
  through MIT Scheme's loader/environment machinery.
- `scripts/build_scmutils_bundle.py`
  Deterministic transform script for rebuilding `LispKit/scmutils-20230902`
  from `Upstream/scmutils-20230902`.

Current status:

- The LispKit bootstrap gets through the early `general/*` loads.
- The first source-level blocker is MIT `#!optional` syntax in source forms that
  still need adaptation beyond the current mechanical rewrite surface.

Refresh workflow:

1. Update `Upstream/scmutils-20230902` from the MIT source snapshot if needed.
2. Run:

```bash
python3 scripts/build_scmutils_bundle.py
```

3. Test:

```bash
cd ../swift-lispkit
.build/debug/LispKitRepl -r Sources/LispKit/Resources --- \
  ../SCMUtilsBundle/Bootstrap/scmutils_lispkit_bootstrap.scm
```

## License

This bundle is distributed under GPLv3. It vendors MIT SCMUtils
(`GPL-2.0-or-later`) and is intended to be consumed by the GPLv3
`LispPadDev` app distribution.
