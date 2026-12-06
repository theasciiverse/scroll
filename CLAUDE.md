# Scroll (Asciiverse packaging)

Joey Hess's 7DRL 2015 roguelike, packaged for the Asciiverse catalog
(id `scroll`). Upstream is the `upstream` remote
(https://git.joeyh.name/git/scroll.git, `master`, tags like
`1.20250228.2`); our branch is `asciiverse`, tags `vUPSTREAM-av.N`.
Everything we changed is in `PATCHES.md` (one commit each), and
`UPSTREAM.md` is the same for Joey. Never contact upstream.

- Build: `cabal build` (uses `vendor/ncurses`, the fixed Haskell ncurses
  binding); release build `sh asciiverse/build.sh`, smoke test
  `python3 asciiverse/smoke.py stage/scroll`. Heavy builds under
  `systemd-run --user --scope -p MemoryMax=4G`.
- Scroll keeps no files (no saves, settings or logs).
- Catalog drafts: `asciiverse/scroll.toml`, `.md`, `.cast` (copied to
  `hub/catalog` and `hub/site/casts`). Preview: `asciiverse/record-preview.py`.
- Content: the Hard scroll's back is the end of Joyce's Ulysses (Molly
  Bloom). David decided 2026-12-06 to ship it unchanged: historical
  literary texts are not covered by the no-sex-content rule. Do not cut.
- Commit as `David <sandquist@gmail.com>`; no em or en dashes anywhere.
