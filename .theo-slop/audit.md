# Stage 1 audit

All 15 Cort tests exercise observable behavior. Two checks need independent review. Neither warrants deleting a test.

## T1. Cleanup outside the narrowed row is untested

In dired-lsi-tests.el lines 51-77, the only described folder is docs. Narrowing to docs keeps its overlay accessible. Cleanup restricted to that row satisfies the final empty-overlay assertion even if it would leave other rows decorated.

The following in-memory replacement after loading the tests passes all 15 cases on Emacs 30.1.

```elisp
(progn
 (defun dired-lsi--remove-all-overlays ()
   (mapc #'delete-overlay (dired-lsi--overlays-in (point-min) (point-max)))))
```

For verification, create a second described folder, check both overlays before narrowing, then check the whole buffer after disabling and widening. Keep the unrelated overlay assertion.

## T2. Missing overlays can compare equal

In dired-lsi-tests.el lines 114-119, both calls to car can return nil. If the first unchanged refresh drops the overlay and movement leaves it absent, eq succeeds. Adding the second row triggers a fresh render before the count check. Require the original overlay to belong to the current buffer and check its identity after movement. This is a local assertion gap. Other tests can detect overlay loss.

## Remaining checks

The public refresh command validates mode and context. The spacer alias supports existing configurations. The tab and hidden-row comments explain display constraints. The two directory checks in the edit command cover prompting and direct Lisp calls. No redundant wrappers, dead paths, repeated logic, code-restating comments, fixed sleeps or confirmed runtime defects identified.

## VM test environment

```sh
D=/tmp/lsi26631
export LD_LIBRARY_PATH=$D/usr/lib/x86_64-linux-gnu EMACSDATA=$D/usr/share/emacs/30.1/etc EMACSLOADPATH=$D/usr/share/emacs/30.1/lisp EMACSDOC=$D/usr/share/emacs/30.1/etc EMACSPATH=$D/usr/libexec/emacs/30.1/x86_64-linux-gnu HOME=$D
export PATH=$D/usr/bin:$PATH
emacs-nox --dump-file "$EMACSPATH"/emacs-*.pdmp -Q --batch -L . -L "$D/cort" -L "$D/ansi" -l dired-lsi-tests.el -f cort-test-run
```

D contains unpacked Debian Emacs packages and the cort and ansi checkouts pinned in baseline.json.
