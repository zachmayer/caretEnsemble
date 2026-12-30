# Releasing caretEnsemble to CRAN

1. `make check-many-preds check-rev-dep` passes.
2. On `main`, all checks are green, `Version:` in `DESCRIPTION` is higher than CRAN's, `NEWS.md` says what changed, and
   `cran-comments.md` is true of this version. CRAN wants at most one update every one to two months, and first a look at
   [its own checks](https://cran.r-project.org/web/checks/check_results_caretEnsemble.html).
3. `gh workflow run monthly.yml -f submit=true` checks `main` on five versions of R, R-devel included, and uploads it if
   all pass. It takes about an hour.
4. **Only the maintainer can do this:** CRAN mails you a link. If you asked for this release, open it and confirm. (Anybody
   can upload in your name.) Until then, CRAN does nothing.

This covers what `devtools::release()` and `usethis::use_release_issue()` ask before an upload. GitHub's machines replace
win-builder and R-hub.

If CRAN asks for changes, make them, say how in `cran-comments.md`, raise `Version:`, and start again. Nothing is left
to do once CRAN accepts: [its mirror](https://github.com/cran/caretEnsemble/tags) tags every version.
