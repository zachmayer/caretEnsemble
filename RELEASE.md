# Releasing caretEnsemble to CRAN

1. On `main`: `Version:` in `DESCRIPTION` is higher than CRAN's, and `NEWS.md` and `cran-comments.md` say what changed.
2. `make check-many-preds check-rev-dep` passes.
3. `gh workflow run monthly.yml -f submit=true` checks `main` on five versions of R, R-devel included, and uploads it if
   all pass. It takes about an hour.
4. **Only the maintainer can do this:** CRAN mails you a link. Open it and confirm. Until then, CRAN does nothing.

If CRAN asks for changes, make them, raise `Version:`, and start again. Nothing is left to do once CRAN accepts:
[its mirror](https://github.com/cran/caretEnsemble/tags) tags every version.
