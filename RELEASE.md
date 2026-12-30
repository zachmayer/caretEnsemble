# Releasing caretEnsemble to CRAN

1. Merge a pull request in which `Version:` in `DESCRIPTION` is higher than CRAN's, `NEWS.md` says what changed,
   `cran-comments.md` is true of this version, and `make readme` ran. `make url-check` finds no broken link (r-universe
   answers scripts with 403). CRAN wants at most one update every one to two months, none while
   [its form](https://cran.r-project.org/submit.html) says it is closed, and any problem on
   [its own checks](https://cran.r-project.org/web/checks/check_results_caretEnsemble.html) fixed.
2. On `main`, all checks are green, `make check-many-preds check-rev-dep` passes, and
   `Rscript -e "devtools:::release_checks('.')"` says OK to everything.
3. Once the maintainer says to send it: `gh workflow run monthly.yml -f submit=true` checks `main` on five versions of R.
   If all pass, it checks the file to upload with R-devel, and uploads it. It takes over an hour.
4. **Only the maintainer can do this:** CRAN mails you a link. If you asked for this release and its run is green, open it
   and confirm. (Anybody can upload in your name.) Until then, CRAN does nothing.

This replaces `devtools::release()`. GitHub's machines replace win-builder and R-hub.

If CRAN asks for changes, make them, say how in `cran-comments.md`, raise `Version:`, and start again. Nothing is left
to do once CRAN accepts: [its mirror](https://github.com/cran/caretEnsemble/tags) tags every version.
