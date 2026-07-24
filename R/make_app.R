# One command build. Reads the raw result files in data-raw and produces the
# complete site in docs, which is what GitHub Pages serves.
#
#   Rscript R/make_app.R
#
# Steps: precompute summaries, prerender zip images, export the live app
# into docs/app with shinylive, then build the static page around it.

root <- normalizePath(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
run <- function(script) {
  message("== ", script)
  status <- system2("Rscript", file.path(root, "R", script))
  if (status != 0) stop(script, " failed")
}

run("precompute.R")
run("render_zips.R")

message("== shinylive export")
shinylive::export(file.path(root, "app"), file.path(root, "docs", "app"))

# zip images sit next to the exported app so they stay out of app.json
zdir <- file.path(root, "docs", "app", "plots")
dir.create(zdir, recursive = TRUE, showWarnings = FALSE)
file.copy(list.files(file.path(root, "build", "zips"), full.names = TRUE),
          zdir, overwrite = TRUE)

run("build_site.R")
message("Done. Serve docs locally with: python3 -m http.server -d docs 8000")
