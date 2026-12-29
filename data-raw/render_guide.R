# Run from the package root with rmarkdown and Pandoc available.
# Keep GUIDE.md as the source for both GitHub and the installed guide.
rmarkdown::pandoc_convert("inst/guides/GUIDE.md", from = "gfm", to = "html5",
  output = "inst/guides/guide.html",
  options = c("--standalone", "--toc", "--toc-depth=2", "--wrap=none",
              "--template=data-raw/guide-template.html",
              paste0("--variable=version:", read.dcf("DESCRIPTION")[1, "Version"])),
  wd = getwd())
