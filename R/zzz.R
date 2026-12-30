resources <- bioconductor.sty <- bioconductor.css <- NULL
.tldepends <- NULL

# resolve paths once during package load
.onLoad <- function(...) {
    resources <<- system.file(package = "BiocStyle", "resources")
    bioconductor.sty <<- file.path(resources, "tex", "Bioconductor.sty")
    bioconductor.css <<- file.path(resources, "html", "bioconductor.css")
    .register_quarto_engines()

    rp <- file.path(resources, "tex", "required-packages.txt")
    lines <- trimws(sub("#.*", "", readLines(rp)))
    .tldepends <<- unique(sort(lines[nzchar(lines)]))
}
