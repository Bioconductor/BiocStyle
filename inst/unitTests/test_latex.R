test_maketitle <- function()
{
    has_latex <- (requireNamespace("tinytex", quietly = TRUE) &&
                  tinytex::is_tinytex()) || nzchar(Sys.which("pdflatex"))
    if (!has_latex)
        DEACTIVATED("no LaTeX installation found")

    dir <- system.file("unitTests", "cases", package="BiocStyle")
    fls <- dir(dir, pattern="maketitle_test.*.Rnw", full=TRUE)

    fls <- normalizePath(fls)
    pwd <- setwd(tempdir())
    on.exit(setwd(pwd))

    for (fl in fls) {
        checkTrue(file.copy(fl, rnw <- file.path(tempdir(), basename(fl))))
        tex <- utils::Sweave(rnw)
        ## tinytex::latexmk(), unlike tools::texi2pdf(), installs missing
        ## LaTeX packages on TinyTeX, as rmarkdown::render() does
        pdf <- tinytex::latexmk(tex)
    }
}
