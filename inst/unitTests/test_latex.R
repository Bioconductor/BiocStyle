test_maketitle <- function()
{
    if (!nzchar(Sys.getenv("PDFLATEX", Sys.which("pdflatex"))))
        DEACTIVATED("pdflatex: command not found")
    dir <- system.file("unitTests", "cases", package = "BiocStyle")
    lst <- list.files(dir, pattern = "^maketitle_test_[0-9]*[.]Rnw$",
                      full.names = TRUE)
    fns <- list.files(".", all.files = TRUE)
    on.exit(file.remove(setdiff(list.files(".", all.files = TRUE), fns)))
    ## tinytex::latexmk(), unlike tools::texi2pdf(), installs missing LaTeX
    ## packages on TinyTeX, as rmarkdown::render() does
    for (rnw in lst) tinytex::latexmk(utils::Sweave(rnw))
}
