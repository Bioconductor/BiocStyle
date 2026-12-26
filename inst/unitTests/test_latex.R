test_maketitle <- function()
{
    if (!nzchar(Sys.getenv("PDFLATEX", Sys.which("pdflatex"))))
        DEACTIVATED("pdflatex: command not found")
    dir <- system.file("unitTests", "cases", package = "BiocStyle")
    lst <- list.files(dir, pattern = "^maketitle_test_[0-9]*[.]Rnw$",
                      full.names = TRUE)
    fns <- list.files(".", all.files = TRUE)
    on.exit(file.remove(setdiff(list.files(".", all.files = TRUE), fns)))
    for (rnw in lst) tools::texi2pdf(utils::Sweave(rnw), quiet = FALSE)
}
