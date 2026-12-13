##' Summarize a Nonmem run using PsN's sumo
##'
##' Runs the PsN `sumo` command on a Nonmem output control stream and
##' returns the summary as text, or renders it to a pdf file.
##'
##' @param file.lst Path to the Nonmem output control stream. The file
##'     extension is replaced by `.lst`, so the input control stream
##'     (e.g. `.mod`) can be given as well.
##' @param pdf If `FALSE` (default) or `NULL`, the `sumo` output is
##'     returned as a character vector. If `TRUE`, the output is
##'     rendered to `sumores.pdf`. A character string is used as the
##'     name of the pdf file.
##' @return If `pdf` is `FALSE`, a character vector with the lines of
##'     the `sumo` output. Otherwise, the path to the generated pdf
##'     file.
##' @details PsN must be installed, and `sumo` must be available on
##'     the system path. Generating a pdf requires a working LaTeX
##'     installation (e.g. via `tinytex`).
##' @examples
##' \dontrun{
##' res <- sumoPrint("models/run1.lst")
##' cat(res, sep = "\n")
##' }
##' @importFrom rmarkdown render
##' @importFrom rmarkdown pdf_document
##' @export

sumoPrint <- function(file.lst,pdf=FALSE){
  if(is.null(pdf)) pdf <- FALSE
  if(isTRUE(pdf)) pdf <- "sumores.pdf"

  file.lst <- fnExtension(file.lst,"lst")
  
  sumotemp <- tempfile()
  system(sprintf("sumo %s > %s",file.lst,sumotemp))
  mytext <- readLines(sumotemp)
  if(!isFALSE(pdf)){
    mytext <- c("```",mytext,"```")
    rmd <- fnExtension(pdf,".Rmd")
    cat(mytext, sep="  \n", file = rmd)
    suppressMessages(render(rmd, output_format=pdf_document(),output_file=pdf))
    return(invisible(pdf))
  }
  return(mytext)
}
