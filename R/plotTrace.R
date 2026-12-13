## 2025-01-17. changed so it doesn't rely on a path to a parameter table. But now it wants a pars object containing parameters and symbol. Would be good if the name of column used for symbol could be specified.

## cutoffs for separation of type.iter should be added

##' Plot parameter estimation iterations
##'
##' @param file.mod NONMEM model file, must be completed run
##' @param pars a parameter table to map NONMEM parameters to their labels
##' @param label.by a column in the parameter table which will be used for merging the parameter table and the parameter labels in the .ext file, as read by `NMdata::NMreadExt()`. usually this column is 'parameter' and has values such as 'THETA1', 'THETA2', .... , 'OMEGA(1,1)', 'OMEGA(2,2)', ... 'SIGMA(1,1)',  etc.
##' @param col.label the column in the parameter table which we will use for labeling the plot panels.
##' @param transform If `TRUE`, apply the transformations in the
##'     `trans` column to the values before plotting. The `trans`
##'     column is taken from `pars` if available, otherwise from
##'     `data`.
##' @param tableno Passed to `NMdata::NMreadExt()`.
##' @param data Optional result of `readTrace()`. If provided,
##'     `file.mod`, `tableno` and `...` are not used, and `pars` is
##'     only used for `transform`.
##' @param return return "plot" (default) or "data" (formatted iterations in data.frame)
##' @param ... Passed to `NMdata::NMreadExt()`. 
##' @seealso readTrace
##' @import data.table
##' @import ggplot2
##' @importFrom NMdata mergeCheck
##' @export

plotTrace <- function(file.mod,pars=NULL,label.by="parameter",col.label=NULL,transform=FALSE,tableno="all",data=NULL,return="plot",...){

  if(is.null(data)){
    if(missing(file.mod)) stop("Provide either `file.mod` or `data` (from `readTrace()`).")
    iters <- readTrace(file.mod=file.mod,pars=pars,label.by=label.by,
                       col.label=col.label,tableno=tableno,...)
  } else {
    if(is.null(col.label)) col.label <- attr(data,"col.label")
    ## copy so transforming does not modify the user's object
    iters <- copy(as.data.table(data))
  }
  if(is.null(col.label)) col.label <- attr(iters,"col.label")
  if(is.null(col.label)) col.label <- "label"
  if(!col.label%in%colnames(iters)) stop(sprintf("Label column `%s` not found in data.",col.label))

  if(transform){
    col.trans <- "trans"
    ## pars takes precedence over a trans column already in data
    if(!is.null(pars) && col.trans%in%colnames(pars)){
      if(col.trans%in%colnames(iters)) iters[,(col.trans):=NULL]
      iters <- mergeCheck(
        iters
       ,
        as.data.table(pars)[,c(label.by,col.trans),with=FALSE]
       ,all.x=TRUE
       ,by=label.by
       ,quiet=TRUE
      )
    }
    if(!col.trans%in%colnames(iters)){
      stop("`transform=TRUE` requires a `trans` column in `pars` or in `data`.")
    }
    iters <- transApply(iters,col.trans=col.trans,cols="value")
  }

  if(return=="data") return(iters)
  
  p1 <- ggplot(iters,
               aes(ITERPLOT,value,colour=type.iter))+
    geom_line()+
    facet_wrap(col.label, scales="free")+
    labs(x="Iteration",y="",colour="")

  p1
}


## if file.ext is found, return it. If not, look for file_XXXX/file.ext
findExt <- function(path, prefix = NULL){
  ## use the file if it exists
  if(file.exists(path)) return(path)

  dir.parent <- dirname(path)
  fn <- basename(path)
  if(is.null(prefix)) prefix <- fnExtension(fnAppend(fn, "dir"),"")

  ## candidate directories: prefix followed by digits only
  dirs <- list.files(dir.parent,
                     pattern = paste0("^", prefix, "[0-9]+$"),
                     full.names = TRUE)
  dirs <- dirs[dir.exists(dirs)]
  if(!length(dirs)) return(NULL)

  ## pick the directory with the highest number (numeric, not alphabetical)
  nums <- as.numeric(sub(paste0("^", prefix), "", basename(dirs)))
  dir.max <- dirs[which.max(nums)]

  ## look for the file in that directory only
  path.new <- file.path(dir.max, fn)
  if(file.exists(path.new)) return(path.new)
  ## nothing found
  return(NULL)
}
