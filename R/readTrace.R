##' Read and format parameter estimation iterations
##'
##' Reads iterations from the `.ext` file of a Nonmem run and formats
##' them for plotting with `plotTrace()`. ISAMPLE pre-processing
##' iterations are removed, burn-in and SAEM iterations are
##' identified, labels are added, and fixed parameters are dropped.
##'
##' @param file.mod Nonmem model file. The `.ext` file is looked for
##'     next to it or in the latest `<model>_dirN` sub-folder.
##' @param pars A parameter table used to label parameters (e.g. from
##'     `createParameterTable()`).
##' @param label.by Column used to merge `pars` with the iterations,
##'     usually "parameter".
##' @param col.label Column in `pars` to use as panel labels. Default
##'     is "label".
##' @param tableno Passed to `NMdata::NMreadExt()`.
##' @param ... Passed to `NMdata::NMreadExt()`.
##' @return A data.table of iterations with untransformed values. If
##'     `pars` has a `trans` column, it is included so `plotTrace()`
##'     can transform the values. The name of the label column is
##'     stored in the attribute "col.label", which `plotTrace()` uses.
##' @import data.table
##' @importFrom NMdata NMreadExt fnExtension mergeCheck
##' @export
readTrace <- function(file.mod,pars=NULL,label.by="parameter",col.label=NULL,tableno="all",...){
    ## model <- modelPaths(file.mod)
  
  ## file.pars.rds <- sprintf("diagnostics/models/%s/partab_full_%s.rds",model$run,model$runno)
  ## pars <- readRDS(file.pars.rds)

  ## If ext is not found next to .mod, this is automatically looking for it in subfolders
  file.ext <- fnExtension(file.mod,".ext")
  file.ext <- findExt(file.ext)

  iters <- try(NMreadExt(file=file.ext,return="iterations",as.fun="data.table",tableno=tableno,...))
  if(inherits(iters,"try-error")||is.null(iters)){
    message("No iterations found in ext file.")
    return(invisible(NULL))
  }
  
  if(FALSE) {
    
    ## ISAMPLE for NONMEM/SAEM setting options. 
    #TODO: this will fail if ISAMPLE preprocessing + burn-in iterations goes below 200 
    #TODO: a better way would be to check if the negative iterations re-start: iters[,ISAMPLE:=ifelse(any(lead(ITERATION)<ITERATION), 1, 0)

    iters[, REC := .I]

    # check for isample activity: a negative ITERATION followed by a lower one
    ## marks the end of an ISAMPLE block
    isample.end <- iters[shift(ITERATION, type = "lead") < ITERATION & ITERATION < 0,
                         .(parameter, iend = REC)]

    if (nrow(isample.end) > 0) {
      ## first row per parameter
      isample.start <- iters[, .(istart = REC[1]), by = parameter]
      isample.remove <- isample.start[isample.end, on = "parameter", nomatch = NULL]
      ## expand each start/end pair into the full range of rows
      isample.remove.reduce <- isample.remove[, .(REC = istart:iend),
                                              by = .(parameter, istart, iend)]
      ## remove ISAMPLE iteration rows from iters
      iters <- iters[!isample.remove.reduce, on = c("parameter", "REC")]
    }
  }

  
  ## ISAMPLE (NONMEM/SAEM): negative iterations restarting (next value lower)
  ## marks the end of an ISAMPLE pre-processing block. Drop all rows up to and
  ## including the last such restart within each parameter. No threshold on
  ## the number of iterations is needed.
  iters[, isample.end := ITERATION < 0 & shift(ITERATION, type = "lead") < ITERATION, by = label.by]
  iters[is.na(isample.end), isample.end := FALSE]
  iters <- iters[iters[, rev(cumsum(rev(isample.end))) == 0, by = label.by]$V1]
  iters[, isample.end := NULL]


  # iters <- iters[ITERATION<(-200)|ITERATION>0]
  iters[,ITERPLOT:=ITERATION]
  iters[ITERATION<0,ITERPLOT:=ITERATION-max(ITERATION)-1]
  iters[ITERATION<0,type.iter:="Burn-in"]
  iters[ITERATION>=0,type.iter:="SAEM"]


  ## if(is.null(pars)){
  ##     iters.plot <- iters
  ##     iters.plot[,symbol2:=parameter]
  ## } else {
  ##     iters <- mergeCheck(iters,pars[,.(parameter,symbol)],by="parameter",all.x=T,quiet=T)
  ##     iters[,symbol2:=paste(par.name,symbol)]
  ##     ## not exactly sure about this step
  ##     iters.plot <- iters[!is.na(symbol)&table.step=="SAEM"]
  ## }
    
  iters <- mergeLabel(iters,tab.label=pars,by=label.by,col.label=col.label)
  if(is.null(col.label)) col.label="label"
## iters <- mergeLabel(iters,tab.label=pars,by=label.by,col.label="par.name")


  if("FIX" %in% colnames(iters)) {
    iters <- iters[is.na(FIX)|FIX!=1]
  } else {
    ## selecting parameters with more than one value - i.e. not fixed
    iters <- merge(iters[,uniqueN(value),by=parameter][V1>1,.(parameter)],iters,all.x=T)
  }
  
  
  #order by par.type
  ## iters[, par.type := factor(par.type, levels = c("THETA", "OMEGA", "SIGMA"))]
  ## iters[, label := factor(label, levels = arrange(iters,par.type,i) %>% pull(label) %>% unique())]
  ##   pars[,label := reorder2(get(col.label),match.order,i,j)]

  iters[, match.order := match(par.type, c("THETA", "OMEGA", "SIGMA", "OBJ"))]
  iters[,(col.label) := reorder2(get(col.label),match.order,i,j)]
  iters[,match.order:=NULL]

  ## carry the trans column along so plotTrace() can transform
  ## values. Values are kept untransformed here.
  if(!is.null(pars) && "trans"%in%colnames(pars) && !"trans"%in%colnames(iters)){
    iters <- mergeCheck(
      iters
     ,
      as.data.table(pars)[,c(label.by,"trans"),with=FALSE]
     ,all.x=TRUE
     ,by=label.by
     ,quiet=TRUE
    )
  }

  setattr(iters,"col.label",col.label)
  iters
}
