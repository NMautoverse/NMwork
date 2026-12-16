##' Simulate and generate VPC plots for a Nonmem model
##'
##' Runs VPC simulations with `NMsim()`, calculates VPC statistics
##' with tidyvpc for all required stratifications, and generates
##' plots for each layout, split level, and plot version. Nothing is
##' written to disk except the simulation itself; plots are returned.
##'
##' @param file.mod Path to the Nonmem control stream.
##' @param layouts Named list of plot layouts. Each element is a list
##'     with \code{split} (variables to make separate plots by),
##'     \code{facet} (variables to facet by within a plot) and
##'     \code{predcorr} (logical). \code{split} and \code{facet} can be
##'     \code{NULL}.
##' @param versions Optional named list of plot versions. Each element
##'     is a named list of functions taking and returning a ggplot.
##'     All combinations are generated. Example:
##'     \code{list(trans=list(lin=identity,log=function(p)p+scale_y_log10()))}.
##' @param filters Passed to `NMsim()`. Use e.g. to include BLQ
##'     samples.
##' @param table.vars Passed to `NMsim()`. Must include PRED (if
##'     prediction-corrected VPCs are requested) and Y.
##' @param carry.out Additional columns to carry out from the
##'     simulation. TIME, EVID, DV, stratification variables and
##'     \code{col.bin} are always included.
##' @param col.bin If provided, non-prediction-corrected VPCs are
##'     binned by this column (e.g. nominal time). If NULL, ntile
##'     binning with \code{nbins} bins is used.
##' @param nbins Number of bins for ntile binning.
##' @param qpred Quantiles. Passed to `tidyvpc::vpcstats()`.
##' @param conf.level Passed to `tidyvpc::vpcstats()`.
##' @param lab.y y-axis label.
##' @param name.sim Passed to `NMsim()`.
##' @param subproblems Passed to `NMsim()`.
##' @param seed.R Passed to `NMsim()`.
##' @param simres Optional simulation results (as returned by
##'     `NMreadSim()`). If provided, no simulation is run.
##' @param ... Additional arguments passed to `NMsim()`, like
##'     \code{nc}, \code{sge}, \code{recycle}, \code{file.res}.
##' @return A list with
##' \itemize{
##' \item plots Named list of ggplot objects.
##' \item dt.plots A data.table with one row per plot describing
##'     layout, prediction correction, split and facet variables,
##'     split level and version. Use it to select plots, e.g.
##'     \code{res$plots[res$dt.plots[layout=="pcorr_all"&trans=="log",name]]}.
##' \item stats List of tidyvpc objects, one per stratification.
##' \item simres The simulation results (observation records only).
##' }
##' @import data.table
##' @import ggplot2
##' @import tidyvpc
##' @importFrom NMsim NMsim NMreadSim
##' @importFrom stats reformulate setNames
##' @export

NMvpc <- function(file.mod, layouts, versions=NULL, filters=NULL,
                  table.vars=c("PRED","IPRED","Y"), carry.out=NULL,
                  col.bin=NULL, nbins=8, qpred=c(0.05,0.5,0.95),
                  conf.level=0.95, lab.y="Concentration",
                  name.sim="vpc", subproblems=100, seed.R=43,
                  simres=NULL, ...){

#### Section start: dummy variables, only not to get NOTE's in package checks ####
  if(FALSE) {
    EVID <- NMREP <- model.sim <- TIME <- DV <- Y <- PRED <- NULL
    NSTRAT <- stratvars <- predcorr <- layout <- level <- name <- NULL
  }
### Section end: dummy variables

    if(is.null(names(layouts)) || any(names(layouts)=="")){
        stop("`layouts` must be a named list.")
    }

#### Layouts as a table. split and facet are list columns
    dt.lay <- rbindlist(lapply(names(layouts),function(nm){
        x <- layouts[[nm]]
        vars.split <- sort(unique(as.character(x$split)))
        vars.facet <- unique(as.character(x$facet))
        data.table(layout=nm,
                   predcorr=isTRUE(x$predcorr),
                   split=list(vars.split),
                   facet=list(vars.facet),
                   stratvars=paste(sort(unique(c(vars.split,vars.facet))),collapse=":"))
    }))
    ## layouts with same stratification and predcorr share stats
    dt.lay[,NSTRAT:=.GRP,by=.(stratvars,predcorr)]

    strat.vars <- unique(unlist(c(dt.lay$split,dt.lay$facet)))

#### Simulate
    if(is.null(simres)){
        path.res <- NMsim(
            file.mod=file.mod,
            filters=filters,
            table.vars=table.vars,
            carry.out=unique(c("TIME","EVID","DV",strat.vars,col.bin,carry.out)),
            name.sim=name.sim,
            subproblems=subproblems,
            seed.R=seed.R,
            ...
        )
        simres <- NMreadSim(path.res,wait=TRUE)
    }
    simres <- as.data.table(simres)[EVID==0]

    cols.miss <- setdiff(c(strat.vars,col.bin),colnames(simres))
    if(length(cols.miss)){
        stop("Columns not found in simulation results: ",paste(cols.miss,collapse=", "))
    }

    ## observations from the first replicate (in-sample VPC)
    data.obs <- simres[NMREP==NMREP[1]]
    if("model.sim"%in%colnames(data.obs)) data.obs <- data.obs[model.sim==model.sim[1]]

#### VPC statistics for one stratification
    calcStats <- function(vars.strat,pcorr){
        o <- observed(data.obs,x=TIME,y=DV) |>
            simulated(simres,x=TIME,y=Y)
        if(length(vars.strat)) o <- stratify(o,reformulate(vars.strat))
        if(pcorr || is.null(col.bin)){
            o <- binning(o,bin="ntile",nbins=nbins,xbin="xmean")
        } else {
            o <- eval(substitute(binning(o,bin=COL),list(COL=as.name(col.bin))))
        }
        if(pcorr) o <- predcorrect(o,pred=PRED)
        vpcstats(o,qpred=qpred,conf.level=conf.level)
    }

#### Split VPC statistics into a list with one element per split level
    splitStats <- function(stats,vars.split){
        els <- c("obs","stats",".stratbin","strat")
        if(!length(vars.split)) return(list(all=stats[els]))
        sp <- lapply(setNames(els,els),function(e){
            if(is.null(stats[[e]])) return(NULL)
            split(as.data.table(stats[[e]]),by=vars.split)
        })
        levs <- names(sp$obs)
        setNames(lapply(levs,function(l) lapply(sp,function(x) x[[l]])),levs)
    }

#### Stats and base plots
    all.stats <- list()
    base <- list()
    for(ns in unique(dt.lay$NSTRAT)){
        lay.s <- dt.lay[NSTRAT==ns]
        vars.strat <- unique(c(lay.s$split[[1]],lay.s$facet[[1]]))
        pcorr <- lay.s$predcorr[1]
        stats <- calcStats(vars.strat,pcorr)
        all.stats[[paste0(ifelse(pcorr,"pcorr","raw"),"_",
                          ifelse(length(vars.strat),gsub(":","_",lay.s$stratvars[1]),"all"))]] <- stats

        for(nl in seq_len(nrow(lay.s))){
            L <- lay.s[nl]
            vars.split <- L$split[[1]]
            vars.facet <- L$facet[[1]]
            subs <- splitStats(stats,vars.split)
            for(lev in names(subs)){
                p <- plot_vpc(.vpcdata=subs[[lev]],.predcorr=pcorr,.y_axis_lab=lab.y)+
                    labs(subtitle=lev)
                if(length(vars.facet)){
                    p <- p+facet_wrap(vars.facet,scales="free",ncol=2)
                }
                base[[length(base)+1]] <- list(
                    p=p,
                    info=data.table(layout=L$layout,
                                    predcorr=pcorr,
                                    split=paste(vars.split,collapse=" "),
                                    facet=paste(vars.facet,collapse=" "),
                                    level=lev))
            }
        }
    }

#### Apply all combinations of versions
    if(!length(versions)) versions <- list(version=list(default=identity))
    dt.vers <- do.call(CJ,c(lapply(versions,names),sorted=FALSE))

    out <- unlist(lapply(base,function(b){
        lapply(seq_len(nrow(dt.vers)),function(r){
            p <- b$p
            for(v in names(versions)) p <- versions[[v]][[dt.vers[[v]][r]]](p)
            list(p=p,info=cbind(b$info,dt.vers[r]))
        })
    }),recursive=FALSE)

    dt.plots <- rbindlist(lapply(out,`[[`,"info"))
    parts <- c(list(dt.plots$layout,dt.plots$level),
               lapply(names(versions),function(v) paste(v,dt.plots[[v]],sep="-")))
    dt.plots[,name:=gsub("[^A-Za-z0-9_-]+","_",do.call(paste,c(parts,sep="_")))]
    setcolorder(dt.plots,"name")

    plots <- setNames(lapply(out,`[[`,"p"),dt.plots$name)

    list(plots=plots,dt.plots=dt.plots,stats=all.stats,simres=simres)
}
