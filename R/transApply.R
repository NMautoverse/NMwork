### transformed values for reporting
### do not transform se or rse

## notice, so far works by ref

transApply <- function(data,cols,cols.new,col.trans="trans"){
  
  if(missing(cols)) cols <- NULL
  if(is.null(cols)) cols <- c("est","CI.l","CI.u","CI.l.boot","CI.u.boot")
  if(missing(cols.new)) cols.new <- NULL
  if(!is.null(cols.new))
    if(length(cols.new)!=length(cols)) stop("cols and cols.new must be of equal length")

  if(any(duplicated(cols))) stop("cols must be unique")
  if(any(duplicated(cols.new))) stop("cols.new must be unique")
  cols <- cols[cols%in%colnames(data)]
  cols.new <- cols.new[cols%in%colnames(data)]

  if(!is.null(cols.new)){
    data[,(cols.new) := .SD,.SDcols=cols.trans]
    cols <- cols.new
  }


  data[get(col.trans)%in%c("log","logTrans"),(cols):=lapply(.SD,exp),.SDcols=cols]
  data[get(col.trans)%in%c("logit"),(cols):=lapply(.SD,invlogit),.SDcols=cols]

  data
}
