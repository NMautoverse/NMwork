##' applies default coding of the trans column

transDefaultCoding <- function(pars,col.trans){
  
    if(!col.trans%in%colnames(pars)){
        pars[,(col.trans):=NA_character_]
    }
    pars[par.type=="THETA"&is.na(col.trans),(col.trans):="none"]
    pars[par.type=="THETA"&tolower(get(col.trans))=="logtrans",(col.trans):="log"]
## maybe sd and cv are actually what should be trans. They could be used on etas, not epsilons
    pars[par.type=="THETA"&tolower(get(col.trans))=="sd",(col.trans):="addErr"]
    pars[par.type=="THETA"&tolower(get(col.trans))=="cv",(col.trans):="propErr"]
## default for omega i lognormal
    pars[par.type=="OMEGA"&i==j&is.na(col.trans),(col.trans):="lognormal"]
    pars[par.type=="OMEGA"&tolower(get(col.trans))=="lognormalom",(col.trans):="lognormal"]


 pars 
}
