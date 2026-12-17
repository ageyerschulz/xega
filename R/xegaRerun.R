#
# (c) 2021 Andreas Geyer-Schulz
#          Simple Genetic Algorithm in R. V 0.1
#          Layer: Top-level main programs.     
#          Package: xega
#

#' ReRun an evolutionary or genetic algorithm.
#'
#' @description \code{xegaReRun()} has three main uses:
#'        \enumerate{ 
#'          \item To replicate a previous run of \code{xegaRun()}
#'              \itemize{
#'                 \item for a solution object.
#'                 \item for a list of solution objects:    
#'                       Specify the \code{pid} of the process whose solution you want to replicate.
#'                      }  
#'         \item To work with configurations or to experiment with previous solutions:
#'               Specify the configuration/solution, followed by the named parameters 
#'               you want to use.
#'
#'          \item To generate a R script.
#'              If \code{script==TRUE}, the \code{solution} object and a R script 
#'              to rerun xega are written to the current directory.
#'              }
#'
#' @details \code{xegaReRun()} does not capture the configuration for 
#'          parallel/distributed processing for the execution model
#'          "FutureApply", because the user defines the configuration
#'          before calling \code{xegaRun()}. 
#'
#'          If \code{executionModel} matches neither \code{"Sequential"} nor \code{"MultiCore"}
#'          or \code{!is.null(uParApply)==TRUE},   
#'          a warning is printed, and \code{xegaReRun()} attempts the execution, but may fail, 
#'          because the set up of the parallel environment has not been performed before \code{xegaReRun}.
#'
#' @param  solution  The solution of a 
#'                   previous run of \code{xegaRun()}.
#'                   Or a configuration or a list of configurations.
#' @param  script    Boolean. Default: FALSE. 
#'                   If TRUE, write an R script to repeat the xega run
#'                   with the command in the solution object.
#' @param  fn        Filename of R script. Default: xegaRunScript.R
#'
#' @param  ...       List of named arguments of \code{xegaRun()}, you want to override.        
#'                   If the solution is a configuration list, the process id must be 
#'                   be specified. It is used as an index to select the configuration. 
#'                   If the solution is a configuration (\code{Configuration=TRUE}), 
#'                   do not forget to set \code{Configuration=FALSE}.
#'
#' @return A list of 
#'         \enumerate{
#'         \item
#'         \code{$popStat}: A matrix with 
#'                         mean, min, Q1, median, Q3, max, var, mad
#'                          of population fitness as columns:
#'                          i-th row for i-th each generation.
#'         \item 
#'         \code{$fit}: Fitness vector if \code{generations<=1} else: NULL.
#'         \item
#'         \code{$solution}: With fields 
#'         \code{$solution$name},
#'         \code{$solution$fitness}, 
#'         \code{$solution$value},  
#'         \code{$numberOfSolutions},
#'         \code{$solution$genotype}, 
#'         \code{$solution$phenotype}, 
#'         \code{$solution$phenotypeValue}, 
#'         \item 
#'         \code{$evalFail}: Number of failures of fitness evaluations.
#'         \item
#'         \code{$GAconfig}: The configuration of the GA used by \code{xegaReRun()}.
#'         \item
#'         \code{$GAenv}:  Attribute value list of GAconfig.
#'         \item \code{$timer}: An attribute value list with 
#'               the time used (in seconds) in the main blocks of the GA:
#'               tUsed, tInit, tNext, tEval, tObserve, tMigrate, and tSummary.
#'         }
#'         
#' @family Main Program
#'         
#' @examples
#' a<-xegaRun(Parabola2D, max=FALSE, algorithm="sga", generations=10, popsize=20, verbose=1)
#' b<-xegaReRun(a)
#' seqApply<-function(pop, EvalGene, lF) {lapply(pop, EvalGene, lF)}
#' c<-xegaRun(Parabola2D, max=FALSE, algorithm="sga", uParApply=seqApply)
#' b<-xegaReRun(c)
#' 
#' @importFrom rlang caller_env
#' @export
xegaReRun<-function(solution, script=FALSE, fn="xegaRunScript", ...)
{ 

if (is.null(solution))
{stop("solution: Expected configuration or a list of configurations")}

iSolution<-solution
newArgList<-eval(substitute(list(...)), envir=rlang::caller_env(n=1))

# Test for a list of configurations and extract configuration 1+pid
if (is.null(names(solution$GAenv))) {
   if (is.null(names(newArgList))) 
      { stop("pid of configuration expected!")}
   pid<-newArgList$pid
   if ((pid < 0) || ((pid+1) >length(solution)))
      {stop("pid must be in (0 ... ", (length(solution)-1), ").")} 
   iSolution<-solution[[1+newArgList$pid]]
   if (is.null(names(iSolution$GAenv))) 
      {stop("solution[1+pid]: configuration expected.")} }

# Write script ...
if (script) {
   z<-iSolution$GAconfig[[1]]
   nz<-paste0("xegaRun(penv=iSolution$GAenv$penv, grammar=iSolution$GAenv$grammar,")
   i1<-gregexpr("max=", z)
   rest<-substring(z, i1[[1]], nchar(z))
   nz<-paste0(nz, rest)
   sfn<-paste0(fn, "solution.rds")
   rfn<-paste0(fn,".R")
   saveRDS(iSolution, file=sfn)
   nz<-paste0("library(xega)\n r<-",nz, "\n") 
   nz<-paste0("iSolution<-readRDS(file=\"", sfn, "\" ) \n\n", nz)
   nz<-gsub(",", ",\n    ", nz)
   writeLines(nz, con=rfn)
   return(iSolution)}

# xegaReRun of solution or of a solution in a configuration list
if ((length(newArgList)==0) ||
    ((length(newArgList)==1) && ("pid" %in% names(newArgList))))
{ return(do.call(xega::xegaRun, iSolution$GAenv))}

# Map newArg elements to iSolution$GAenv.
# Warn of newArg elements not in iSolution$GAenv. 

for (i in (1:length(newArgList))) 
{
found<-(names(newArgList)[i] %in% names(iSolution$GAenv))
# cat(names(newArgList)[i], ":", found, "\n")
if (found) 
   {tmpidx<-(1:length(iSolution$GAenv))[names(iSolution$GAenv) %in% names(newArgList)[i]]
    # cat(names(newArgList)[i], ":", tmpidx, "\n")
    iSolution$GAenv[[tmpidx]]<-newArgList[[i]]} 
else
  {warning(names(newArgList)[i], " not found in argument list of xegaRun().")} 
}

return(do.call(xega::xegaRun, iSolution$GAenv))
}
