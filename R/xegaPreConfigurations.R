
# Preconfigured xega algorithms.
# Andreas Geyer-Schulz
# (c) 2026 

#
# Predefined standard configurations for xegaRun()
#

#' Preconfigured evolutionary and genetic algorithms.
#'
#' @param configName  The name of a xega configuration. Default: "All".
#'        \itemize{
#'        \item "All": 
#'              A List of all preconfigured configurations is returned.
#'        \item "GA": 
#'              A genetic algorithm for binary coded genes with 
#'              a crossover operator with 2 kids.
#'        \item "DE": 
#'              Differential evolution with a constant scale factor and 
#'              uniform crossover. 
#'        \item "TSP": 
#'              A genetic algorithm with permutation genes and 
#'              position-based  crossover and randomized 2-opt 
#'              as mutation operator.
#'        \item "GBGP": 
#'             Grammar-based genetic programming with a crossover 
#'             operator with 2 genes. 
#'        \item "GE": 
#'             Grammatical evolution with binary genes 
#'             with a crossover operator 
#'             with 2 kids. 
#'        \item "GDE": 
#'             Grammatical differential evolution with a uniform
#'             distributed scalefactor. 
#'                }  
#'
#' @return A xega result object. See \code{xegaRun()} 
#'         or a named list of all preconfigured xega configurations.
#'         
#' @family Main Program 
#'
#' @examples 
#' cat("TODO\n")
#' @export
xegaPreConfiguration<-function(configName="All")
{
configuration<-list()
# Genetic Algorithm
configuration$GA<-xega::xegaRun(penv=Parabola2D, max=FALSE, 
           algorithm="sga", elitist=FALSE,
           genemap="Bin2Dec", decoder="DecodeGene", initgene="InitGene",
           selection = "SUS", mateselection = "SUS", 
           selectionContinuation = TRUE, accept="All",
           crossover="Cross2Gene", mutation="MutateGene",
           # replication="Kid2Pipeline", pipeline="PipeC",
           replication="Kid2", pipeline="NoPipe",
           popsize=10, generations=10, 
           crossrate=0.2, mutrate=1.0, bitmutrate=0.005, verbose=0,
           Configuration=TRUE)

# Differential Evolution
configuration$DE<-xegaRun(penv=Parabola2D, max=FALSE, 
      algorithm="sgde", elitist=TRUE, 
      genemap="Identity", decoder="DecodeGene", initgene="InitGene", 
      selection="UniformP", mateselection="UniformP", accept="Best",
      mutation="MutateGeneDE", scalefactor="Const", crossover="UCrossGene", 
      # replication="DEPipeline", pipeline="PipeC", 
      replication="DE", pipeline="NoPipe", 
      popsize=10, generations=10, 
      scalefactor1=0.9, verbose=0,
      Configuration=TRUE)

# TSP
configuration$TSP<-xegaRun(penv=lau15, max=FALSE, 
          algorithm="sgperm", elitist=TRUE, genemap="Identity",  
          selection = "Duel", mateselection = "Duel", 
          crossover="Cross2Gene", 
          mutation="MutateGene2Opt", max2opt=5,
          # replication="Kid2PipelineG", pipeline="PipeG",
          replication="Kid2", pipeline="NoPipe",
          popsize=20, generations=5,
          crossrate=0.2, mutrate=0.4, verbose=0,
          Configuration=TRUE) 

BG0<-xega::compileBNF(booleanGrammar())
bnf<-xega::booleanGrammar()
bnf$BNF<-paste0(bnf$BNF, "<f2> \"(\" <fe> \",\" <fe> \")\";")
BG1<-xega::compileBNF(bnf)
envXOR<-xega::NewEnvXOR()

configuration$GBGP<-xegaRun(penv=envXOR, max=FALSE, 
           grammar=BG0, algorithm="sgp", initgene="InitGene",  
           #replication="Kid2PipelineG", pipeline="PipeG",
           #replication="Kid2Pipeline", pipeline="PipeC",
           replication="Kid2", pipeline="NoPipe",
           popsize=20, generations=5, 
           verbose=1,
           Configuration=TRUE)

configuration$GE<-xegaRun(penv=envXOR, max=FALSE,
    grammar=BG0, algorithm="sge", genemap="Mod",  
    # replication="Kid2PipelineG", pipeline="PipeG",
    replication="Kid2", pipeline="NoPipe",
    reportEvalErrors=FALSE, 
    popsize=20, generations=5, 
    verbose=1, 
    Configuration=TRUE)

configuration$GDE<-xegaRun(penv=envXOR, max=FALSE, 
    grammar=BG0, algorithm="sgede", genemap="Identity", 
    selection="UniformP", mateselection="UniformP", accept="Best",
    mutation="MutateGeneDE", scalefactor="Uniform", 
    crossover="UCrossGene",
    # replication="DEPipelineG", pipeline="PipeG",
    replication="DE", pipeline="NoPipe",
    reportEvalErrors=FALSE,
    popsize=20, generations=5, 
    verbose=1, 
    Configuration=TRUE)

result<-NULL
if (configName=="All") {result<-configuration}
if (configName=="GA") {result<-configuration$GA}
if (configName=="DE") {result<-configuration$DE}
if (configName=="TSP") {result<-configuration$TSP}
if (configName=="GBGP") {result<-configuration$GBGP}
if (configName=="GE") {result<-configuration$GE}
if (configName=="GDE") {result<-configuration$GDE}
if (is.null(result))
        {stop("xegaPreConfiguration:", configName, " does not exist")}
return(result)
}

