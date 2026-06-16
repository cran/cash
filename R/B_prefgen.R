# packages=c("reshape2","ggplot2")
# for(package in packages){
#     if(!require(package,character.only=TRUE)){
#         install.packages(package)
#         library(package,character.only=TRUE)
#     }
# }
# rm(package,packages)
###
#' Preference generation
#'
#' Simulates a multivariate normal preference structure following 
#' Wirth (2010a,b).
#'
#' @param resps An integer defining the number of respondents.
#' @param lvls A vector defining the number of features (length) and levels
#'            (values).
#' @param het If \code{TRUE}, the utilities of each feature level are more
#'            heterogeneous across respondents.
#' @param randomizecols If \code{TRUE}, the generated column vectors containing
#'                      the utilities for all respondents for each feature level
#'                      are randomized.
#' @param sortfirstattdesc If \code{TRUE}, the utilities of the first feature
#'                         are sorted descendingly (taking the reference level
#'                         (first level) utility of zero into account).
#' @param saveplot If \code{TRUE}, a very basic \code{ggplot} of the final
#'                 densities is saved.
#' @param seed Addresses \code{set.seed()}.
#' @param temp If \code{FALSE}, output files are not saved into the session’s
#'             temporary but the current working directory.
#'
#' @returns Automatically stores output in .rds files to be re-imported by 
#'          subsequent functions or via \code{readRDS()}.
#'
#' @references
#'   \itemize{
#'     \item Dressler JHR, Kurz P, Steiner WJ (2026). “Discrete Choice and 
#'           Competitive Reactions: End-to-End Simulation with the R Package 
#'           cash.” \emph{arXiv preprint (Econometrics)}.
#'     \item Dressler JHR, Kurz P, Steiner WJ (2025). “Computing Nash Equilibria 
#'           for Product Design based on Hierarchical Bayesian Mixed Logit 
#'           Models.” \emph{arXiv preprint (Econometrics)}.
#'     \item Wirth R (2010a). \emph{Best-Worst Choice-Based Conjoint-Analyse.
#'           Eine Neue Variante der Wahlbasierten Conjoint-Analyse}. Tectum.
#'     \item Wirth R (2010b). “HB-CBC, HB-Best-Worst-CBC or No HB At All?” In
#'           \emph{Proceedings of the 15th Sawtooth Software Conference}, pp.
#'           321–356.
#'   }
#'
#' @export
#'
#' @importFrom stats rgamma runif rnorm shapiro.test ks.test sd
#' @importFrom reshape2 melt
#' @importFrom ggplot2 ggplot aes geom_density xlim ylim labs ylab theme
#' @importFrom ggplot2 element_text ggsave
#' 
#' @examples
#' B_prefgen(resps=10,lvls=c(5,5))
B_prefgen=function(resps,
                   lvls,
                   het=TRUE,
                   randomizecols=TRUE,
                   sortfirstattdesc=TRUE,
                   saveplot=FALSE,
                   seed=1,
                   temp=TRUE){
###
    functionsarguments=c(as.list(environment()))
###
    #CRAN
        #seed
            #get current seed
                genv=globalenv()
                oldseed=genv$.Random.seed
            #on exit (also in case of error)
                on.exit(suspendInterrupts({
                    #remove seed if there never existed one
                        if(is.null(oldseed)){
                            rm(".Random.seed",envir=genv,inherits=FALSE)
                    #restore old seed if there existed one
                        }else{
                            assign(".Random.seed",value=oldseed,envir=genv,
                                   inherits=FALSE)
                        }
                }))
            #set seed to be used within function
                set.seed(seed)
        #directory
            if(temp==TRUE){
                #save current working directory
                    oldwd=getwd()
                #change current working directory to temporary directory
                    setwd(tempdir())
                #on exit (also in case of error), restore former directory
                    on.exit(suspendInterrupts({
                        setwd(oldwd)
                    }),add=TRUE)
            }
###
    betas=sum(lvls)-length(lvls)
    #correction:
        #-when answering the design with n-1 simulated price betas, the utility
            #of level n, no matter which level that is, is implicitly set to be
            #zero due to the dummy coding
        #-that reference utility being zero isn't a problem as long as we aren't
            #looking to achieve monotony with regards to the utilities of the
            #attribute
        #-but if we do so and some/all of the simulated n-1 betas are
            #positive, the monotony condition is then violated by this reference
            #utility
        #-e.g. if we simulate 5,2,-2,-5 (sorted) and answer the design, the
            #utility of e.g. the lowest price (reference category) is set to be
            #zero by the dummys all being zero, but the second and third level
            #(higher prices) now have a higher utility
        #-the monotony condition isn't violated from level 2 to 5, but by
            #implicitly assuming the reference category to be of zero utility
        #-to solve that, we need to explicitly include the reference category
            #in the simulation
                #1. simulate n instead of n-1 betas for price
                #2. sort them
                #3. shift them, such that level 1 becomes zero for every
                    #respondent and automatically (due to the sorting
                    #beforehand) the best utility
                #4. exclude this level (explicitly modeled reference category)
                    #from the matrix to return to n-1 betas, as it is
                    #implicitly included again when answering the design
                    #(having dummy coding)
        #-and we then of course need to sign-restrict these price parameters
            #within the hierarchical Bayes estimation (see changes in E_) or
            #to sort out the wrong ones together with reversals after estimation
            #in G_ (didn't work out well, too few draws left, so decided to
            #go with restrictions in bayesm)
        if(sortfirstattdesc==TRUE) betas=betas+1
###
    #draw variance around each mean from mixed distribution
        variance=data.frame()
        for(i in 1:betas){
            #homogeneous
                variance[i,1]=
                min(rgamma(1,shape=0.7,scale=1.5)+runif(1,0.08,0.4),runif(1,9,11))
            #heterogeneous
                variance[i,2]=
                min(rgamma(1,shape=0.7,scale=4.5)+runif(1,0.2,2),runif(1,13,18))
        }
    #choose variance to use
        if(het==FALSE) v=variance[,1]
        if(het==TRUE) v=variance[,2]
###
    #for results
        simulatedindividualbetas=data.frame()
        j=1
###
    #draw ca. 10% of means from uniformly distributed interval [-5,-2]
        #make sure means from the 10% intervals are also drawn if 0.1*betas is
        #less than 0.5 such that rounding gives us 0
        mbetasedge=round(0.1*betas)
        if(mbetasedge==0) mbetasedge=1
        meanbetas=runif(mbetasedge,-5,-2)
    #draw individual betas from N(mean,variance) for these 10%
        for(i in 1:length(meanbetas)){
            simulatedindividualbetas[1:resps,j]=
                rnorm(resps,meanbetas[i],sqrt(v[j]))
            colnames(simulatedindividualbetas)[j]=paste0("beta",j)
            j=j+1
        }
###
    #draw ca. 80% of means from uniformly distributed interval [-2,2]
        #instead of multiplying with 0.8, subtract 2*mbetasedge to make
        #sure we don't exceed betas
        meanbetas=runif(betas-2*mbetasedge,-2,2)
    #draw individual betas from N(mean,variance) for these 80%
        for(i in 1:length(meanbetas)){
            simulatedindividualbetas[1:resps,j]=
                rnorm(resps,meanbetas[i],sqrt(v[j]))
            colnames(simulatedindividualbetas)[j]=paste0("beta",j)
            j=j+1
        }
###
    #draw ca. 10% of means from uniformly distributed interval [2,5]
        meanbetas=runif(mbetasedge,2,5)
    #draw individual betas from N(mean,variance) for these 10%
        for(i in 1:length(meanbetas)){
            simulatedindividualbetas[1:resps,j]=
                rnorm(resps,meanbetas[i],sqrt(v[j]))
            colnames(simulatedindividualbetas)[j]=paste0("beta",j)
            j=j+1
        }
###
    #order the betas randomly
        names=colnames(simulatedindividualbetas)
        if(randomizecols==TRUE){
            random=sample(1:betas,betas,replace=FALSE)
            simulatedindividualbetas=simulatedindividualbetas[,random]
            colnames(simulatedindividualbetas)=names
        }
    #check price columns for normality with Shapiro Wilk and Kolmogorov
        #Smirnov for comparison (see below), because next step leads to
        #mixture of distributions
        if(sortfirstattdesc==TRUE){
            pvaluematrix=matrix(NA,
                                nrow=lvls[1],
                                ncol=4)
            rownames(pvaluematrix)=1:nrow(pvaluematrix)
            for(i in 1:lvls[1]){
                shapirowilk=shapiro.test(simulatedindividualbetas[,i])
                kolmogorovsmirnov=ks.test(simulatedindividualbetas[,i],
                                          "pnorm",
                                          mean(simulatedindividualbetas[,i]),
                                          sd(simulatedindividualbetas[,i]))
                pvaluematrix[i,1]=shapirowilk$p.value
                pvaluematrix[i,2]=kolmogorovsmirnov$p.value
                rownames(pvaluematrix)[i]=paste0("lvl",i)
            }
        }else{
            pvaluematrix=matrix(NA,
                                nrow=lvls[1]-1,
                                ncol=4)
            rownames(pvaluematrix)=1:nrow(pvaluematrix)
            for(i in 1:(lvls[1]-1)){
                shapirowilk=shapiro.test(simulatedindividualbetas[,i])
                kolmogorovsmirnov=ks.test(simulatedindividualbetas[,i],
                                          "pnorm",
                                          mean(simulatedindividualbetas[,i]),
                                          sd(simulatedindividualbetas[,i]))
                pvaluematrix[i,1]=shapirowilk$p.value
                pvaluematrix[i,2]=kolmogorovsmirnov$p.value
                rownames(pvaluematrix)[i]=paste0("lvl",i+1)
            }
        }
    #order the first attribute (assuming it is price) in descending order,
        #shift the utilities such that first level equals zero and delete
        #the first level (zeros) again
        simulatedindividualbetas=as.matrix(simulatedindividualbetas)
        if(sortfirstattdesc==TRUE){
            for(i in 1:resps){
                simulatedindividualbetas[i,1:lvls[1]]=
                    sort(simulatedindividualbetas[i,1:lvls[1]],
                         decreasing=TRUE)
                simulatedindividualbetas[i,1:lvls[1]]=
                    simulatedindividualbetas[i,1:lvls[1]]-
                    simulatedindividualbetas[i,1]
            }
            simulatedindividualbetas=simulatedindividualbetas[,-1]
            colnames(simulatedindividualbetas)=names[-betas]
        }
    #check price columns for normality with Shapiro Wilk and Kolmogorov
        #Smirnov for comparison, because last step lead to mixture of
        #distributions
        if(sortfirstattdesc==TRUE){
            for(i in 1:(lvls[1]-1)){
                shapirowilk=shapiro.test(simulatedindividualbetas[,i])
                kolmogorovsmirnov=ks.test(simulatedindividualbetas[,i],
                                          "pnorm",
                                          mean(simulatedindividualbetas[,i]),
                                          sd(simulatedindividualbetas[,i]))
                pvaluematrix[i+1,3]=shapirowilk$p.value
                pvaluematrix[i+1,4]=kolmogorovsmirnov$p.value
            }
        }else{
            for(i in 1:(lvls[1]-1)){
                shapirowilk=shapiro.test(simulatedindividualbetas[,i])
                kolmogorovsmirnov=ks.test(simulatedindividualbetas[,i],
                                          "pnorm",
                                          mean(simulatedindividualbetas[,i]),
                                          sd(simulatedindividualbetas[,i]))
                pvaluematrix[i,3]=shapirowilk$p.value
                pvaluematrix[i,4]=kolmogorovsmirnov$p.value
            }
        }
        colnames(pvaluematrix)=c("SWbefore$p.value",
                                 "KSbefore$p.value",
                                 "SWafter$p.value",
                                 "KSafter$p.value")
        pvaluematrix=round(pvaluematrix,digits=8)
###
    #save (levels saved separately, because this change (giving B_ lvls instead
        #of betas) was made after H_ had already been coded and it would have
        #been too much of an effort to change all the reading of
        #B_simulatedindividualbetas.rds from directly usable matrix to list, but
        #I also didn't want to give lvls to B_ and C_ (avoiding risk of
        #deviating specifications of lvls))
        saveRDS(simulatedindividualbetas,"./B_simulatedindividualbetas.rds")
        saveRDS(lvls,"./B_levels.rds")
###
    #plot
        if(saveplot==TRUE){
            simulatedindividualbetas=
                melt(as.data.frame(simulatedindividualbetas))
            colnames(simulatedindividualbetas)=c("betaX","beta")
            plot=ggplot(simulatedindividualbetas,
                        mapping=aes(beta,fill=betaX))+
                 geom_density(alpha=0.4,position="identity")+
                 xlim(-15,15)+
                 ylim(0,2)+
                 labs(title="PDF of MC simulated betas for each level")+
                 ylab("")+
                 theme(plot.title=element_text(hjust=0.5))
            ggsave("./B_pdfofmcsimulatedbetas.png",plot)
        }
###
    #save name of function, names of parameters, their settings, as well
    #as names of output files and combine with infos already stored in function
    #specific rds if not redundant or unnecessary/too extensive, to fully
    #describe each treatment to come (added towards the end of initial coding
    #for paper 1)
        finaloutput=list()
        #get name of function
            fun=paste0(deparse(match.call()[[1]]),".R")
        #get names of parameters and parameter values specified in function
        #(line of code here just as reminder which variable it is)
            functionsarguments=functionsarguments
        #search for appearances of RDS saving function in function body
        #and store those lines without whitespaces
            appearances=list();j=1;functionbody=deparse(sys.function())
            for(i in functionbody){
                linewithoutwhitespaces=gsub(" ","",i,fixed=TRUE)
                checkforsaveRDS=grepl("^saveRDS",linewithoutwhitespaces)
                if(checkforsaveRDS==TRUE){
                    appearances[j]=linewithoutwhitespaces
                    j=j+1
                }
            }
            #keep just the output file's name with file ending from those lines
                j=1
                for(i in appearances){
                    #delete everything in front of ./
                        filename=sub(".*./","",i)
                    #delete everything after .rds
                        filename=sub("\").*","",filename)
                    appearances[j]=filename
                    j=j+1
                }
            #don't include A-I_finaloutput.rds in list of output files of
            #function
                appearances=appearances[-length(appearances)]
        #combine function, parameters, output files and content into a list
            list=list()
            z=1
            list[[z]]=fun
            names(list)[[z]]="name"
            z=z+1
            list[[z]]=functionsarguments
            names(list)[[z]]="param"
            z=z+1
            list[[z]]=appearances
            names(list)[[z]]="rdsname"
            z=z+1
            simulatedindividualbetas=list(NULL)
            list[[z]]=simulatedindividualbetas
            names(list)[[z]]="rds1con"
            z=z+1
            lvls=list(NULL)
            list[[z]]=lvls
            names(list)[[z]]="rds2con"
            z=z+1
            additionalcontent=list(pvaluematrix)
            names(additionalcontent)[[1]]="normality tests for price columns"
            list[[z]]=additionalcontent
            names(list)[[z]]="additionalcon"
        #append that list to finaloutput and name this list funX
            finaloutput[1]=list(list)
            names(finaloutput)[1]="fun1"
        saveRDS(finaloutput,"./A-I_finaloutput.rds")
}
