#' autoLibLoad
#'
#' @import utils
#' @import stringr
#' @import devtools
#' @import tools
#' @import vprint
#'
#' @description given a list of packages, which ones are available from
#' search path, installed packages, loaded packages, local directory
#'
#' @param dir character string full path name of directory containing package sources
#' @param packs list of package names
#' @param verbose integer param passed to vprint()
#'
#' @examples
#' \dontrun{
#' # replace dir and packs with your own versions!!
#' try(remove.packages("cardUtils"))
#' try(detach("package:cardUtils"))
#' try(remove.packages("ggplot2"))
#' try(detach("package:ggplot2"))
#' dir1<-"~/personal/hearts/hearts_card_game_bayesian_inference/packages/"
#' dir2<-"inference_packages/inference_packages/"
#' dir<-sprintf("%s/%s",dir1,dir2)
#' packs<-c("cardUtils","clickableImageMap","ggplot2","xxxx")
#' l<-autoLibLoad(dir,packs)
#' }
#'
#' @return returns no value, but has side effect of modifying search()
#'  path and installing packages from CRAN
#'
#' @export
autoLibLoad<-
  function(dir,packs,verbose=c(0,3)) {
    vprint(0,verbose,"WARNING - THIS PROGRAM MAY MODIFY YOUR SEARCH() PATH AND INSTALL PACKAGES IN YOUR LIBRARY")
    x<-readline(prompt = "Enter x to exit, or <RETURN> to continue: ")
    if(x=="x")
        stop("USER TERMINATED autoLibLoad()")
    packs0<-packs
    # skip if already loaded
    loaded<-.packages() # returns the names of the currently loaded packages
    w<-which(packs %in% loaded)
    vprint(3,verbose,"ALREADY LOADED")
    vprint(3,verbose,packs[w])
    if(length(w)>0)
      packs<-packs[-w] # no need to process already loaded

    # load if already installed
    lib<-.packages()
    w<-which(packs %in% lib)

    if(length(packs[w])>0) {
      vprint(3,verbose,"ALREADY INSTALLED")
      vprint(3,verbose,packs[w])
      loadPacks(packs[w])
      packs<-packs[-w]
    }

    # install from CRAN and load
    CRAN<-is_package_on_cran2(packs)
    vprint(3,verbose,"CRAN")
    vprint(3,verbose,CRAN)
    if(length(CRAN)>0) {
      suppressMessages(utils::install.packages(CRAN,verbose=FALSE))
      suppressMessages(loadPacks(CRAN))
      packs<-setdiff(packs,CRAN) # finished processing if available on CRAN
    }
    # finally process if available in local directory
    oldwd <- getwd()
    on.exit(setwd(oldwd))
    ldirs<-packagesInDir(dir)
    w<-which(packs %in% ldirs)
    for(pack in packs[w]) {
      vprint(3,verbose,"LOCAL DIRECTORY LOOP")
      vprint(3,verbose,pack)

      p<-sprintf("%s/%s",dir,pack)
      setwd(p)

      # build local .tar.gz source file
      pkg<-sprintf("%s/%s",dir,pack)
      suppressMessages(devtools::document(pkg=pkg,roclets = c('rd', 'collate', 'namespace', 'vignette'),quiet=TRUE))
      # document() may have side effect of loading pack:
      # roxygen2 is a dynamic documentation system. Unlike
      # static parsers that only look at text files, roxygen2
      # must actually load and inspect the objects in your
      # package environment to accurately generate your
      # .Rd files and NAMESPACE
      detach(sprintf("%s%s","package:",pack), character.only = TRUE)

      b<-"buildError"
      b<-devtools::build(quiet=TRUE)
      # return value b is "a string giving the location (including file name) of the built package"
      # an extra "/" at the end of dir will cause a problem in (b %in% lf)
      if(length(grep("/$",dir))>0)
        dir<-substr(dir,1,nchar(dir)-1)
      lf<-list.files(dir,pattern=sprintf("%s.+.tar.gz",pack),full.names=TRUE)
      if(!(basename(b) %in% basename(lf)))
        stop(c("buildError: ",pack))

      # install package from local .tar.gz file
      # not well documented anywhere, but I fortuitously noticed that verbose=TRUE generates a message with the word "succeeded"
      # https://stackoverflow.com/questions/64797849/how-to-save-verbose-output

      lib<-getSysLib()
      installReturnStr<-capture.output(install.packages(b,repos=NULL,type='source',lib=lib,verbose=TRUE),type="message")
      installReturnCode<-strsplit(installReturnStr[2],"[[:space:]]+")[[1]][2]
      vprint(3,verbose,c("installReturnCode:",pack,installReturnCode))
      if(installReturnCode!="succeeded")
        stop(c("installReturnCode!='succeeded'"),pack)
    }

    loadPacks(packs[w])
    loaded<-.packages()
    w<-which(packs0 %in% loaded)

    vprint(3,verbose,"SUCCESSFULLY LOADED PACKS:")
    vprint(3,verbose,packs0[w])

    setwd(oldwd)
  }

#' packagesInDir
#'
#' @description determine potential R packages within a given directory
#'
#' @param dir character string full path name to directory holding R packages
#'
#' @examples
#' \dontrun{
#' # replace dir and packs with your own versions!!
#' dir1<-"~/personal/hearts/hearts_card_game_bayesian_inference/packages/"
#' dir2<-"inference_packages/inference_packages/"
#' dir<-sprintf("%s/%s",dir1,dir2)
#' packagesInDir(dir)
#' }
#'
#' @return returns a list of potential R packages
#'
#' @export
packagesInDir<-
  function(dir) {
    Rdirs<-vector("character",20)
    pattern<-".+.R|.+.Rproj|DESCRIPTION|NAMESPACE|man"
    ldirs<-list.dirs(path=dir,full.names=TRUE,recursive=FALSE)
    n<-0
    for(ldir in ldirs) {
      sdirs<-list.dirs(path=ldir,full.names=FALSE,recursive=FALSE)
      ss<-stringr::str_subset(sdirs,pattern)
      if(length(ss==5)) {
        n<-n+1
        Rdirs[n]<-ldir
      }
    }
    return(basename(Rdirs[1:n]))
  }


#' getSysLib
#'
#' @description For consistency, make sure that we are always using the designated library rather than a random library
#'
#' @param verbose parameter passed to vprint()
#'
#' @return returns a character string containing the path name for the designated library
#'
#' @examples
#' if(interactive()) {
#'   sysLib<-getSysLib()
#' }
#'
#' @export
#'
getSysLib<-
  function(verbose=4) {
    libs<-.libPaths()
    nlib<-length(libs)
    if(nlib==0)
      stop("getSysLib: you have no libraries")
    cat("Here are your libraries:\n\n")
    print(libs,quote=FALSE)
    while(TRUE) {
      if(nlib==1)
        lib<-1
      else {
        lib<-as.integer(readline(prompt="Enter the number of the library that you wish to designate: "))
        if(lib>=1 & lib<=nlib) {
          vprint(4,verbose,sprintf("You chose: %s ",libs[lib]))
          vprint(4,verbose,"Remember that in case you need to access the packages in the designated library in the future\n")
        }
      }
      return(libs[lib])
    }
  }

#' loadPacks
#'
#' @description load packages as required
#'
#' @param packs list of package names
#'
#' @examples
#' \dontrun{
#' # replace dir and packs with your own versions!!
#' install.packages("ggplot2")
#' packs<-"ggplot2"
#' l<-loadPacks(packs)
#' }
#'
#' @details
#' not allowed to have direct call to library() in CRAN package
#' version that is permitted in CRAN package - see zload() in NoviceDeveloperResources package
#'
#' @examples
#' \dontrun{
#' # replace pack with your own versions!!
#' pack<-"ggplot2"
#' install.packages(pack)
#' eval(parse(text = sprintf("library(%s, verbose=TRUE)",pack)))
#' }
#'
#' @return returns no value, but has side effect of loading packages in search() path
#'
#' @export
loadPacks<-
  function(packs) {
    for(pack in packs)
      eval(parse(text = sprintf("library(%s, verbose=TRUE)",pack)))
  }


#' is_package_on_cran2
#'
#' @description which pakages in list are available on CRAN
#'
#' @param pkg_names list of package names
#'
#' @examples
#' is_package_on_cran2(c("ggplot2","xxxxx"))
#'
#' @return returns a list of packages that are available on CRAN
#'
#' @export
is_package_on_cran2 <- function(pkg_names) {
  # Get the list of all available packages from CRAN
  available_pkgs <- utils::available.packages(repos = utils::findCRANmirror("web"))

  # Check if the desired package name is in the list of available package names
  w<-which(pkg_names %in% rownames(available_pkgs))
  return(unique(pkg_names[w]))
}
