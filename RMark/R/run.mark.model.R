#' Runs analysis with MARK model using MARK.EXE
#' 
#' Passes input file from model (\code{model$input}) to MARK, runs MARK, gets
#' \code{output} and extracts relevant values into \code{results} which is
#' appended to the \code{mark} model object.
#' 
#' This is a rather simple function that initiates the analysis with MARK and
#' extracts the output. An analysis was split into two functions
#' \code{\link{make.mark.model}} and \code{run.mark.model} to allow a set of
#' models to be created and then run individually or collectively with
#' \code{\link{run.models}}.  By default, the execution of MARK.EXE will appear
#' in a separate window in which the progress can be monitored. The window can
#' be suppressed by setting the argument \code{invisible=TRUE}. The function
#' returns a \code{mark} object and it should be assigned to the same object to
#' replace the original model (e.g., \code{mymodel=run.mark.model(mymodel)}).
#' The element \code{output} is the base filename that links the objects to the
#' output files stored in the same directory as the R workspace.  To removed
#' unneeded output files after deleting mark objects in the workspace, see
#' \code{\link{cleanup}}. \code{results} is a list of specific output values
#' that are extracted from the output. In extracting the results, the number of
#' parameters can be adjusted (\code{adjust=TRUE}) to match the number of
#' columns in the design matrix, which assumes that it is full rank and that
#' all of the parameters are estimable and not confounded.  This can be useful
#' if that assumption is true, because on occasion MARK.EXE will report an
#' incorrect number of parameters in some cases in which the parameters are at
#' boundaries (e.g., 0 or 1 for probabilities).  If the true parameter count is
#' neither that reported by MARK.EXE nor the number of columns in the design
#' matrix, then it can be adjusted using \code{\link{adjust.parameter.count}}.
#' 
#' If \code{filename} is assigned a value it is used to specify files with
#' those names. This is most useful to capture output from a model that has
#' already been run.  If it finds the files with those names already exists, it
#' will ask if the results should be extracted from the files rather than
#' re-running the models.
#' 
#' @param model MARK model created by \code{\link{make.mark.model}}
#' @param invisible if TRUE execution of MARK.EXE is hidden from view
#' @param adjust if TRUE, adjusts number of parameters (npar) to number of
#' columns in design matrix, modifies AIC and records both
#' @param filename base filename for files created by MARK.EXE. Files are named
#' filename.*.
#' @param prefix base filename prefix for files created by MARK.EXE; the files
#' are named prefixnnn.*
#' @param realvcv if TRUE the vcv matrix of the real parameters is extracted
#' and stored in the model results
#' @param delete if TRUE the output files are deleted after the results are
#' extracted
#' @param external if TRUE the mark object is saved externally rather than in
#' the workspace; the filename is kept in its place
#' @param threads number of cpus to use with mark.exe if positive or number of cpus to remain idle if negative
#' @return model: MARK model object with the base filename stored in
#' \code{output} and the extracted \code{results} from the output file appended
#' onto list; see \code{\link{mark}} for a detailed description of a
#' \code{mark} object.
#' @author Jeff Laake
#' @export
#' @seealso \code{\link{make.mark.model}}, \code{\link{run.models}},
#' \code{\link{extract.mark.output}}, \code{\link{adjust.parameter.count}},
#' \code{\link{mark}}, \code{\link{cleanup}}
#' @keywords model
#' @examples
#' \donttest{
#' # This example is excluded from testing to reduce package check time
#' test=function()
#' {
#'   data(dipper)
#'   for(sex in unique(dipper$sex))
#'   {
#' 	  x=dipper[dipper$sex==sex,]
#' 	  x.proc=process.data(x,model="CJS")
#' 	  x.ddl=make.design.data(x.proc)
#' 	  Phi.dot=list(formula=~1)
#' 	  Phi.time=list(formula=~time)
#' 	  p.dot=list(formula=~1)
#' 	  p.time=list(formula=~time)
#' 	  cml=create.model.list("CJS")
#' 	  x.results=mark.wrapper(cml,data=x.proc,ddl=x.ddl,prefix=sex,delete=TRUE)
#' 	  assign(paste(sex,"results",sep="."),x.results)
#'   }
#'   rm(Male.results,Female.results,x.results)
#' }
#' test()
#' cleanup(ask=FALSE,prefix="Male")
#' cleanup(ask=FALSE,prefix="Female")
#' }
run.mark.model <-
function(model,invisible=FALSE,adjust=TRUE,filename=NULL,prefix="mark",realvcv=FALSE,
delete=FALSE,external=FALSE,threads=-1)
{
 os=R.Version()$os
#
# Check to make sure model has not already been run
#
  modname=substitute(model)
  if(!is.null(model$output))
     stop("Model ",modname," has already been run.")
  if(!is.null(filename))
  {
	  basefile=filename
	  outfile = paste(basefile, ".out", sep = "")
#
#   If outfile already exists, ask user if mark object should be created with
#   existing file
#
	  RunMark=TRUE
	  if(file.exists(outfile))
	  {
		  if(toupper(substr(readline("Create mark model with existing file (Y/N)?"),1,1))=="Y")
		   RunMark=FALSE
	  }
  }else
  {
	   RunMark=TRUE
       basefile=paste(prefix,"001",sep="")
	   i = 1
       while (file.exists(paste(basefile, ".out", sep = ""))) 
	   {
          i = i + 1
          basefile = paste(prefix, formatC(as.integer(i), flag = "0",width=3),sep = "")
       }
  }
  outfile = paste(basefile, ".out", sep = "")
  inputfile = paste(basefile, ".inp", sep = "")
  vcvfile = paste(basefile, ".vcv", sep = "")
  resfile = paste(basefile, ".res", sep = "")
#
# Write input file to temp file 
#
  writeLines(model$input,inputfile)
# setup string for run
  if(invisible)
  {
    runstring=paste(" batch threads= ",threads," ",sep="")
    intern=TRUE
  } else
  {
    intern=FALSE
    runstring=paste(" threads= ",threads," ",sep="")
  }
  rterm=FALSE
  if(.Platform$GUI[1]%in%c("RTerm","X11","Tk","AQUA","unknown"))rterm=TRUE
# Windows operating system
  if(os=="mingw32")
  {
     markpath=getOption("RMark.markpath")
	   if(is.null(markpath))
	   {
		  cat("mark.exe, mark32.exe or mark64.exe cannot be found. Add to system path or specify MarkPath object (e.g., MarkPath='C:/Programme/Mark'")
		   return(NULL)
	   }
	   if(RunMark)
	     if(rterm)
	         status=system(paste(markpath, " i=",inputfile," o=", outfile,
 	                  " v=",vcvfile, " r=",resfile, runstring,sep = ""),intern=intern,ignore.stderr=TRUE)
	     else
	       status=system(paste(markpath, " i=",inputfile," o=", outfile,
	                           " v=",vcvfile, " r=",resfile, runstring,sep = ""),intern=intern)
   } else
# Non Windows operating systems
   {
    if(!exists("MarkPath"))MarkPath=""
    if(RunMark)
      if(rterm)
         status=system(paste("mark i=",inputfile," o=", outfile,
            " v=", vcvfile," r=",resfile, runstring,sep = ""),intern=intern,ignore.stderr=TRUE)
      else
         status=system(paste("mark i=",inputfile," o=", outfile,
                            " v=", vcvfile," r=",resfile, runstring,sep = ""),intern=intern)
      
   }
  if(file.exists("fort.0"))unlink("fort.0")
#
# Read in the output file
#
  if(file.exists(outfile))
     out=readLines(outfile)
  else
	   stop("\nOutput file does not exist. Was unable to run MARK\n")
#
# Check if MARK run was successful
#
  if(intern&!rterm)
  {
    if(any(grepl("STOP ERROR",status,ignore.case=FALSE,fixed=TRUE)))
    {
      cat("\n***Error encountered in MARK. Run not successful. Output shown below.***\n")
      errline=grepl("ERROR",out,ignore.case=FALSE,fixed=TRUE)
      stop(paste(out[errline],sep="\n"))
    }
  } else
  {
    if(any(grepl("ERROR",out,ignore.case=FALSE,fixed=TRUE)))
    {
      cat("\n***Error encountered in MARK. Run not successful. Output shown below.***\n")
      errline=grepl("ERROR",out,ignore.case=FALSE,fixed=TRUE)
      stop(paste(out[errline],sep="\n"))
    }
  }
#
# Extract relevant parts of output
#
  results=try(extract.mark.output(out,model,adjust,realvcv,vcvfile))
   
#  file.rename("markxxx.vcv",vcvfile)
  model$results=results
#
# 24-Aug-05; output is now the base filename and input is no longer stored in object
# 09 Jan 06; now it only stores base part of filename rather than base.out
#
  model$output=basefile
  model$input=NULL
  if(inherits(results,"try-error"))
  {
     print.mark(model)
     message("\nProblem extracting output. Look at MARK output file to see what is wrong.\n")
	   return(NULL)
  }
#
#  23-Aug-05; if simplify replace old design matrix with simplified one
#  10 Jan 06; save labels from full design matrix and store in simplify for output
#
  if(!is.null(model$simplify))
  {
     model$simplify$real.labels=row.names(model$design.matrix)
     model$design.matrix=model$simplify$design.matrix
     model$simplify$design.matrix=NULL
  }
  if(delete)
  {
    unlink(outfile)
    unlink(inputfile)
    unlink(vcvfile)
    unlink(resfile)
  }
#
#  Return the model object
# 
   if(external)
   {
     marksave=paste(model$output,".rda",sep="")
     save(model,file=marksave)
     class(marksave)=class(model)
     return(marksave)
   } else
     return(model)
}


