#=============================================================
# c:/1work/ProjectMgt/Annual_Project_Report/utils.r
# Created: 13 Oct 2017 13:11:59
#
# DESCRIPTION:
#
#
#
# A. Cottrill
#=============================================================

sanitize_tex <- function(tex, symbols)
{
  ## Purpose: given a tex string, replace all of the values in symbols
  ## with their ascii equivalent.
  ## ----------------------------------------------------------------------
  ## Arguments:
  ## ----------------------------------------------------------------------
  ## Author: , Date: 13 Oct 2017, 13:10


  for (pair in symbols){
     tex <- gsub(pair[1], pair[2], tex)
   }
  return(tex)

}

#a helper function to convert sentenses to propercase.
#'this sentence' becomes 'This Sentence'
.simpleCap <- function(x) {
     s <- strsplit(x, " ")[[1]]
     paste(toupper(substring(s, 1,1)), substring(s, 2),
           sep="", collapse=" ")
 }




fetch_images  <- function(projects, figdir, fetch=FALSE){
  # given a list of project abstracts, iterate over them and see if
  # they have any images - if fetch is true, download the image and save in the
  # figure directory. A subdirectory is created for each projects just
  # incase two projects have the same image name (e.g. -
  # "CatchCountsGraphs.jpg").  Returns a dataframe that contains three
  # columns "prj_cd", "image_path", and "caption" that are used to
  # popluate the project image templates.

  # NOTE - this should be in glfishr - I am suprized that it is not.

  figures <- data.frame(prj_cd=character(), image_path=character(),
    caption=character())

  for (i in seq(nrow(projects))){
    images <- projects[i,]$IMAGES
    prj_cd  <- projects[i,]$PRJ_CD
    for (j in seq(length(images))){
      image_paths <- images[[j]]$image_path
      if (!is.null(image_paths)){
        captions <- images[[j]]$caption
        for (k in seq(length(image_paths))) {
          trgdir <- file.path(figdir, prj_cd)
          decoded_path <- URLdecode(image_paths[k])
          trg = file.path(trgdir, basename(decoded_path))
          append = list(prj_cd=prj_cd, image_path=trg, caption=captions[k])
          figures <- rbind(figures, append, stringsAsFactors=FALSE)
          if (fetch){
          #create our trg dir if it does not currenly exist:
          dir.create(trgdir, showWarnings = FALSE)
          print(sprintf("downloading %s", decoded_path))
            download.file(decoded_path, trg, mode = 'wb')
            }
        }
      }
    }
  }
  return (figures)
}



CheckYr <- function(.yr){
  # a little function to verify that .yr is numeric and lies between
  # 1980 and today.
  if(!is.numeric(.yr)){
    stop(paste(.yr," (the year argument) is not numeric!",sep=""))}
  ThisYear <- as.numeric(format(Sys.Date(),"%Y"))
  if(.yr<1980 | .yr > ThisYear){
    stop.txt <- paste("The year argument must be between 1980 and ",
    ThisYear, "\nYou entered ", .yr, ".",sep="")
    stop(stop.txt)
  }
}


call_pandoc <- function(input){

  cmd <- PANDOC_PATH
  args <- '--wrap=preserve -f markdown -t latex'

  Encoding(input)
  tex <- system2(cmd, args, stdout=TRUE, stderr=TRUE, input=input)

  #tex is an array of character vectors - one element for each
  #paragraph - if their are any blanks add in
  #carage returns so the paragraphs remain distinct:
  #tex[which(tex=="")] <- "\r\n\r\n"

  tex <- paste(tex, collapse='\r\n')
  return(tex)
}
