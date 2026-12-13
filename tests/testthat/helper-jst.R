# The JST Macrohistory Database is licensed CC BY-NC-SA 4.0 and is not part
# of lpirfs. The trilemma replication downloads release R6 and the authors'
# instrument, and accepts only the files the stored results were computed
# from.
jst_files <- list(
  r6 = list(
    url = "https://www.macrohistory.net/app/download/9834512469/JSTdatasetR6.dta",
    md5 = "5614589349612f4c79f5b73e11b3732d"
  ),
  iv = list(
    url = "https://drive.google.com/uc?export=download&id=1SvJ7oZ-3ROnSHXWFhSmiPhcgYC0Cm0uw",
    md5 = "1bd374ec3d69d1c4ecb43a5b82880dd0"
  )
)

# Paths of the two files in `dir`, or a message why they are not available
jst_download <- function(dir) {
  paths <- c(r6 = file.path(dir, "JSTdatasetR6.dta"),
             iv = file.path(dir, "JSTtrilemmaIV.csv"))
  for (f in names(paths)) {
    ok <- tryCatch(
      utils::download.file(jst_files[[f]]$url, paths[[f]], mode = "wb",
                           quiet = TRUE) == 0,
      error = function(e) FALSE, warning = function(w) FALSE
    )
    if (!ok) return(paste("download of", basename(paths[[f]]), "failed"))
    if (unname(tools::md5sum(paths[[f]])) != jst_files[[f]]$md5) {
      return(paste(basename(paths[[f]]), "differs from the file of the stored results"))
    }
  }
  paths
}
