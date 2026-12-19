rds <- function(x, file_location=saveRdataResults_global){
  sys_time <- function(x){
    paste0("_", gsub(Sys.time(), pattern="\\(|\\)|\\:|\\-|\\.", replacement="_"), "_")
  }
  varname <- deparse(substitute(x))
  saveRDS(x, file=paste0(file_location, varname, sys_time(), ".rds"))
}