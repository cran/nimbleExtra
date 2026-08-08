# error.R
#

# generate error messages
#

error <- function(f,...) {
  stop(paste0("nimbleExtra::",f,"(): ",...))
}
