# Manual regression probe for real stdin handling. NO participant data are read or modified.
source("R/19_preflight_v55.R")
cat("BART TERMINAL INPUT CHECK\n")
value <- bart55_prompt("Type TEST then press Enter: ")
if(!identical(value,"TEST")) stop("TERMINAL INPUT FAILED: expected TEST, got '",value,"'",call.=FALSE)
cat("TERMINAL INPUT PASS: Rscript received keyboard input.\n")
