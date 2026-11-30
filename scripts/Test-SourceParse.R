paths<-readLines("PUBLIC_SOURCE_PATHS.txt",warn=FALSE)
for(f in paths[grepl("[.]R$",paths,ignore.case=TRUE)]) parse(file=f,encoding="UTF-8")
cat("R source parse PASS\n")
