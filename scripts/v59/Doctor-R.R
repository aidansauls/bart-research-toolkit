# v59 dependency preflight. Does not read or modify research data.
required <- c('yaml','ggplot2','gridExtra','readxl')
missing <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
if (length(missing)) stop('Missing required R packages: ',paste(missing,collapse=', '),'. Run Setup.bat', call.=FALSE)
cat('Required R packages present: ',paste(required,collapse=', '),'\n',sep='')
