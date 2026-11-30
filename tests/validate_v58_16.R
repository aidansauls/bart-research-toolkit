options(warn=1)
for (p in c(list.files("R", pattern="[.]R$", full.names=TRUE), "run_pipeline.R", "tests/test_v58_16_consolidated.R")) parse(file=p,encoding="UTF-8")
cat("ALL STAGED R SOURCE PARSE PASS\n")
source("tests/test_v58_16_consolidated.R", encoding="UTF-8")
