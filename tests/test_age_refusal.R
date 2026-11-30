# Run from repository root: Rscript tests/test_age_refusal.R
source("R/00_common.R")
source("R/01_preprocess.R")
spec <- list(column="participant_age", conditional_value_column="participant_age_years",
             provided_code="1", decline_codes=c("0","999"),
             decline_label="Prefer not to answer", min_age=18, max_age=125)
sample <- data.frame(participant_age=c("25","1","0","999","","1","1","1","1","34","18","125","126","17","22.5","text"),
                     participant_age_years=c("","21","","","","","126","abc","125","","","","","","",""),
                     stringsAsFactors=FALSE)
actual <- resolve_conditional_response(sample,spec)
stopifnot(identical(actual[c(1,2,3,4)],c("25","21","Prefer not to answer","Prefer not to answer")))
stopifnot(all(is.na(actual[c(5,6,7,8)])))
stopifnot(actual[9]=="125", actual[10]=="34")
stopifnot(actual[11]=="18", actual[12]=="125")
stopifnot(all(is.na(actual[13:16])))
stopifnot(is.na(as_num(actual[3])))
code_map <- c(`0`="Prefer not to answer",`1`="Yes",`2`="No",`3`="Prefer not to answer")
stopifnot(identical(recoded(c("0","1","2","3",""),as.list(code_map)),
                    c("Prefer not to answer","Yes","No","Prefer not to answer",NA_character_)))
cat("AGE / ZERO-REFUSAL UNIT TEST PASSED\n")
