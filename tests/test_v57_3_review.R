# Synthetic unit checks for deliberate age refusal, underage review, ID safety,
# and nonexclusive education-field counts. Never accesses participant data.
source("R/05_logs.R")
source("R/26_review_age_contact_v57_3.R")
config<-list(survey=list(fields=list(age=list(column="age",decline_codes=c("0","999"),
  conditional_value_column="age_years",provided_code="1",min_age=18,max_age=125))))
raw<-data.frame(age=c("0","17","18","125","999","140","1"),
 age_years=c(NA,NA,NA,NA,NA,NA,"23"),stringsAsFactors=FALSE)
state<-vapply(seq_len(nrow(raw)),function(i)bart573_age_info(raw,config,i)$state,character(1))
stopifnot(identical(state,c("declined","under_minimum","valid","valid","declined","invalid","valid")))
stopifnot(isFALSE(bart573_contact_like_id("29")),
          isTRUE(bart573_contact_like_id("6145550100")),
          isTRUE(bart573_contact_like_id("name@example.com")),
          identical(bart573_safe_id("6145550100"),"6145550100"),
          identical(bart573_safe_id("(614) 555-0100"),"(614) 555-0100"),
          identical(bart573_safe_id(c(NA_character_,"")),c("(missing)","(missing)")))
flow<-data.frame(row_in_source=1:7,participant_number=c("1","2","3","4","5","6","6145550100"),
 source_id=rep("s.01234567-89ab-4cde-8123-123456789abc.txt",7),include=rep(TRUE,7))
cases<-bart573_review_cases(list(raw=raw,flow=flow),config)
stopifnot(sum(cases$category=="age_conflicts_with_18plus_screening")==1L)
stopifnot(sum(cases$category=="identity_possible_contact_detail")==1L)
stopifnot(!any(cases$detail=="6145550100"))
fields<-bart573_field_counts(c("P1","P2","P3"),c("Ceramics; Astronomy","Ceramics; Ceramics","Astronomy"))
stopifnot(fields$n_people[fields$field=="Ceramics"]==2L,
          fields$n_people[fields$field=="Astronomy"]==2L)
cat("V57.3 AGE REFUSAL/UNDERAGE REVIEW, CONTACT ID, EDUCATION COUNTS PASS\n")
