# Run from FinalProject. Diagnostic only. Keep the H-1B fields unchanged.
src <- path.expand("~/Desktop/Honor_Thesis_Data")
d <- read.csv("final_dataset.csv")
x <- read.csv(file.path(src,"two_datasets/oews_2015_2024_selected.csv"))
x$key <- with(x,paste(year,state,substr(occ_code,1,2)))
keys <- with(d,paste(Year,EMPLOYER_STATE,PREFIX))
sum_emp <- tapply(x$tot_emp,x$key,sum)[keys]
w <- read.csv(file.path(src,"0127latest/h1b_oews_2015_2024_merged_avg_hyphen_all_nomissing.csv"))
matched <- function(val) {
  local <- tapply(val,with(w,paste(FISCAL_YEAR,EMPLOYER_STATE,substr(SOC_CODE,1,2))),mean)[keys]
  fallback <- tapply(val,with(w,paste(FISCAL_YEAR,substr(SOC_CODE,1,2))),mean)[with(d,paste(Year,PREFIX))]
  stopifnot(all(is.na(local)==(d$wage_fill_source=="year_prefix")))
  ifelse(is.na(local),fallback,local)
}
stopifnot(all(sum_emp==d$total_oews_worker),
          all(abs(matched(w$a_mean)-d$avg_oews_wage)<1e-6),
          all(abs(matched(w$average_wage)-d$avg_h1b_wage)<1e-6))
print(with(d,table(wage_fill_source,total_h1b_worker==0)))
major <- x[grepl("-0000$",x$occ_code),]
stopifnot(!anyDuplicated(major$key))
idx <- match(keys,major$key)
print(keys[is.na(idx)])
stopifnot(setequal(keys[is.na(idx)],c("2020 NV 25","2021 OK 25")))
d$total_oews_worker <- major$tot_emp[idx]
d$avg_oews_wage <- major$a_mean[idx]
# BLS published counts but withheld wages. Keep a common sample for comparison.
d$total_oews_worker[keys=="2020 NV 25"] <- 50730
d$total_oews_worker[keys=="2021 OK 25"] <- 91060
d <- within(d,{
 ratio <- total_h1b_worker/total_oews_worker
 non_h1b_total_employee <- total_oews_worker-total_h1b_worker
 non_h1b_share <- 1-ratio
 oews_total_wage_est <- total_oews_worker*avg_oews_wage
 non_h1b_total_wage_est <- oews_total_wage_est-h1b_total_wage_est
 non_h1b_average_wage <- non_h1b_total_wage_est/non_h1b_total_employee
})
stopifnot(all(d$non_h1b_total_employee>0),all(d$non_h1b_average_wage>0,na.rm=TRUE))
write.csv(d,"review/major_only_diagnostic.csv",row.names=FALSE)
# Reuse the existing model code and only change counts in sample checks and output paths.
code <- readLines("scripts/regression.R")
piece <- function(a,b)code[grep(a,code)[1]:(grep(b,code)[1]-1)]
body <- c(piece("^# 05\\.","^# 06\\."),piece("^# 07\\.","^# 10\\."))
body <- gsub("output/tables/","review/",body,fixed=TRUE)
body <- gsub("3570, 3506, 3504, 3060, 3058","3568, 3504, 3502, 3058, 3056",body,fixed=TRUE)
panel <- subset(d,!is.na(avg_oews_wage))
eval(parse(text=body))
