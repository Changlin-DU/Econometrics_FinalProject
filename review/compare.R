# Run from FinalProject after check.R. Same model C, same rows within each comparison.
old <- read.csv("final_dataset.csv")
new <- read.csv("review/major_only_diagnostic.csv")
stopifnot(identical(old[1:4],new[1:4]))
estimate <- function(d,kind,source){
  x <- if(kind=="Main") log(d$total_h1b_worker) else log1p(d$total_h1b_worker)
  z <- cbind(x,log(d$non_h1b_total_employee),log(d$non_h1b_average_wage))
  groups <- with(d,list(interaction(EMPLOYER_STATE,PREFIX,drop=TRUE),
                        interaction(EMPLOYER_STATE,Year),interaction(PREFIX,Year,drop=TRUE)))
  for(i in 1:100){
    last <- z
    for(group in groups){
      g <- as.integer(group)
      z <- z-(rowsum(z,g)/tabulate(g))[g,,drop=FALSE]
    }
    if(max(abs(last-z))<1e-12)break
  }
  stopifnot(i<100)
  x <- z[,1]
  b <- drop(crossprod(x,z[,2:3]))/sum(x*x)
  e <- z[,2:3]-outer(x,b)
  n <- nrow(z)
  k <- length(unique(d$PREFIX))
  rank <- 51*k+51*9+(k-1)*9+1
  se <- sqrt(colSums(rowsum(e*x,d$EMPLOYER_STATE)^2)*51/50*(n-1)/(n-rank))/sum(x*x)
  data.frame(Sample=kind,OEWS=source,Outcome=c("Employment","Wage"),N=n,Estimate=b,
             SE=se,p=2*pt(-abs(b/se),50))
}
res <- do.call(rbind,lapply(c("Main","Log1p","Log1p excluding sales"),function(kind){
 j <- !is.na(new$avg_oews_wage)
 if(kind=="Main") j <- j & old$total_h1b_worker>0
 if(kind=="Log1p excluding sales") j <- j & old$PREFIX!=41
 rbind(estimate(old[j,],kind,"Original"),estimate(new[j,],kind,"Major only"))
}))
ref <- rbind(read.csv("review/robustness_zeros.csv")[c(1,2,5,6),],read.csv("review/robustness_sales.csv")[7:8,])
check <- subset(res,OEWS=="Major only")
stopifnot(max(abs(check$Estimate-ref$Estimate))<1e-8,max(abs(check$SE-ref$Cluster_SE))<1e-8)
write.csv(res,"review/matched_comparison.csv",row.names=FALSE)
print(res,digits=4)
