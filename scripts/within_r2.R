# 08C. Run from the project root after section 08. No additional regressors.
within_results <- local({
  d <- subset(read.csv("final_dataset.csv"), total_h1b_worker > 0)
  d <- transform(d, s=factor(EMPLOYER_STATE), o=factor(PREFIX), t_year=factor(Year))
  refs <- read.csv("output/tables/ols_fe_comparison.csv")
  outcomes <- c("Non-H-1B employment","Non-H-1B average wage")
  z <- with(d,cbind(log(total_h1b_worker),log(non_h1b_total_employee),
                    log(non_h1b_average_wage)))
  stopifnot(nrow(d)==3504, all(is.finite(z)), !anyDuplicated(d[c("s","o","t_year")]))
  # Project log H and both log outcomes on the exact dummy spaces of section 08.
  fe <- list(A=~s*o + t_year, B=~s*o + s*t_year, C=~s*o + s*t_year + o*t_year)
  tss <- colSums(scale(z[,2:3],scale=FALSE)^2)
  result <- lapply(names(fe),function(k) {
    b <- refs[refs$Model==k,]
    stopifnot(nrow(b)==2, setequal(b$Outcome,outcomes), all(b$N==nrow(d)))
    b <- b[match(outcomes,b$Outcome),]
    r <- qr.resid(qr(model.matrix(fe[[k]],d)),z)
    x <- r[,1]
    y <- r[,2:3]
    rss_fe <- colSums(y^2)
    rss_full <- colSums((y - outer(x,b$Estimate))^2)
    # Within R2 uses the FE-only residual sum of squares as the denominator.
    within <- 1 - rss_full/rss_fe
    stopifnot(max(abs(crossprod(x,y)/sum(x^2)-b$Estimate)) < 1e-9,
              max(abs(1-rss_full/tss-b$R2)) < 1e-9,
              max(abs(within-cor(r)[1,2:3]^2)) < 1e-10)
    data.frame(Model=k,Outcome=outcomes,N=b$N,Overall_R2=b$R2,
               Within_R2=within,Within_pct=100*within,
               RSS_FE_only=rss_fe,RSS_full=rss_full,row.names=NULL)
  })
  tab <- do.call(rbind,result)
  write.csv(tab,"output/tables/within_r2.csv",row.names=FALSE)
  tab
})
print(within_results[1:6],row.names=FALSE,digits=8)
