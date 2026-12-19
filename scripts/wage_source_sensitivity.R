# 09E. Run from the project root after section 08. The source flag only filters rows.
wage_source_results <- local({
  d <- read.csv("final_dataset.csv")
  exact <- "exact_year_state_prefix"
  stopifnot(nrow(d)==3570, !anyDuplicated(d[c("EMPLOYER_STATE","PREFIX","Year")]),
            all(d$wage_fill_source %in% c(exact,"year_prefix")),
            all(d$total_h1b_worker>=0),sum(d$total_h1b_worker==0)==66,
            all(d$wage_fill_source[d$total_h1b_worker==0]=="year_prefix"))
  main <- subset(d,total_h1b_worker>0)
  keep <- main$wage_fill_source==exact
  z <- main[keep,]
  stopifnot(nrow(main)==3504,sum(!keep)==40,nrow(z)==3464,
            all(with(z,table(EMPLOYER_STATE,PREFIX))>0))
  ref <- subset(read.csv("output/tables/ols_fe_comparison.csv"),
                Model=="C" & Outcome=="Non-H-1B average wage")
  stopifnot(nrow(ref)==1,ref$N==nrow(main),ref$Clusters==51)
  z <- transform(z,s=factor(EMPLOYER_STATE),o=factor(PREFIX),t_year=factor(Year),
                 ln_h1b=log(total_h1b_worker),ln_wage=log(non_h1b_average_wage))
  fit <- lm(ln_wage ~ ln_h1b + s*o + s*t_year + o*t_year,data=z,na.action=na.fail)
  G <- nlevels(z$s)
  stopifnot(G==51,nlevels(z$o)==7,nlevels(z$t_year)==10,nobs(fit)==nrow(z))
  V <- sandwich::vcovCL(fit,cluster=z$s,type="HC1",cadjust=TRUE)
  b <- unname(coef(fit)["ln_h1b"])
  se <- sqrt(V["ln_h1b","ln_h1b"])
  m <- qt(.975,G-1)*se
  test <- data.frame(Model="C",Outcome=ref$Outcome,Estimate=b,Cluster_SE=se,
                     CI_low=b-m,CI_high=b+m,p_value=2*pt(-abs(b/se),G-1),
                     N=nobs(fit),Clusters=G,R2=summary(fit)$r.squared)
  a <- rbind(ref,test)
  rownames(a) <- NULL
  a$Sample <- c("Main","Exact year-state-occupation only")
  a$Year_prefix_rows <- c(sum(!keep),0)
  for (v in c("Estimate","CI_low","CI_high"))
    a[[paste0(v,"_pct_for_10pct_H")]] <- 100*expm1(log1p(.1)*a[[v]])
  a <- a[c("Sample",setdiff(names(a),"Sample"))]
  stopifnot(all(is.finite(a$Cluster_SE)),all(a$Cluster_SE>0),
            all(abs(a$p_value-2*pt(-abs(a$Estimate/a$Cluster_SE),50))<1e-10))
  write.csv(a,"output/tables/wage_source_sensitivity.csv",row.names=FALSE)
  a
})
print(wage_source_results[c("Sample","N","Estimate","Cluster_SE","CI_low","CI_high","p_value")],
      row.names=FALSE,digits=7)

local({
  a <- wage_source_results
  draw <- function(ext) {
    path <- paste0("output/tables/wage_source_sensitivity",ext)
    if (ext==".pdf") pdf(path,width=13.5,height=6.5,useDingbats=FALSE)
    else png(path,width=2700,height=1300,res=200)
    on.exit(dev.off())
    par(mar=rep(0,4),family="serif",xaxs="i",yaxs="i")
    plot.new()
    plot.window(c(0,100),c(0,100))
    ink <- "#172535"
    txt <- function(x,y,s,size=1,b=1,adj=0,col=ink)
      text(x,y,s,cex=size,font=b,adj=c(adj,.5),col=col)
    txt(4,92,"Wage sensitivity to the source of wage data",1.65,2)
    txt(4,84,"Model C   |   Log non-H-1B average wage   |   Positive H-1B counts, 2015-2024",1.08,col="#526173")
    segments(4,c(78,68,36,21),96,c(78,68,36,21),col=ink,lwd=c(1.6,.8,.6,1.6))
    row <- function(y,label,value,b=1) {
      txt(4,y,label,1.06,b)
      txt(c(54,82),y,value,1.06,b,.5)
    }
    row(73,"Wage source",c("Main sample","Exact state matches only"),2)
    row(62,"Observations",format(a$N,big.mark=","))
    row(56,"Year-occupation matches without state",a$Year_prefix_rows)
    row(50,"Log H-1B employment coefficient",sprintf("%.5f",a$Estimate),2)
    row(44,"State-clustered standard error",sprintf("%.5f",a$Cluster_SE))
    row(38.8,"Two-sided p-value",sprintf("%.4f",a$p_value))
    row(32,"95% confidence interval",sprintf("[%+.5f, %+.5f]",a$CI_low,a$CI_high))
    row(25.5,"Wage change for 10% higher H-1B employment",sprintf("%.4f%%",a$Estimate_pct_for_10pct_H))
    txt(4,15,"Both samples cover 357 state-occupation markets and 51 state-level clusters. The restricted sample drops 40 year-occupation matches.",.96,3)
    txt(4,9,"Both specifications include state-by-occupation, state-by-year and occupation-by-year fixed effects. Confidence intervals use 50 degrees of freedom.",.96,3)
  }
  for (ext in c(".pdf",".png")) draw(ext)
})
