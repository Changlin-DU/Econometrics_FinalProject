# 09D. Run from the project root after 06B, 08 and 09B.
# Frisch-Waugh-Lovell accounting for existing common-slope specifications.
sales_decomposition <- local({
  d <- read.csv("final_dataset.csv")
  read_table <- function(name) read.csv(paste0("output/tables/", name, ".csv"))
  occ <- read_table("occupation_descriptives")
  main <- subset(read_table("ols_fe_comparison"), Model == "C")
  cases <- read_table("robustness_sales")
  stopifnot(nrow(d)==3570, all(with(d,table(EMPLOYER_STATE,PREFIX,Year))==1),
            nrow(occ)==7, setequal(d$PREFIX,occ$PREFIX))
  # Iterated demeaning is required for the unbalanced positive-count sample.
  absorb <- function(z, m) {
    groups <- with(z,list(interaction(EMPLOYER_STATE,PREFIX,drop=TRUE),
                          interaction(EMPLOYER_STATE,Year,drop=TRUE),
                          interaction(PREFIX,Year,drop=TRUE)))
    means <- function(g) rowsum(m,g) / as.numeric(table(g))
    for (i in seq_len(500)) {
      for (g in groups) m <- m - means(g)[as.integer(g),,drop=FALSE]
      if (all(vapply(groups,function(g) max(abs(means(g))) < 1e-12,logical(1)))) return(m)
    }
    stop("Fixed-effect absorption did not converge.")
  }
  split_case <- function(z, label, plus=TRUE) {
    h <- z$total_h1b_worker
    x <- if (plus) log1p(h) else log(h)
    r <- absorb(z,cbind(x,log(z$non_h1b_total_employee),log(z$non_h1b_average_wage)))
    # Group terms share the same denominator. Their sum recovers each slope.
    ss <- sum(r[,1]^2)
    terms <- rowsum(r * r[,1],z$PREFIX) / ss
    code <- as.integer(rownames(terms))
    lookup <- occ[match(code,occ$PREFIX),]
    a <- data.frame(specification=label, N=nrow(z), PREFIX=code, occupation=lookup$occupation,
                    cells=as.integer(table(z$PREFIX)), zeros=as.integer(rowsum(+(h==0),z$PREFIX)),
                    h1b_share_pct=100*as.numeric(rowsum(h,z$PREFIX))/sum(h),
                    residual_x_share_pct=100*terms[,1],
                    employment_term=terms[,2], wage_term=terms[,3],row.names=NULL)
    ref <- if (plus) cases[cases$Specification==label,] else main
    targets <- ref$Estimate[match(c("Non-H-1B employment","Non-H-1B average wage"),ref$Outcome)]
    stopifnot(nrow(ref)==2, all(ref$N==nrow(z)),sum(a$cells)==nrow(z),
              max(abs(a$h1b_share_pct-lookup$h1b_pct_of_sample_h1b))<1e-9,
              abs(sum(a$residual_x_share_pct)-100)<1e-9,
              max(abs(colSums(a[c("employment_term","wage_term")])-targets))<1e-9)
    a
  }
  positive <- subset(d,total_h1b_worker>0)
  parts <- list(split_case(positive,"log(H), H>0",FALSE),
                split_case(positive,"log(1+H), H>0"),
                split_case(subset(d,PREFIX!=41 | total_h1b_worker>0),"Drop sales zeros only"),
                split_case(d,"log(1+H), all"))
  detail <- do.call(rbind,parts)
  totals <- do.call(rbind,lapply(parts,function(a) {
    s <- a$PREFIX==41
    data.frame(specification=a$specification[1],N=a$N[1],sales_cells=a$cells[s],
               sales_zeros=a$zeros[s],sales_h1b_pct=a$h1b_share_pct[s],
               sales_x_pct=a$residual_x_share_pct[s],
               sales_emp=a$employment_term[s],other_emp=sum(a$employment_term[!s]),
               beta_emp=sum(a$employment_term),sales_wage=a$wage_term[s],
               other_wage=sum(a$wage_term[!s]),beta_wage=sum(a$wage_term))
  }))
  write.csv(detail,"output/tables/occupation_decomposition.csv",row.names=FALSE)
  write.csv(totals,"output/tables/sales_decomposition.csv",row.names=FALSE)
  totals
})
print(sales_decomposition,row.names=FALSE,digits=6)

local({
  a <- sales_decomposition
  draw <- function(ext) {
    path <- paste0("output/figures/sales_decomposition",ext)
    if (ext==".pdf") pdf(path,width=13.5,height=6.3,useDingbats=FALSE)
    else png(path,width=2700,height=1260,res=200)
    on.exit(dev.off())
    par(mar=rep(0,4),family="serif",xaxs="i",yaxs="i")
    plot.new()
    plot.window(c(0,100),c(0,100))
    ink <- "#172535"; gray <- "#526173"; blue <- "#145594"
    txt <- function(x,y,s,size=1,b=1,adj=0,col=ink)
      text(x,y,s,cex=size,font=b,adj=c(adj,.5),col=col)
    txt(3,92,"Sales and the H-1B wage coefficient",1.68,2)
    txt(3,83,sprintf("Sales accounts for %.2f%% of H-1B employment across the seven occupations. Its share of residual variation depends on the sample and transformation.",a$sales_h1b_pct[1]),1.01,col=gray)
    segments(3,c(77,64,26),97,c(77,64,26),col=ink,lwd=c(1.5,.8,1.5))
    txt(3,70.5,"Model C sample",1.04,2)
    txt(c(31,47,67,79,92),70.5,c("N","Sales share of residual\nvariation in X","Sales\nterm","Other six\ncombined","Wage\ncoefficient"),1.02,2,.5)
    y <- c(58,49,40,31)
    txt(3,y,c("log(H), positive counts","log(1 + H), positive counts","log(1 + H), omit sales zeros","log(1 + H), full sample"),1.03)
    txt(31,y,format(a$N,big.mark=","),1.02,1,.5)
    rect(36,y-1.9,36+.56*a$sales_x_pct,y+1.9,col=blue,border=NA)
    txt(36.8+.56*a$sales_x_pct,y,sprintf("%.2f%%",a$sales_x_pct),1,2,0,blue)
    txt(67,y,sprintf("%.5f",a$sales_wage),1.05,1,.5)
    txt(79,y,sprintf("%.5f",a$other_wage),1.05,1,.5)
    txt(92,y,sprintf("%.5f",a$beta_wage),1.05,2,.5)
    txt(3,20,"X is the transformed H-1B count. Bars show the sales share of its sum of squared residuals after removing all three sets of fixed effects.",.96,3,0,gray)
    txt(3,14,"The sales and other six terms add to the common wage coefficient before rounding. Each term uses the same full estimation sample within its row.",.96,3,0,gray)
    txt(3,8,"The last two rows differ by 64 sales observations with zero H-1B employment. The decomposition does not estimate separate occupational effects.",.96,3,0,gray)
  }
  for (ext in c(".pdf",".png")) draw(ext)
})
