# Section 11. Publication set, generated from the saved estimates without fitting models.
local({
root <- "output/report_exhibits"
for (folder in c("main","appendix")) dir.create(file.path(root,folder),recursive=TRUE,showWarnings=FALSE)
readtab <- function(name) read.csv(file.path("output/tables",paste0(name,".csv")))
m <- readtab("ols_fe_comparison")
w <- readtab("within_r2")
s <- readtab("wage_source_sensitivity")
z <- readtab("robustness_zeros")
r <- readtab("robustness_sales")
o <- readtab("occupation_results")
j <- readtab("occupation_joint_tests")
a <- readtab("summary_table_2")
d <- readtab("occupation_descriptives")
v <- readtab("sales_decomposition")
e <- readtab("economic_significance")
out <- c("Non-H-1B employment","Non-H-1B average wage")
eq <- function(x,y) stopifnot(length(x)==length(y),all(abs(x-y)<1e-9))
stopifnot(identical(m$Model,rep(c("OLS","A","B","C"),2)),identical(m$Outcome,rep(out,each=4)),
          identical(z$Outcome,rep(out,3)),identical(r$Outcome,rep(out,5)),
          all(s$Outcome==out[2]),all(s$Model=="C"),all(s$Year_prefix_rows==c(40,0)),
          all(d$PREFIX==c(11,15,17,19,25,29,41)),all(o$PREFIX==rep(d$PREFIX,2)),
          identical(j$Outcome,c("Employment","Average wage")),identical(o$Outcome,rep(j$Outcome,each=7)),
          identical(a$Sample,rep(c("Full","Main"),each=3)),identical(e$Outcome,out),
          identical(r$Specification,rep(c("log(1+H), all","Drop sales zeros only","log(1+H), H>0",
                                           "Exclude sales","Exclude sales, H>0"),each=2)),
          identical(z$Specification,rep(c("log(H), H>0","log(1+H), H>0","log(1+H), all"),each=2)))
for(t in list(m,s,z,r,o)){
  if("Clusters" %in% names(t)) stopifnot(all(t$Clusters==51))
  eq(t$p_value,2*pt(-abs(t$Estimate/t$Cluster_SE),50))
  eq(t$CI_low,t$Estimate-qt(.975,50)*t$Cluster_SE)
  eq(t$CI_high,t$Estimate+qt(.975,50)*t$Cluster_SE)
}
eq(s$N,c(3504,3464));eq(j$p_value,pf(j$F_stat,6,50,lower.tail=FALSE))
eq(o$Holm_p,ave(o$p_value,o$Outcome,FUN=function(p)p.adjust(p,"holm")))
eq(w$Within_R2,1-w$RSS_full/w$RSS_FE_only)
m$within <- w$Within_R2[match(paste(m$Model,m$Outcome),paste(w$Model,w$Outcome))]
stopifnot(all(is.na(m$within)==(m$Model=="OLS")))
eq(e$change_pct,100*(1.10^m$Estimate[c(4,8)]-1))
eq(e$low95_pct,100*(1.10^m$CI_low[c(4,8)]-1))
eq(e$high95_pct,100*(1.10^m$CI_high[c(4,8)]-1))
for(k in c("Estimate","Cluster_SE","p_value","N","R2")){
 eq(m[[k]][8],s[[k]][1]);eq(m[[k]][c(4,8)],z[[k]][1:2]);eq(z[[k]][3:6],r[[k]][c(5,6,1,2)])
}
eq(v$sales_wage+v$other_wage,v$beta_wage)
eq(v$beta_wage,c(z$Estimate[2],r$Estimate[c(6,4,2)]))
cols <- c("N","Estimate","Cluster_SE","CI_low","CI_high","p_value")
wg <- rbind(s[cols],r[c(6,2,4,8,10),cols])
em <- rbind(z[1,cols],z[NA_integer_,cols],r[c(5,1,3,7,9),cols])
eq(wg$N,c(3504,3464,3504,3570,3506,3060,3058))
eq(em$N[-2],wg$N[-2])
labs <- c("Main sample","Exact wage matches","Positive counts","Full panel","Omit sales zeros","Exclude sales","Exclude sales and zeros")
ink <- "#182C40"; muted <- "#45596B"; blue <- "#155889"
f <- function(x) sprintf("%.4f",x)
p <- function(x) ifelse(x<.0001,"<0.0001",f(x))
n <- function(x) format(x,big.mark=",",trim=TRUE,scientific=FALSE)
stars <- function(x) ifelse(x<.01,"***",ifelse(x<.05,"**",ifelse(x<.1,"*","")))
stopifnot(stars(s$p_value[2])=="*", stars(m$p_value[5])=="*")
# Coordinates in typographic points. Check individual labels against the page width.
txt <- function(x,y,t,size=10,b=1,adj=0,col=ink){
  wid <- strwidth(t,cex=size/10,font=b)
  if(any(x-adj*wid<0 | x+(1-adj)*wid>560)) stop(paste("Check width:",t))
  text(x,y,t,cex=size/10,font=b,adj=c(adj,.5),col=col)
}
line <- function(y) segments(8,y,552,y,col=ink,lwd=.9)
start <- function(h,title,sub){
  par(mar=rep(0,4),family="serif",xaxs="i",yaxs="i")
  plot.new();plot.window(c(0,560),c(0,h))
  txt(8,h-14,title,14,2);txt(8,h-31,sub,9.6,1,0,muted);line(h-42)
}
notes <- function(t){
  line(12*length(t)+7)
  for(i in seq_along(t)) txt(8,10+12*(length(t)-i),t[i],9,3,0,muted)
}
row <- function(y,label,x,val,size=10,b=1,col=ink){
  txt(8,y,label,size,b,0,col);txt(x,y,val,size,b,.5,col)
}
tbl <- function(h){
  start(h,"Table 1.  H-1B employment and non-H-1B labor market outcomes",
        "Log-log estimates for 3,504 state-occupation-year observations with positive H-1B counts, 2015–2024.")
  x <- c(240,331,422,513)
  row(247,"Specification",x,c("Pooled OLS","FE A","FE B","FE C"),10.5,2)
  line(237)
  for(i in 1:2){
    u <- m[m$Outcome==out[i],];y <- c(224,166)[i]
    row(y,c("Log non-H-1B employment","Log non-H-1B average wage")[i],x,
        paste0(f(u$Estimate),stars(u$p_value)),10.5,2,blue)
    row(y-13,"Clustered SE",x,f(u$Cluster_SE),9.5)
    row(y-26,"Overall R²",x,f(u$R2),9.5)
    row(y-39,"Within R²",x,ifelse(is.na(u$within),"N/A",sprintf("%.6f",u$within)),9.5)
  }
  line(117)
  row(105,"State × occupation FE",x,c("No","Yes","Yes","Yes"))
  row(91,"Year FE",x,c("No","Yes","Absorbed","Absorbed"))
  row(77,"State × year FE",x,c("No","No","Yes","Yes"))
  row(63,"Occupation × year FE",x,c("No","No","No","Yes"))
  line(54)
  txt(8,44,"FE C    Estimated changes for 10% higher H-1B employment (95% confidence intervals)",9.6,2,0,blue)
  txt(c(8,285),31,sprintf("%s   %.4f%%   [%+.4f%%, %+.4f%%]",c("Employment","Average wage"),e$change_pct,e$low95_pct,e$high95_pct),9.5)
  notes("Slopes on log H-1B employment. SEs use 51 state clusters. Two-sided tests: * p < 0.10, ** p < 0.05, *** p < 0.01.")
}
fig <- function(h){
  start(h,"Figure 2.  Wage estimates across samples and H-1B measures",
        "Model C with log non-H-1B average wage as the outcome. H denotes H-1B employment.")
  y <- c(197,177,137,117,97,77,57)
  pos <- function(u) 213+220*(u+.04)/.06
  ticks <- seq(-.04,.02,.01)
  stopifnot(all(wg$CI_low>min(ticks)),all(wg$CI_high<max(ticks)))
  txt(8,235,"Sample",10,2)
  txt(c(167,323,475,531),235,c("N","Coefficient and 95% interval","Estimate","p-value"),10,2,.5)
  txt(8,c(216,156),c("A.  ln H","B.  ln(1 + H)"),10.5,2,0,blue)
  txt(8,y,labs,10);txt(167,y,n(wg$N),10,1,.5)
  segments(pos(ticks),49,pos(ticks),213,lty=ifelse(abs(ticks)<1e-8,2,1),
           col=ifelse(abs(ticks)<1e-8,ink,"#DAE1E7"))
  txt(pos(ticks),40,sprintf("%.2f",ticks),9,1,.5,muted)
  segments(pos(wg$CI_low),y,pos(wg$CI_high),y,lwd=1.8,col=blue)
  for(t in list(wg$CI_low,wg$CI_high))segments(pos(t),y-3,pos(t),y+3,col=blue)
  points(pos(wg$Estimate),y,pch=21,bg=blue,col="white",cex=1.25)
  txt(475,y,f(wg$Estimate),10,2,.5);txt(531,y,p(wg$p_value),10,1,.5)
  notes(c("Intervals use 51 state clusters. Panel A excludes zero counts. Exact matches also exclude 40 rows without a state-specific match.",
          "Panel B uses ln(1 + H). Its slopes are not constant elasticities in H. The full panel includes 64 sales zeros and two other zeros."))
}
a1 <- function(h){
  start(h,"Table A1.  Descriptive statistics by sample","Each state-occupation-year observation has equal weight. Wages are in nominal dollars.")
  x <- c(172,235,315,387,461,526)
  row(207,"Variable",x,c("N","Mean","SD","Min","Median","Max"),10,2)
  for(i in 1:2){
    y <- c(187,106)[i]
    txt(8,y,c("A.  Full panel","B.  Main sample with positive H-1B employment")[i],10.5,2,0,blue)
    for(k in 1:3){
      b <- a[3*(i-1)+k,]
      val <- mapply(function(u,g)formatC(u,format="f",digits=g,big.mark=","),as.numeric(b[3:8]),c(0,1,1,0,1,0))
      row(y-17*k,c("H-1B employment","Non-H-1B employment","Non-H-1B wage ($)")[k],x,val,9.5)
    }
  }
  notes(c("The panel covers 50 states and DC, seven occupations and ten years. The main sample excludes 66 observations with zero H-1B counts.",
          "Non-H-1B employment and wages are derived from total and H-1B employment and wage bills. Citizenship is not observed separately."))
}
a2 <- function(h){
  start(h,"Table A2.  Employment and wages by occupation","Each group has 510 observations. Employment counts sum annual observations from 2015 through 2024.")
  x <- c(215,294,367,429,486,538)
  row(201,"Occupation",x,c("H-1B","Non-H-1B","Share of\nall H-1B","H-1B share\nin group","Mean\nwage ($)","Zero\ncells"),9.5,2)
  y <- seq(176,62,by=-19)
  txt(8,y,paste(d$PREFIX,d$occupation,sep="  "),9.4)
  vals <- list(n(d$h1b_sum),n(d$non_h1b_sum),sprintf("%.2f%%",d$h1b_pct_of_sample_h1b),
     sprintf("%.2f%%",d$h1b_pct_of_group_jobs),n(round(d$non_h1b_mean_wage_usd)),d$zero_h1b_cells)
  for(i in 1:6) txt(x[i],y,vals[[i]],9.5,1,.5,if(i==3)blue else ink)
  notes(c("The first share uses all H-1B jobs in the seven groups. The second uses total employment in the same occupation.",
          "Mean non-H-1B wages use non-H-1B employment weights. Zero cells have no recorded H-1B employment.",
          "Counts include repeat workers across years. Occupation labels follow the project groupings."))
}
a3 <- function(h){
  start(h,"Table A3.  Sample sensitivity for employment and wages","Model C with log non-H-1B outcomes. H denotes H-1B employment. Panel A uses positive counts.")
  txt(c(266,457),233,c("Employment","Average wage"),10.5,2,.5,blue)
  x <- c(150,207,270,328,394,457,525)
  row(218,"Sample",x,c("N",rep(c("Slope","SE","p-value"),2)),9.8,2)
  txt(8,c(202,140),c("A.  ln H","B.  ln(1 + H)"),10,2,0,blue)
  for(i in 1:7){
    val <- function(t)c(f(t$Estimate[i]),f(t$Cluster_SE[i]),p(t$p_value[i]))
    row(c(183,164,122,103,84,65,46)[i],labs[i],x,c(n(wg$N[i]),if(i==2)rep("—",3) else val(em),val(wg)),9.6)
  }
  notes(c("All rows include state × occupation, state × year and occupation × year effects. SEs use 51 state clusters. Tests are two-sided.",
          "Exact matches remove 40 rows matched only by year and occupation. This check was run for wages only."))
}
a4 <- function(h){
  start(h,"Table A4.  Sales and the common wage coefficient","Sales accounts for 0.52% of H-1B employment in these seven occupations. X denotes the regressor shown in each row.")
  x <- c(219,287,363,441,521)
  row(179,"Sample and regressor",x,c("N","Sales share of\nresidual X variation","Sales\nterm","Other six\ncombined","Wage\ncoefficient"),9.6,2)
  l <- c("ln H, positive counts","ln(1 + H), positive counts","ln(1 + H), omit sales zeros","ln(1 + H), full panel")
  for(i in 1:4)row(186-29*i,l[i],x,c(n(v$N[i]),sprintf("%.2f%%",v$sales_x_pct[i]),
    sprintf("%.5f",c(v$sales_wage[i],v$other_wage[i],v$beta_wage[i]))),9.8)
  notes(c("The share uses squared residuals of X after removing the three sets of Model C fixed effects.",
          "The two terms sum to the slope before rounding. Each uses its group's residual cross-products divided by the full residual sum of squares of X.",
          "These terms describe one common slope. They do not measure occupation-specific effects or re-estimated slopes after dropping sales."))
}
a5 <- function(h){
  start(h,"Table A5.  H-1B slopes by occupation","Model C with separate slopes on ln(1 + H-1B employment). Both log outcomes use all 3,570 observations.")
  txt(c(267,456),251,c("Employment","Average wage"),10.5,2,.5,blue)
  x <- c(206,267,328,395,456,518)
  row(236,"Occupation",x,rep(c("Slope (SE)","Raw p","Holm p"),2),9.5,2)
  for(i in 1:7){
    y <- 239-24*i
    txt(8,y,c("11  Management, business & finance","15  Computer & math","17  Architecture & engineering",
      "19  Life, physical & social sciences","25  Education, training & libraries","29  Healthcare & technical","41  Sales & related")[i],9.3)
    k <- c(i,i+7)
    txt(x[c(1,4)],y,paste0(f(o$Estimate[k]),"\n(",f(o$Cluster_SE[k]),")"),9,1,.5)
    txt(x[c(2,5)],y,f(o$p_value[k]),9.5,1,.5)
    txt(x[c(3,6)],y,f(o$Holm_p[k]),9.5,1,.5)
  }
  txt(8,46,sprintf("Equal slopes, F(6, 50)     Employment %.3f (p = %.4f)      Average wage %.3f (p = %.4f)",j$F_stat[1],j$p_value[1],j$F_stat[2],j$p_value[2]),10,2,0,blue)
  notes(c("State-clustered standard errors appear in parentheses. Holm adjustment covers seven tests per outcome.",
          "The joint tests compare the seven slopes with one another. Individual tests compare each slope with zero."))
}
sys.source("scripts/geography_annual.R",envir=environment())
pages <- list(geo,tbl,fig,a1,a2,a3,a4,a5,a6)
names(pages) <- c("main/figure_1_state_maps","main/table_1_models","main/figure_2_wage_sensitivity","appendix/table_A1_sample",
 "appendix/table_A2_occupations","appendix/table_A3_sensitivity","appendix/table_A4_sales","appendix/table_A5_heterogeneity","appendix/table_A6_annual")
heights <- c(306,304,292,264,264,290,244,308,282)
render <- function(path,ids,raster=FALSE){
  height <- max(heights[ids])
  if(raster) png(paste0(path,".png"),width=560*5,height=height*5,res=360,pointsize=10)
  else pdf(paste0(path,".pdf"),width=560/72,height=height/72,pointsize=10,useDingbats=FALSE,encoding="WinAnsi.enc")
  on.exit(dev.off())
  for(i in ids) pages[[i]](height)
}
for(i in seq_along(pages)){
  path <- file.path(root,names(pages)[i])
  render(path,i);render(path,i,TRUE)
}
# Preserve each page's compact height in the merged PDF when Poppler is available.
merge_pages <- function(file,ids){
  if(nzchar(Sys.which("pdfunite"))){
    status <- system2("pdfunite",c(paste0(file.path(root,names(pages)[ids]),".pdf"),file.path(root,paste0(file,".pdf"))))
    stopifnot(status==0)
  } else render(file.path(root,file),ids)
}
merge_pages("main_exhibits",1:3)
merge_pages("appendix_exhibits",4:9)
merge_pages("all_exhibits",1:9)
files <- c("data/figure_1_state_maps.csv","data/table_A6_annual.csv","main_exhibits.pdf","appendix_exhibits.pdf","all_exhibits.pdf",
           paste0(names(pages),".pdf"),paste0(names(pages),".png"))
local({
  old <- setwd(root)
  on.exit(setwd(old))
  if(nzchar(Sys.which("zip"))) {
    temp <- tempfile(tmpdir=".",fileext=".zip")
    stopifnot(system2("zip",c("-q",temp,files))==0,file.rename(temp,"report_exhibits.zip"))
  }
})
message("Verified and exported nine exhibits to ",root)
})
