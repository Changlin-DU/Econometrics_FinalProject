# Step 10. Run from the RStudio project root after sections 07-09.
# This file reads the estimates on disk and never fits models.
local({
readout <- function(name) read.csv(file.path("output/tables", paste0(name,".csv")))
main <- readout("ols_fe_comparison")
fit_stats <- readout("within_r2")
key <- function(x) paste(x$Model,x$Outcome)
idx <- match(key(main),key(fit_stats))
stopifnot(nrow(fit_stats)==6, !anyDuplicated(key(fit_stats)),
          all(is.na(idx)==(main$Model=="OLS")),
          all(abs(fit_stats$Overall_R2[na.omit(idx)]-main$R2[!is.na(idx)])<1e-10))
main$Within_R2 <- fit_stats$Within_R2[idx]
zero <- readout("robustness_zeros")
sales <- readout("robustness_sales")
occ <- readout("occupation_results")
joint <- readout("occupation_joint_tests")
outcomes <- c("Non-H-1B employment","Non-H-1B average wage")
stopifnot(identical(main$Model,rep(c("OLS","A","B","C"),2)),
          identical(main$Outcome,rep(outcomes,each=4)),
          identical(zero$Outcome,rep(outcomes,3)), identical(sales$Outcome,rep(outcomes,5)),
          identical(occ$Outcome,rep(c("Employment","Average wage"),each=7)),
          all(occ$PREFIX==rep(c(11,15,17,19,25,29,41),2)),
          all(main$N==3504), all(joint$N==3570),
          all(c(main$Clusters,zero$Clusters,sales$Clusters,joint$Clusters)==51))
same <- function(x,y) stopifnot(max(abs(x-y))<1e-9)
for(d in list(main,zero,sales,occ)){
  same(d$p_value,2*pt(-abs(d$Estimate/d$Cluster_SE),50))
  same(d$CI_low,d$Estimate-qt(.975,50)*d$Cluster_SE)
  same(d$CI_high,d$Estimate+qt(.975,50)*d$Cluster_SE)
}
same(joint$p_value,pf(joint$F_stat,6,50,lower.tail=FALSE))
same(occ$Holm_p,ave(occ$p_value,occ$Outcome,FUN=function(p)p.adjust(p,"holm")))
for(k in c("Estimate","Cluster_SE","R2","N")){
  same(zero[[k]][1:2],main[[k]][c(4,8)])
  same(zero[[k]][3:6],sales[[k]][c(5,6,1,2)])
}
rob <- rbind(zero,sales[c(3,4,7:10),])
stopifnot(all(rob$N==rep(c(3504,3504,3570,3506,3060,3058),each=2)))
rows <- c("ln H, positive counts","ln(1 + H), positive counts","ln(1 + H), full panel",
          "Drop sales zeros only","Exclude sales","Exclude sales and zeros")
jobs <- c("11   Management","15   Computer & math","17   Architecture & engineering",
          "19   Life, physical & social sciences","25   Education & libraries",
          "29   Healthcare & technical","41   Sales & related")
fmt <- function(x) sprintf("%.4f",x)
pv <- function(x) ifelse(x<.0001,"<0.0001",fmt(x))
stars <- function(p) ifelse(p<.01,"***",ifelse(p<.05,"**",ifelse(p<.1,"*","")))
num <- function(x) format(x,big.mark=",",trim=TRUE)
ink <- "#172535"; light <- "#526173"; blue <- "#145594"; teal <- "#007467"
txt <- function(x,y,v,z=1,b=1,a=.5,col=ink) text(x,y,v,cex=z,font=b,adj=c(a,.5),col=col)
rule <- function(y,w=1) segments(4,y,96,y,col=ink,lwd=w)
start <- function(title,sub){
  par(mar=rep(0,4),family="serif",xaxs="i",yaxs="i")
  plot.new(); plot.window(c(0,100),c(0,100))
  txt(4,93,title,1.70,2,0)
  txt(4,85.8,sub,1.02,1,0,light)
  rule(81,2)
}
notes <- function(a,b){
  rule(16,2)
  txt(4,10.9,a,.91,3,0)
  txt(4,5.6,b,.91,3,0)
}
star_note <- "State-clustered standard errors in parentheses (51 clusters). Two-sided tests: *** p < 0.01, ** p < 0.05, * p < 0.10."
tabmain <- function(i){
  d <- main[main$Outcome==outcomes[i],]
  start(paste0("Table ",i+2,".  ",c("Employment","Wage")[i]," regression results"),
        paste0("Dependent variable: ln(",outcomes[i],")     /     Positive H-1B counts, 2015–2024"))
  x <- c(39,55,71,87)
  row <- function(y,l,v,b=1,z=1.07){
    txt(4.4,y,l,z,b,0); txt(x,y,v,z,b)
  }
  row(76,"Specification",c("(1)  Pooled OLS","(2)  FE A","(3)  FE B","(4)  FE C"),2)
  rule(71.6)
  row(66,"ln(H-1B employment)",paste0(fmt(d$Estimate),stars(d$p_value)),2,1.13)
  row(60.8,"",paste0("(",fmt(d$Cluster_SE),")"))
  row(55,"p-value",pv(d$p_value))
  row(49,"State × occupation FE",c("No","Yes","Yes","Yes"))
  row(44.2,"Year FE",c("No","Yes","Absorbed","Absorbed"))
  row(39.4,"State × year FE",c("No","No","Yes","Yes"))
  row(34.6,"Occupation × year FE",c("No","No","No","Yes"))
  row(29.4,"Observations",num(d$N))
  row(24.6,"Overall R²",fmt(d$R2))
  row(19.8,"Within R²",ifelse(is.na(d$Within_R2),"N/A",sprintf("%.6f",d$Within_R2)))
  notes(star_note,"Within R² measures the share of residual log outcome variation explained by log H-1B employment after removing the fixed effects.")
}
tab5 <- function(){
  start("Table 5.  Sensitivity to zero counts and sales occupations",
        "Model C for both log outcomes, 2015–2024. H denotes H-1B employment. Rows 2–6 use ln(1 + H).")
  txt(c(51,82),77,c("Non-H-1B employment","Non-H-1B average wage"),1.09,2)
  txt(4.4,71.5,"Sample and regressor",1,2,0);txt(31,71.5,"N",1,2)
  txt(c(42,54,63,73,85,94),71.5,rep(c("Estimate","p-value","R²"),2),.98,2)
  rule(68)
  y <- seq(63.7,21.2,length.out=6)
  txt(4.4,y-1.7,rows,.98,1,0);txt(31,y-1.7,num(rob$N[seq(1,12,2)]),.99)
  for(i in 1:2){
    d <- rob[rob$Outcome==outcomes[i],]; x <- c(42,73)[i]
    txt(x,y,paste0(fmt(d$Estimate),stars(d$p_value)),1,2)
    txt(x,y-3.95,paste0("(",fmt(d$Cluster_SE),")"),.89,1,.5,light)
    txt(x+12,y-1.7,pv(d$p_value),.94);txt(x+21,y-1.7,fmt(d$R2),.94)
  }
  notes(star_note,"All models include state × occupation, state × year and occupation × year effects. Sales accounts for 64 of 66 zero counts. R² is overall.")
}
tab6 <- function(){
  start("Table 6.  H-1B coefficients by occupation",
        sprintf("Model C, 2015–2024. Slopes on ln(1 + H-1B employment). Overall R²: log employment %.4f, log wage %.4f.", joint$R2[1], joint$R2[2]))
  txt(c(49,80),77,c("Non-H-1B employment","Non-H-1B average wage"),1.08,2)
  txt(4.4,71.5,"SOC group",1,2,0)
  txt(c(39,50,60,70,81,91),71.5,rep(c("Estimate","Raw p","Holm p"),2),.97,2)
  rule(68)
  y <- seq(63.8,22.4,length.out=7)
  txt(4.4,y-1.45,jobs,.94,1,0)
  for(i in 1:2){
    d <- occ[occ$Outcome==joint$Outcome[i],];x <- c(39,70)[i]
    txt(x,y,fmt(d$Estimate),.95,2)
    txt(x,y-3.3,paste0("(",fmt(d$Cluster_SE),")"),.83,1,.5,light)
    txt(x+11,y-1.45,fmt(d$p_value),.96);txt(x+21,y-1.45,fmt(d$Holm_p),.96)
  }
  notes("3,570 observations. Standard errors clustered by state (51 clusters) in parentheses. Holm adjustment covers seven tests per outcome.",
    sprintf("Equal slopes, F(6, 50): employment %.3f (p = %.4f), wages %.3f (p = %.4f). All three sets of Model C fixed effects are included.",
            joint$F_stat[1],joint$p_value[1],joint$F_stat[2],joint$p_value[2]))
}
forest <- function(i){
  labs <- list(c("Pooled OLS","FE A","FE B","FE C"),rows,jobs)[[i]]
  data <- list(main,rob,occ)[[i]]
  start(c("Figure 1.  H-1B coefficients across model specifications",
          "Figure 2.  Sensitivity to zero counts and sales occupations",
          "Figure 3.  H-1B coefficients by occupation")[i],
        c("Positive H-1B counts, 2015–2024. Each model uses ln(H-1B employment) and 3,504 observations. Panel scales differ.",
          "Model C, 2015–2024. H denotes H-1B employment. The first row uses ln H and all other rows use ln(1 + H).",
          "Model C with occupation-specific slopes on ln(1 + H-1B employment). Full panel, 2015–2024, N = 3,570.")[i])
  y <- seq(65,28,length.out=length(labs))
  txt(4.4,75,c("Specification","Sample and regressor","SOC group")[i],1.07,2,0)
  txt(4.4,y,labs,if(i==3).94 else 1.04,1,0)
  for(j in 1:2){
    col <- c(blue,teal)[j]
    x <- c(33,66)[j]
    d <- data[data$Outcome==unique(data$Outcome)[j],]
    ticks <- if(i==1 && j==1) seq(-.1,.3,.1) else if(i==3) seq(-.12,.12,.06) else seq(-.04,.02,.02)
    lim <- range(ticks)+c(-1,1)*diff(range(ticks))*.055
    pos <- function(t) x+21*(t-lim[1])/diff(lim)
    stopifnot(all(d$CI_low>lim[1]),all(d$CI_high<lim[2]))
    txt(x+13,75,outcomes[j],1.1,2,.5,col)
    segments(pos(ticks),24,pos(ticks),69,col=ifelse(abs(ticks)<1e-8,"#657485","#DEE4E9"),lwd=1.2)
    txt(pos(ticks),20.5,sprintf(if(i==1 && j==1)"%.1f" else "%.2f",ticks),.85,1,.5,light)
    segments(pos(d$CI_low),y,pos(d$CI_high),y,col=col,lwd=2.6)
    for(v in list(d$CI_low,d$CI_high))segments(pos(v),y-.78,pos(v),y+.78,col=col,lwd=1.55)
    points(pos(d$Estimate),y,pch=21,bg=col,col="white",cex=1.42)
    txt(x+29,y,fmt(d$Estimate),.98,2,1,col)
  }
  notes("Dots show coefficients for log outcomes. Lines show pointwise 95% confidence intervals clustered by state (51 clusters). The dark line marks zero.",
   c("A includes state × occupation and year effects. B replaces year with state × year effects. C also includes occupation × year effects.",
     "The full panel includes 66 zero counts, 64 in sales. Excluding sales removes all 510 observations for that occupation.",
     sprintf("Joint tests of equal slopes: employment p = %.4f, wages p = %.4f. No slope is significant at 5%% after Holm adjustment.",joint$p_value[1],joint$p_value[2]))[i])
}
pages <- list(table_3_employment=function()tabmain(1),table_4_wages=function()tabmain(2),
              table_5_robustness=tab5,table_6_occupations=tab6,
              figure_1_models=function()forest(1),figure_2_robustness=function()forest(2),
              figure_3_occupations=function()forest(3))
paths <- file.path("output",ifelse(startsWith(names(pages),"table"),"tables","figures"),names(pages))
dir.create("output/figures",showWarnings=FALSE)
render <- function(path,draw,raster=FALSE){
  if(raster) png(paste0(path,".png"),width=3200,height=1800,res=200,pointsize=15,bg="white")
  else pdf(paste0(path,".pdf"),width=16,height=9,pointsize=15,encoding="WinAnsi.enc",useDingbats=FALSE,
           title="H-1B employment and non-H-1B labor market outcomes",bg="white")
  on.exit(dev.off())
  for(f in draw) f()
}
for(i in seq_along(pages)){
  render(paths[i],pages[i])
  render(paths[i],pages[i],TRUE)
}
render("output/regression_results",pages)
message("Exported Tables 3–6 and Figures 1–3 to output/.")
})
