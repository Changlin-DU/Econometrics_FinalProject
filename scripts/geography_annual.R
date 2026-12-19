# Loaded in the local scope of report_exhibits.R. Only geometry comes from usmap.
panel <- read.csv("final_dataset.csv")
stopifnot(nrow(panel)==3570, setequal(panel$Year,2015:2024),
          setequal(panel$EMPLOYER_STATE,c(state.abb,"DC")), setequal(panel$PREFIX,d$PREFIX),
          all(with(panel,table(EMPLOYER_STATE,PREFIX,Year))==1),
          all(with(panel,total_h1b_worker+non_h1b_total_employee==total_oews_worker)))
totals <- function(group) {
  b <- aggregate(panel[c("total_h1b_worker","non_h1b_total_employee","total_oews_worker",
                          "h1b_total_wage_est","non_h1b_total_wage_est")],panel[group],sum)
  stopifnot(all(b$total_h1b_worker>0),all(b$non_h1b_total_employee>0))
  transform(b,H_pct=100*total_h1b_worker/total_oews_worker,
            nonH_pct=100*non_h1b_total_employee/total_oews_worker)
}
yr <- totals("Year")
st <- transform(totals("EMPLOYER_STATE"),
                H_wage=h1b_total_wage_est/total_h1b_worker,
                nonH_wage=non_h1b_total_wage_est/non_h1b_total_employee)
st$gap_pct <- with(st,100*(H_wage/nonH_wage-1))
yr <- yr[c("Year","total_h1b_worker","non_h1b_total_employee","total_oews_worker","H_pct","nonH_pct")]
stopifnot(nrow(st)==51,nrow(yr)==10,all(yr$Year==2015:2024))
eq(colSums(yr[2:4]),colSums(st[2:4]))
eq(colSums(yr[2:4]),colSums(d[c("h1b_sum","non_h1b_sum","total_sum")]))
eq(yr$H_pct+yr$nonH_pct,rep(100,10))
# Independent checks using weighted cell means and cell ratios.
for(i in seq_len(nrow(st))){
  q <- panel[panel$EMPLOYER_STATE==st$EMPLOYER_STATE[i],]
  eq(st$H_wage[i],weighted.mean(q$avg_h1b_wage,q$total_h1b_worker))
  eq(st$nonH_wage[i],weighted.mean(q$non_h1b_average_wage,q$non_h1b_total_employee))
  eq(st$H_pct[i],100*weighted.mean(q$ratio,q$total_oews_worker))
}
sh <- usmap::us_map(regions="states")
sh <- sh[match(st$EMPLOYER_STATE,sh$abbr),]
stopifnot(all(sh$abbr==st$EMPLOYER_STATE),!any(sf::st_is_empty(sh)))
box <- sf::st_bbox(sh)
scale_xy <- 258/unname(box[3]-box[1])
# Keep polygon rings together to preserve islands and holes.
paths <- lapply(sf::st_geometry(sh),function(g){
  a <- do.call(rbind,lapply(do.call(c,g),function(r) rbind(r,c(NA,NA))))
  a <- a[-nrow(a),,drop=FALSE]
  cbind((a[,1]-box[1])*scale_xy,(a[,2]-box[2])*scale_xy)
})
dir.create(file.path(root,"data"),showWarnings=FALSE)
write.csv(st,file.path(root,"data/figure_1_state_maps.csv"),row.names=FALSE)
write.csv(yr,file.path(root,"data/table_A6_annual.csv"),row.names=FALSE)
geo <- function(h){
  start(h,"Figure 1.  H-1B employment shares and unadjusted wage gaps by state",
        "Seven occupational groups, 2015–2024. Each state combines all ten years. Alaska and Hawaii appear as insets.")
  drawmap <- function(x0,title,values,edges,colors) {
    txt(x0+129,246,title,11,2,.5)
    bins <- findInterval(values,edges,rightmost.closed=TRUE)
    stopifnot(all(bins>=1 & bins<=length(colors)),length(edges)==length(colors)+1)
    for(i in seq_along(paths)){
      xy <- paths[[i]]
      polypath(x0+xy[,1],67+xy[,2],col=colors[bins[i]],border="white",lwd=.48,rule="evenodd")
    }
    dc <- which(st$EMPLOYER_STATE=="DC")
    center <- colMeans(paths[[dc]],na.rm=TRUE)+c(x0,67)
    segments(center[1],center[2],x0+240,154,col=ink,lwd=.65)
    points(center[1],center[2],pch=21,cex=.7,bg=colors[bins[dc]],col=ink,lwd=.6)
    txt(x0+242,153,"DC",8,2)
    x <- seq(x0+11,x0+247,length.out=length(edges))
    rect(head(x,-1),52,tail(x,-1),60,col=colors,border=NA)
    txt(x,45,paste0(edges,"%"),8.1,1,.5)
  }
  drawmap(12,"A.  H-1B share of employment",st$H_pct,c(0,.1,.2,.4,.6,1,2.5),
          c("#E2F2F0","#B6E1DC","#78C6C7","#399DAF","#1B678E","#11385F"))
  drawmap(290,"B.  H-1B wage gap relative to non-H-1B wages",st$gap_pct,seq(-35,0,5),
          c("#7A1E30","#A8373A","#C8583D","#E08050","#F1AA70","#F9CC9D","#FCE8CD"))
  notes(c("A divides H-1B employment by total employment in the seven groups. B shows 100 × (mean H-1B wage / mean non-H-1B wage – 1).",
          "Group means use employment weights. Gaps reflect differences in occupation and year mix and do not measure a causal effect."))
}
a6 <- function(h){
  start(h,"Table A6.  Annual employment in the seven occupational groups",
        "All 50 states and the District of Columbia, 2015–2024. Each year includes 357 state-occupation observations.")
  x <- c(127,231,337,434,517)
  row(225,"Year",x,c("H-1B","Non-H-1B","Total","H-1B share","Non-H-1B share"),10,2)
  line(214)
  y <- seq(201,48,length.out=10)
  txt(8,y,yr$Year,10.5)
  for(i in 1:5)txt(x[i],y,if(i<=3)n(yr[[i+1]]) else sprintf("%.2f%%",yr[[i+1]]),10.5,1,.5,if(i==4)blue else ink)
  notes(c("Each share divides the annual group count by annual employment in the seven occupations. Totals exclude other occupations.",
          "The full panel includes zero H-1B counts. Non-H-1B employment equals total employment less H-1B employment."))
}
