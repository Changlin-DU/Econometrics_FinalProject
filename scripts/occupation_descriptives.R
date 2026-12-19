# Section 06B. Also runs independently from the project root.
occupation_summary <- local({
  d <- read.csv("final_dataset.csv")
  labels <- c("11"="Management, business & finance", "15"="Computer & math",
              "17"="Architecture & engineering", "19"="Life, physical & social sciences",
              "25"="Education, training & libraries", "29"="Healthcare practitioners & technical",
              "41"="Sales & related")
  stopifnot(nrow(d)==3570, setequal(d$PREFIX,names(labels)),
            setequal(d$EMPLOYER_STATE,c(state.abb,"DC")), setequal(d$Year,2015:2024),
            all(with(d,table(EMPLOYER_STATE,PREFIX,Year))==1),
            all(d$total_h1b_worker>=0), all(d$non_h1b_total_employee>0),
            all(d$total_h1b_worker+d$non_h1b_total_employee==d$total_oews_worker),
            all(is.finite(d$non_h1b_average_wage)))
  # Pool annual employment counts. A person may appear in several years.
  summarize <- function(z) {
    h <- z$total_h1b_worker
    n <- z$non_h1b_total_employee
    data.frame(cells=nrow(z), zero_h1b_cells=sum(h==0), main_cells=sum(h>0),
               h1b_sum=sum(h), non_h1b_sum=sum(n), total_sum=sum(h+n),
               h1b_pct_of_sample_h1b=100*sum(h)/sum(d$total_h1b_worker),
               h1b_pct_of_group_jobs=100*sum(h)/sum(h+n),
               non_h1b_mean_wage_usd=weighted.mean(z$non_h1b_average_wage,n))
  }
  a <- do.call(rbind,lapply(split(d,d$PREFIX),summarize))
  a <- data.frame(PREFIX=as.integer(rownames(a)),occupation=unname(labels[rownames(a)]),a,
                  row.names=NULL)
  stopifnot(all(a$cells==510),sum(a$main_cells)==3504,sum(a$zero_h1b_cells)==66,
            sum(a$h1b_sum)==sum(d$total_h1b_worker),
            abs(sum(a$h1b_pct_of_sample_h1b)-100)<1e-9)
  dir.create("output/tables",recursive=TRUE,showWarnings=FALSE)
  dir.create("output/figures",recursive=TRUE,showWarnings=FALSE)
  write.csv(a,"output/tables/occupation_descriptives.csv",row.names=FALSE)

  ink <- "#172535"; blue <- "#145594"; gray <- "#526173"
  txt <- function(x,y,v,size=1,face=1,left=0,col=ink)
    text(x,y,v,adj=c(left,.5),cex=size,font=face,col=col)
  pct <- function(v) sprintf("%.2f%%",v)
  num <- function(v) format(round(v),big.mark=",",trim=TRUE,scientific=FALSE)
  draw <- function(chart,ext) {
    path <- paste0(if(chart) "output/figures/h1b_occupation_distribution" else
                     "output/tables/occupation_descriptives",ext)
    if(ext==".pdf") pdf(path,width=13.333,height=7.5,useDingbats=FALSE)
    else png(path,width=2400,height=1350,res=180)
    on.exit(dev.off())
    par(mar=rep(0,4),family="serif",xaxs="i",yaxs="i")
    plot.new()
    plot.window(c(0,100),c(0,100))
    if(chart) {
      b <- a[order(-a$h1b_sum),]
      txt(4,93,"H-1B employment by occupation, 2015-2024",1.75,2)
      txt(4,86,"Share of H-1B employment across the seven occupations in the sample",1.14,col=gray)
      y <- seq(76,22,by=-9)
      x <- function(v) 34+v*.70
      for(k in seq(0,80,20)) {
        segments(x(k),17,x(k),80,col="#DCE3EA")
        txt(x(k),13,paste0(k,"%"),.94,1,.5,gray)
      }
      end <- x(b$h1b_pct_of_sample_h1b)
      rect(x(0),y-2.35,end,y+2.35,col=ifelse(b$PREFIX==15,blue,"#6689A8"),border=NA)
      txt(4,y,b$PREFIX,1,1,0,gray)
      txt(7,y,b$occupation,1.04)
      txt(end+.8,y,pct(b$h1b_pct_of_sample_h1b),1.04,2)
      txt(4,5,"Counts are summed over ten years and may include the same worker in multiple years. All 50 states and DC are included.",.96,3,0,gray)
    } else {
      txt(4,93,"Table 2B.  Employment and wages by occupation, 2015-2024",1.58,2)
      b <- rbind(a,data.frame(PREFIX=NA,occupation="All seven occupations",summarize(d)))
      y <- c(seq(70,31,by=-6.5),23)
      segments(4,c(86,74,27,19),96,c(86,74,27,19),lwd=c(2,1,1,2),col=ink)
      txt(4,80,"SOC",.94,2)
      txt(8,80,"Occupation",1,2)
      txt(4,y[1:7],a$PREFIX,.97,1,0,gray)
      txt(8,y,b$occupation,.99,c(rep(1,7),2))
      column <- function(x,title,v,color=ink) {
        txt(x,80,title,.94,2,1,color)
        txt(x,y,v,1.02,c(rep(1,7),2),1,color)
      }
      column(44,"H-1B\njobs",num(b$h1b_sum))
      column(56,"Non-H-1B\njobs",num(b$non_h1b_sum))
      column(66,"Share of all\nsample H-1B",pct(b$h1b_pct_of_sample_h1b),blue)
      column(76,"H-1B share\nwithin group",pct(b$h1b_pct_of_group_jobs))
      column(88,"Non-H-1B\nmean wage",paste0("$",num(b$non_h1b_mean_wage_usd)))
      column(96,"Zero H-1B\ncells",b$zero_h1b_cells)
      txt(4,14,"Each occupation has 510 observations (51 jurisdictions over 10 years). Job counts sum annual employment and can include repeat workers.",.91,3,0,gray)
      txt(4,9,"The first share divides by H-1B employment in all seven groups. The second divides by total employment in the same group.",.91,3,0,gray)
      txt(4,4,"Mean wages use non-H-1B employment weights and nominal dollars. Zero cells count state-occupation-years with no recorded H-1B employment.",.91,3,0,gray)
    }
  }
  for(ext in c(".pdf",".png")) for(chart in c(FALSE,TRUE)) draw(chart,ext)
  a
})
print(occupation_summary,row.names=FALSE,digits=7)
