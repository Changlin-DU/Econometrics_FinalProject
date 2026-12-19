# Section 08B. Run independently from the project root after section 08.
economic_results <- local({
  r <- subset(read.csv("output/tables/ols_fe_comparison.csv"), Model == "C")
  outcomes <- c("Non-H-1B employment", "Non-H-1B average wage")
  stopifnot(nrow(r) == 2, setequal(r$Outcome, outcomes),
            all(r$N == 3504), all(r$Clusters == 51), all(r$Cluster_SE > 0))
  r <- r[match(outcomes, r$Outcome), ]
  # Verify the saved state-clustered intervals and two-sided tests.
  df <- r$Clusters - 1
  margin <- qt(.975, df) * r$Cluster_SE
  stopifnot(all(abs(r$CI_low - (r$Estimate - margin)) < 1e-10),
            all(abs(r$CI_high - (r$Estimate + margin)) < 1e-10),
            all(abs(r$p_value - 2 * pt(-abs(r$Estimate / r$Cluster_SE), df)) < 1e-10))

  # The exact log-log transformation is increasing in beta for a 10% rise.
  # Apply it to both limits, not to the standard error.
  pct <- function(beta) 100 * expm1(log1p(.10) * beta)
  out <- data.frame(r[c("Model","Outcome","N","Clusters")], H1B_change_pct = 10,
                    elasticity = r$Estimate, elasticity_SE = r$Cluster_SE,
                    elasticity_low95 = r$CI_low, elasticity_high95 = r$CI_high,
                    change_pct = pct(r$Estimate), low95_pct = pct(r$CI_low),
                    high95_pct = pct(r$CI_high), p_value = r$p_value, row.names = NULL)
  stopifnot(all(out$low95_pct < out$change_pct & out$change_pct < out$high95_pct))
  write.csv(out, "output/tables/economic_significance.csv", row.names = FALSE)

  # Plot and numeric table share the same full-precision source.
  dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
  draw <- function(ext) {
    path <- paste0("output/figures/economic_significance", ext)
    if (ext == ".pdf") pdf(path, width = 13, height = 5.6, useDingbats = FALSE)
    else png(path, width = 2600, height = 1120, res = 200)
    on.exit(dev.off())
    par(mar = rep(0,4), family = "serif", xaxs = "i", yaxs = "i")
    plot.new()
    plot.window(c(0,100), c(0,100))
    ink <- "#172535"; muted <- "#526173"; blue <- "#145594"
    label <- function(x,y,s,size=1,face=1,adj=0,col=ink)
      text(x,y,s,cex=size,font=face,adj=c(adj,.5),col=col)
    label(3,91,"Estimated changes associated with 10% higher H-1B employment",1.62,2)
    label(3,81,"Model C   |   State-occupation markets, 2015-2024   |   3,504 observations",1.08,col=muted)
    segments(3,c(74,63,20),97,c(74,63,20),col=ink,lwd=c(1.6,.8,1.6))
    label(3,68.5,"Non-H-1B outcome",1.05,2)
    label(c(43,69,86),68.5,c("Estimated change (%)","Estimate","95% confidence interval"),1.04,2,.5)
    ticks <- pretty(range(0,out$low95_pct,out$high95_pct), n=5)
    xpos <- function(v) 24 + 38 * (v-min(ticks))/diff(range(ticks))
    segments(xpos(ticks),32,xpos(ticks),61,col=ifelse(ticks==0,muted,"#DCE3EA"),
             lty=ifelse(ticks==0,2,1))
    label(xpos(ticks),26,format(ticks,trim=TRUE),.94,1,.5,muted)
    y <- c(54,39)
    label(3,y,c("Employment","Average wage"),1.16)
    segments(xpos(out$low95_pct),y,xpos(out$high95_pct),y,col=blue,lwd=2.3)
    for (v in list(out$low95_pct,out$high95_pct))
      segments(xpos(v),y-1.6,xpos(v),y+1.6,col=blue,lwd=1.7)
    points(xpos(out$change_pct),y,pch=21,bg=blue,col="white",cex=1.6)
    label(69,y,sprintf("%.4f%%",out$change_pct),1.09,2,.5,blue)
    label(86,y,sprintf("[%+.4f%%, %+.4f%%]",out$low95_pct,out$high95_pct),1.06,1,.5)
    label(3,13,"Dots show conditional associations. Lines show 95% confidence intervals based on 51 state-level clusters, including DC.",.99,3,0,muted)
    label(3,6,"The model includes state-by-occupation, state-by-year and occupation-by-year fixed effects. The sample excludes zero H-1B counts.",.97,3,0,muted)
  }
  for (ext in c(".pdf",".png")) draw(ext)
  out
})
print(economic_results[c("Outcome","change_pct","low95_pct","high95_pct","p_value")],
      row.names = FALSE, digits = 7)
