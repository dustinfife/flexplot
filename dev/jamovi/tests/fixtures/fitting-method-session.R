# Executed only in a fresh, installed-package Rscript session.
args=commandArgs(TRUE)
.libPaths(c(args[1],.libPaths()))
library(flexplot)
stopifnot(!"package:MASS" %in% search())
d=data.frame(x=seq(-2,2,length.out=80));d$y=1+2*d$x+sin(d$x)/10;d$y[1]=20
for(method in c("rlm","lm","loess","glm")) {
  p=flexplot(y~x,d,method=method,se=FALSE)
  b=ggplot2::ggplot_build(p)$data[[2]]
  fit=switch(method,rlm=MASS::rlm(y~x,d),lm=stats::lm(y~x,d),
    loess=stats::loess(y~x,d),glm=stats::glm(y~x,data=d))
  predicted=stats::predict(fit,newdata=data.frame(x=b$x),type="response")
  stopifnot(isTRUE(all.equal(b$y,unname(predicted),tolerance=1e-10)),!"package:MASS"%in%search())
}
# Ensure caller-local names and closures survive past the call that creates the plot.
make_plot=function() {
  marker=TRUE
  private_fitter=function(formula,data,...) {
    stopifnot(marker);stats::lm(formula,data=data)
  }
  flexplot(y~x,d,method="private_fitter",se=FALSE)
}
p=make_plot();b=ggplot2::ggplot_build(p)$data[[2]]
stopifnot(!exists("private_fitter",globalenv()),isTRUE(all.equal(b$y,unname(stats::predict(stats::lm(y~x,d),data.frame(x=b$x))),tolerance=1e-12)))
stopifnot(!"package:MASS"%in%search())
cat("PASS: fresh installed fitting methods; MASS never attached; local function preserved\n")
