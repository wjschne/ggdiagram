# Many kinds of models, each drawn by ob_path_diagram() with no arguments
#
# Draws a picture of each and prints what check_diagram() finds, to see which
# kinds of models the defaults suit, or to compare two versions of ggdiagram.
# Needs ggdiagram (installed, or loaded with devtools::load_all()), lavaan, and
# lme4 (for one model).
#
# Rscript dev/model-gallery.R <folder> [width] [numbers, e.g., 5,7,11]
#
# Each model has its own seed, so the pictures are the same in every run.

if (!"package:ggdiagram" %in% search()) library(ggdiagram)
library(ggplot2)
library(lavaan)

HS <- HolzingerSwineford1939
PD <- PoliticalDemocracy

fac<-function(k,n) paste(vapply(seq_len(k),\(i) paste0("F",i," =~ ",paste0("0.",sample(5:8,n,TRUE),"*x",(i-1)*n+seq_len(n),collapse=" + ")),""),collapse="\n")
simfit<-function(pop,m=NULL,fun=sem,n=600,...){d<-simulateData(pop,sample.nobs=n,standardized=TRUE); fun(m%||%gsub("[-0-9.]+\\*","",pop),d,...)}
cfa3 <- "visual=~x1+x2+x3\ntextual=~x4+x5+x6\nspeed=~x7+x8+x9"
pd <- "ind60=~x1+x2+x3\ndem60=~y1+y2+y3+y4\ndem65=~y5+y6+y7+y8\ndem60~ind60\ndem65~ind60+dem60\n"
gr <- " i=~1*t1+1*t2+1*t3+1*t4\n s=~0*t1+1*t2+2*t3+3*t4\n"
models <- list(
"one factor, 4"=\() simfit(fac(1,4)),
"one factor, 10"=\() simfit(fac(1,10)),
"three factors"=\() cfa(cfa3,HS),
"three factors, syntax only"=\() cfa3,
"five factors"=\() simfit(paste0(fac(5,3),"\n",paste(combn(5,2,\(i) sprintf("F%d ~~ .3*F%d",i[1],i[2])),collapse="\n"))),
"cross-loadings, residual cov"=\() cfa("visual=~x1+x2+x3+x9\ntextual=~x4+x5+x6\nspeed=~x7+x8+x9\nx7~~x8\nx1~~x5",HS),
"bifactor"=\() cfa(paste0("g=~x1+x2+x3+x4+x5+x6+x7+x8+x9\n",cfa3),HS,orthogonal=TRUE,std.lv=TRUE),
"higher-order"=\() cfa(paste0(cfa3,"\ng=~visual+textual+speed"),HS),
"three-level hierarchy"=\() "a=~.7*x1+.8*x2+.6*x3\nb=~.7*x4+.8*x5+.6*x6\nc=~.7*x7+.8*x8+.6*x9\nd=~.7*x10+.8*x11+.6*x12\nV=~.7*a+.6*b\nP=~.8*c+.5*d\ng=~.8*V+.7*P",
"simple mediation"=\() simfit("m~.5*x\ny~.4*m+.2*x"),
"serial mediation"=\() simfit("m1~.5*x\nm2~.4*m1+.2*x\ny~.4*m2+.2*x+.2*m1"),
"parallel mediation"=\() simfit("m1~.5*x\nm2~.4*x\nm3~.3*x\ny~.3*m1+.3*m2+.2*m3+.2*x"),
"regression, 6 predictors"=\() simfit(paste0("y~",paste0(".2*x",1:6,collapse="+"),"\n",paste(combn(6,2,\(i) sprintf("x%d~~.2*x%d",i[1],i[2])),collapse="\n"))),
"two outcomes, 3 predictors"=\() simfit("y1~.3*x1+.3*x2+.2*x3\ny2~.2*x1+.3*x2+.3*x3\ny1~~.2*y2\nx1~~.3*x2\nx1~~.2*x3\nx2~~.3*x3"),
"four-step path model"=\() simfit("e~.4*a+.3*b\nf~.3*b+.3*c\ng~.4*e+.3*f\nh~.3*e+.4*g+.2*a\na~~.3*b\nb~~.3*c"),
"political democracy"=\() sem(paste0(pd,"y1~~y5\ny2~~y4+y6\ny3~~y7\ny4~~y8\ny6~~y8"),PD),
"latent mediation"=\() simfit("X=~.7*x1+.7*x2+.7*x3\nM=~.7*m1+.7*m2+.7*m3\nY=~.7*y1+.7*y2+.7*y3\nM~.5*X\nY~.4*M+.2*X"),
"MIMIC"=\() simfit("F=~.7*y1+.7*y2+.7*y3+.7*y4\nF~.3*x1+.3*x2+.2*x3"),
"latent and observed mixed"=\() simfit("X=~.7*x1+.7*x2+.7*x3\nY=~.7*y1+.7*y2+.7*y3\nm~.5*X+.2*age\nY~.4*m+.2*X+.1*age"),
"linear growth"=\() growth(gr,Demo.growth),
"growth, covariates"=\() growth(paste0(gr,"i~x1+x2\ns~x1+x2\nt1~c1\nt2~c2\nt3~c3\nt4~c4"),Demo.growth),
"quadratic growth"=\() growth(paste0(gr," q=~0*t1+1*t2+4*t3+9*t4\nt1~~a*t1\nt2~~a*t2\nt3~~a*t3\nt4~~a*t4\nq~~0*q\nq~~0*i\nq~~0*s"),Demo.growth),
"feedback loop"=\() "y1~.4*x1+.3*y2\ny2~.5*x2+.2*y1\nx1~~.3*x2\ny1~~.2*y2",
"moderation"=\() "y~.4*x+.3*w+.2*x:w",
"moderated mediation"=\() "m~.4*x+.3*w+.2*x:w\ny~.5*m+.2*x",
"cross-lagged, 3 waves"=\() simfit("a1~~.3*b1\na2+b2~.4*a1+.2*b1\na3+b3~.4*a2+.2*b2\na2~~.2*b2\na3~~.2*b3"),
"latent change score"=\() "y2~1*y1\nd=~1*y2\nd~.3*y1\nd~~d\ny1~~y1\ny2~~0*y2",
"two groups"=\() cfa(cfa3,HS,group="school"),
"MTMM"=\() paste("T1=~.6*a1+.6*b1+.6*c1\nT2=~.6*a2+.6*b2+.6*c2\nT3=~.6*a3+.6*b3+.6*c3\nMa=~.4*a1+.4*a2+.4*a3\nMb=~.4*b1+.4*b2+.4*b3\nMc=~.4*c1+.4*c2+.4*c3\nT1~~.3*T2\nT1~~.3*T3\nT2~~.3*T3"),
"long names"=\() simfit("Socioeconomic_Status=~.7*parental_education+.7*household_income+.7*occupational_prestige\nAchievement=~.7*reading_comprehension+.7*mathematics+.7*science_knowledge\nAchievement~.5*Socioeconomic_Status"),
"uneven indicators (2, 8)"=\() simfit("F=~.7*x1+.7*x2\nG=~.7*y1+.7*y2+.7*y3+.7*y4+.7*y5+.7*y6+.7*y7+.7*y8\nG~.5*F"),
"single indicator"=\() "X=~1*x\nY=~.7*y1+.7*y2+.7*y3\nY~.5*X\nx~~.2*x",
"with a mean structure"=\() cfa("visual=~x1+x2+x3\ntextual=~x4+x5+x6",HS,meanstructure=TRUE),
"two branches that meet"=\() "b~.5*a\nc~.5*a\nd~.4*b+.4*c\ne~.4*c\nf~.3*d+.3*e",
"unconnected parts"=\() "y1~.5*x1\ny2~.5*x2",
"multilevel (lme4)"=\() lme4::lmer(Reaction~Days+(Days|Subject),lme4::sleepstudy))

given <- commandArgs(TRUE)
folder <- if (length(given) > 0) given[1] else tempdir()
width <- if (length(given) > 1) as.numeric(given[2]) else 7
which_models <- if (length(given) > 2) {
  as.integer(strsplit(given[3], ",")[[1]])
} else {
  seq_along(models)
}
dir.create(folder, showWarnings = FALSE, recursive = TRUE)
for (i in which_models) {
  set.seed(i)
  found <- tryCatch(
    {
      p <- ggdiagram() + ob_path_diagram(suppressWarnings(models[[i]]()))
      file <- file.path(folder, sprintf("%02d.png", i))
      ggsave(file, p, width = width, height = width * 0.8, dpi = 100, bg = "white")
      n <- table(check_diagram(p, width, width * 0.8)$problem)
      if (length(n) == 0) "none" else paste(names(n), n, collapse = ", ")
    },
    error = \(e) paste("ERROR:", conditionMessage(e))
  )
  cat(sprintf("%2d. %s: %s\n", i, names(models)[i], found))
}
