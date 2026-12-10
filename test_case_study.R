# app.R icindeki "# UI" oncesi yardimci fonksiyonlar
src <- readLines("app.R", encoding = "UTF-8"); eval(parse(text = src[1:(grep("^# UI", src)[1] - 2)]))
uz <- list(A=c(20,30,20,25,20),B=c(20,20,15,20,23),C=c(15,15,17,20,19),D=c(6,5,5,9,3),
 "A,B"=c(50,60,50,60,70),"A,C"=c(40,60,48,50,45),"A,D"=c(45,40,30,35,50),"B,C"=c(50,50,40,55,65),
 "B,D"=c(26,25,22,30,55),"C,D"=c(25,25,25,32,30),"A,B,C"=c(90,85,90,85,75),"A,B,D"=c(60,78,75,80,60),
 "B,C,D"=c(50,70,50,60,65),"A,C,D"=c(55,80,72,75,85),"A,B,C,D"=c(98,95,95,100,95))
med <- sapply(uz, median); stopifnot(all(med[names(case_study_values)]==case_study_values))
run <- function(p,type,rho=.25,kappa=.4){
 fz <- lapply(as.list(med), fuzzify, ext=p, type=type, rho=rho, kappa=kappa)
 sapply(LETTERS[1:4], function(i){ Tv<-calculate_fuzzy_shapley(i,LETTERS[1:4],fz)
   a<-find_critical_alpha(fz[[i]],Tv,type)$alpha; if(is.na(a)) NA else round(a,3)})}
cat("Triangular (Tablo 4)\n"); for(p in c(.1,.2,.3,.4,.5)) print(run(p,"triangular"))
for(p in c(.1,.3,.5)){ cat("\n--",p,"\n")
 print(rbind(tr10=run(p,"trapezoidal",.10),tr25=run(p,"trapezoidal",.25),
   g2=run(p,"gaussian",kappa=.2),g3=run(p,"gaussian",kappa=.3),g4=run(p,"gaussian",kappa=.4)))}
fz <- lapply(as.list(med), fuzzify, ext=.5, type="triangular")
for(i in LETTERS[1:4]) print(round(lr_to_params(calculate_fuzzy_shapley(i,LETTERS[1:4],fz),"triangular"),2))
