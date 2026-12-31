# Bloc G — modèles complexes, causalité, généralisation. Aucun moteur antérieur modifié.
NOMS_G<-c(MC41="Multiniveaux et pentes aléatoires",MC42="Attrition longitudinale",MC43="Scores de propension",MC44="Variables instrumentales faibles",MC45="Validité externe des prédictions")
IDS_G<-names(NOMS_G);B_G<-c(100L,200L,500L)
PROD_B_G<-setNames(c(20000L,10000L,5000L,20000L,1000L),IDS_G)
N_G<-list(MC41=c(10,30,100),MC42=c(60,200,500),MC43=c(100,300,1000),MC44=c(100,300,1000),MC45=c(150,500,1000))
G_PARAMS<-list(MC41=list(k=c(10,40),tau=c(0,.4,.8),beta=c(0,.3)),
 MC42=list(mecanisme=c("MCAR","MAR","MNAR"),keep=c(.5,.8)),
 MC43=list(force=c(0,.8,2.5),hetero=c(0,.6)),
 MC44=list(pi=c(.05,.15,.5),beta=c(0,.5)),
 MC45=list(scenario=c("Stable","Prévalence","Pente","Covariables")))
METHODES_G<-list(MC41=c("MCO naïfs","Intercept aléatoire (pente commune)","Intercept et pente aléatoires"),
 MC42=c("Cas complets","Mixte GLS (covariance fixée)","Pondération selon histoire observée"),
 MC43=c("Différence brute","Régression ajustée","IPW (ATE)","Pondération de chevauchement (ATO)"),
 MC44=c("MCO","2SLS — Wald","Anderson–Rubin (ensemble)"),
 MC45=c("Validation interne A","Validation externe B","B après recalibration"))
plan_g<-function(id,n,...){
 choix(id,IDS_G,"expérience");choix(n,N_G[[id]],"effectif")
 a<-list(...);spec<-G_PARAMS[[id]];stopifnot(identical(names(a),names(spec)))
 for(k in names(spec))choix(a[[k]],spec[[k]],k)
 c(list(id=id,n=as.integer(n)),a)
}
plans_g<-function(id){
 choix(id,IDS_G,"expérience")
 g<-do.call(expand.grid,c(list(n=N_G[[id]]),G_PARAMS[[id]],list(stringsAsFactors=FALSE)))
 lapply(seq_len(nrow(g)),function(i)do.call(plan_g,c(list(id=id),as.list(g[i,,drop=FALSE]))))
}
g_mes<-function(est=NA_real_,lo=NA_real_,hi=NA_real_,cover=NA_real_,rejet=NA_real_,nonborne=NA_real_,
 ess=NA_real_,retention=NA_real_,tau2=NA_real_,auc=NA_real_,brier=NA_real_,cal_int=NA_real_,cal_slope=NA_real_){
 data.frame(estimation=est,IC_inf=lo,IC_sup=hi,cover=cover,rejet=rejet,nonborne=nonborne,
  ess=ess,retention=retention,tau2=tau2,auc=auc,brier=brier,cal_int=cal_int,cal_slope=cal_slope)
}
g_ci<-function(est,se,q=qnorm(.975),...)g_mes(est,est-q*se,est+q*se,...)
# MC41 : J grappes indépendantes, k observations, affectation équilibrée X=±1/2.
# Intercepts N(0,1), pentes N(beta,tau²), erreurs N(0,1).
# Statistiques suffisantes simulées exactement. Dans ce plan, toutes les pentes
# GLS coïncident. Intercept seul = modèle de travail à variance intra-groupe commune ;
# pente aléatoire = inférence t sur J pentes indépendantes, variance totale estimée.
g41_fit<-function(m,s,wss,k){
 J<-nrow(m);N<-J*k;bh<-colMeans(s);sc<-sweep(s,2,bh);mc<-b_center(m)
 sslope<-colSums(sc^2);ss<-wss+k/4*sslope
 se_ols<-sqrt((ss+k*colSums(mc^2))/(N-2)/(N/4))
 df_ri<-J*(k-1)-1;se_ri<-sqrt(ss/df_ri/(N/4))
 se_rs<-sqrt(sslope/(J-1)/J)
 # Moments pour la variance des pentes (variance résiduelle pure estimée séparément).
 tau2<-pmax(0,sslope/(J-1)-4*wss/(J*(k-2)*k))
 list(g_ci(bh,se_ols,qt(.975,N-2)),g_ci(bh,se_ri,qt(.975,df_ri)),g_ci(bh,se_rs,qt(.975,J-1),tau2=tau2))
}
g41<-function(p,B){
 J<-p$n;k<-p$k;m<-sqrt(1+1/k)*c_mat(J,B)
 s<-p$beta+sqrt(p$tau^2+4/k)*c_mat(J,B)
 g41_fit(m,s,rchisq(B,J*(k-2)),k)
}
# MC42 : premier temps X observé, deuxième Y potentiellement absent.
# Y=0.3+0.6X+sqrt(1-.6²)*epsilon, covariance connue (random intercept normal).
# Sélection probit calibrée, MAR dépend de X, MNAR de Y centré.
# GLS marginal normal à covariance fixée : muY=mean(Y-rho X | R)+rho*mean(X).
# IPW utilise la probabilité exacte conditionnelle à X même en MNAR (pas l'oracle Y).
# IC Wald par fonctions d'influence, avec dénominateurs estimés.
g42_fit<-function(x,y,r,pr,rho=.6){
 n<-length(x);nr<-sum(r);rate<-nr/n
 if(nr<3)return(rep(list(g_mes(retention=rate)),3))
 dy<-y-x;w<-ifelse(r,1/pmax(pr,1e-15),0);wr<-as.numeric(r)
 cc<-mean(dy[r]);res<-y-rho*x;rm<-mean(res[r]);gls<-rm+(rho-1)*mean(x)
 ip<-sum(w*dy)/sum(w)
 influence<-list(wr/rate*(dy-cc),
  wr/rate*(res-rm)+(rho-1)*(x-mean(x)),
  w/mean(w)*(dy-ip))
 ess<-sum(w)^2/sum(w^2)
 est<-c(cc,gls,ip)
 lapply(seq_len(3),function(i)g_ci(est[i],sd(influence[[i]])/sqrt(n),retention=rate,ess=if(i==3)ess else nr))
}
g42<-function(p,B){
 n<-p$n;rho<-.6;be<-if(p$mecanisme=="MCAR")0 else 1.2
 a<-qnorm(p$keep)*sqrt(1+be^2)
 out<-lapply(seq_len(B),function(i){
  x<-rnorm(n);y<-.3+rho*x+sqrt(1-rho^2)*rnorm(n)
  u<-if(p$mecanisme=="MNAR")y-.3 else x
  pr<-if(p$mecanisme=="MNAR")pnorm((a+be*rho*x)/sqrt(1+be^2*(1-rho^2)))else pnorm(a+be*x)
  r<-a+be*u+rnorm(n)>0
  g42_fit(x,y,r,pr,rho)
 })
 lapply(1:3,function(j)do.call(rbind,lapply(out,`[[`,j)))
}
# MC43 : X normal, e(X)=logit^{-1}(force*X), Y=.8X+A*(.3+hetero*(X²-1))+epsilon.
# ATE=.3 ; ATO diffère sous hétérogénéité, calculé par quadrature de population.
# Pondérations connues, ratio de Hájek + IC influence ; régression correcte.
g43_weight<-function(y,a,w1,w0){
 n<-length(y);if(sum(w1)<=0||sum(w0)<=0)return(g_mes())
 m1<-sum(w1*y)/sum(w1);m0<-sum(w0*y)/sum(w0);est<-m1-m0
 u<-w1/mean(w1)*(y-m1)-w0/mean(w0)*(y-m0)
 ess<-min(sum(w1)^2/sum(w1^2),sum(w0)^2/sum(w0^2))
 g_ci(est,sd(u)/sqrt(n),ess=ess)
}
g43_fit<-function(x,a,y,e){
 n<-length(x)
 naive<-g43_weight(y,a,a,1-a)
 D<-cbind(1,a,x,a*(x^2-1));reg<-tryCatch({
  fit<-lm.fit(D,y);if(fit$rank!=4L)stop("rang insuffisant")
  v<-solve(crossprod(D));s2<-sum(fit$residuals^2)/(n-4)
  g_ci(fit$coefficients[2],sqrt(s2*v[2,2]),qt(.975,n-4))
 },error=function(e)g_mes())
 ip<-g43_weight(y,a,a/pmax(e,1e-15),(1-a)/pmax(1-e,1e-15))
 ov<-g43_weight(y,a,a*(1-e),(1-a)*e)
 list(naive,reg,ip,ov)
}
g43<-function(p,B){
 out<-lapply(seq_len(B),function(i){
  x<-rnorm(p$n);e<-plogis(p$force*x);a<-rbinom(p$n,1,e)
  y<-.8*x+a*(.3+p$hetero*(x^2-1))+rnorm(p$n)
  g43_fit(x,a,y,e)
 })
 lapply(1:4,function(j)do.call(rbind,lapply(out,`[[`,j)))
}
g43_targets<-function(p){
 e<-function(x)plogis(p$force*x)
 w<-function(x)e(x)*(1-e(x))
 q<-integrate(function(x)dnorm(x)*w(x),-Inf,Inf,rel.tol=1e-9)$value
 q2<-integrate(function(x)dnorm(x)*w(x)*(x^2-1),-Inf,Inf,rel.tol=1e-9)$value
 a<-integrate(function(x)dnorm(x)*x*e(x),-Inf,Inf,rel.tol=1e-9)$value
 c(naive=.3+3.2*a,ATE=.3,ATO=.3+p$hetero*q2/q)
}
# MC44 : instrument Z exogène, X=pi Z+U+epsilonX, Y=beta X+U+epsilonY.
# AR inverse un test t exact au vrai beta (ensemble éventuellement non borné).
# IC Wald IV n'est qu'une approximation. Moyenne/RMSE IV non rapportées.
g44_fit<-function(X,Y,Z,beta){
 n<-nrow(X);df<-n-2;X<-b_center(X);Y<-b_center(Y);Z<-b_center(Z)
 xx<-colSums(X^2);yy<-colSums(Y^2);zz<-colSums(Z^2)
 xy<-colSums(X*Y);xz<-colSums(X*Z);yz<-colSums(Y*Z)
 b<-xy/xx;v<-pmax(0,yy-xy^2/xx)
 q<-qt(.975,df);ols<-g_ci(b,sqrt(v/df/xx),q)
 iv<-yz/xz;rss<-pmax(0,yy-2*iv*xy+iv^2*xx)
 ivd<-g_ci(iv,sqrt(rss/df*zz)/abs(xz),q)
 # Inversion: A z^2+B z+C <= 0. Classifier les ensembles non bornés,
 # conserver la couverture exacte par test direct, même si les bornes manquent.
 h<-q^2/df;A<-(1+h)*xz^2-h*zz*xx
 B<- -2*(1+h)*xz*yz+2*h*zz*xy
 C<-(1+h)*yz^2-h*zz*yy
 test<-function(t)(1+h)*(yz-t*xz)^2 <= h*zz*(yy-2*t*xy+t^2*xx)
 dis<-pmax(0,B^2-4*A*C);bounded<-A>0
 lo<-hi<-rep(NA_real_,length(A))
 lo[bounded]<-(-B[bounded]-sqrt(dis[bounded]))/(2*A[bounded])
 hi[bounded]<-(-B[bounded]+sqrt(dis[bounded]))/(2*A[bounded])
 ar<-g_mes(rep(NA_real_,length(A)),lo,hi,cover=as.numeric(test(beta)),rejet=as.numeric(!test(0)),nonborne=as.numeric(!bounded))
 list(ols,ivd,ar)
}
g44<-function(p,B){
 Z<-c_mat(p$n,B);U<-c_mat(p$n,B);X<-p$pi*Z+U+c_mat(p$n,B);Y<-p$beta*X+U+c_mat(p$n,B)
 g44_fit(X,Y,Z,p$beta)
}
# MC45 : entraînement A, calibration B, tests A et B indépendants.
# Régression logistique simple ; recalibration intercept+pente sans réutiliser le test.
g45_logit<-function(x,y){
 if(length(unique(y))<2L||length(unique(x))<2L)return(NULL)
 fit<-tryCatch(suppressWarnings(glm.fit(cbind(1,x),y,family=binomial())),error=function(e)NULL)
 if(is.null(fit)||!isTRUE(fit$converged)||isTRUE(fit$boundary)||fit$rank!=2L||any(!is.finite(fit$coefficients)))return(NULL)
 fit$coefficients
}
g45_auc<-function(score,y){
 n1<-sum(y==1);n0<-sum(y==0)
 if(n1==0||n0==0||any(!is.finite(score)))return(NA_real_)
 (sum(rank(score,ties.method="average")[y==1])-n1*(n1+1)/2)/(n1*n0)
}
g45_metrics<-function(score,y){
 if(any(!is.finite(score)))return(g_mes())
 cf<-g45_logit(score,y);if(is.null(cf))return(g_mes())
 g_mes(auc=g45_auc(score,y),brier=mean((plogis(score)-y)^2),cal_int=cf[1],cal_slope=cf[2])
}
g45_pop<-function(n,scenario){
 m<-if(scenario=="Covariables")1.25 else 0
 a<-if(scenario=="Prévalence").7 else -.5
 b<-if(scenario=="Pente").5 else 1.2
 x<-rnorm(n,m);list(x=x,y=rbinom(n,1,plogis(a+b*x)))
}
g45<-function(p,B){
 out<-lapply(seq_len(B),function(i){
  train<-g45_pop(p$n,"Stable");cf<-g45_logit(train$x,train$y)
  if(is.null(cf))return(rep(list(g_mes()),3))
  ta<-g45_pop(500,"Stable");cal<-g45_pop(200,p$scenario);tb<-g45_pop(500,p$scenario)
  score<-function(x)cf[1]+cf[2]*x
  z<-score(tb$x);rc<-g45_logit(score(cal$x),cal$y)
  list(g45_metrics(score(ta$x),ta$y),g45_metrics(z,tb$y),
   if(is.null(rc))g_mes()else g45_metrics(rc[1]+rc[2]*z,tb$y))
 })
 lapply(1:3,function(j)do.call(rbind,lapply(out,`[[`,j)))
}
theorie_g<-function(p){
 k<-length(METHODES_G[[p$id]])
 target<-switch(p$id,MC41=p$beta,MC42=.3,MC43=.3,MC44=p$beta,MC45=NA_real_)
 r<-data.frame(methode=METHODES_G[[p$id]],cible=rep(target,k),cible_modele=rep(target,k),
  moyenne_theorie=rep(NA_real_,k),couverture_theorie=rep(NA_real_,k),rejet_theorie=rep(NA_real_,k))
 if(p$id=="MC41"){
  r$moyenne_theorie[]<-target;r$couverture_theorie[3]<-.95
  if(p$tau==0)r$couverture_theorie[2]<-.95
  if(target==0)r$rejet_theorie[!is.na(r$couverture_theorie)]<-.05
 }
 if(p$id=="MC42"&&p$mecanisme=="MCAR")r$moyenne_theorie[]<-.3
 if(p$id=="MC43"){
  tg<-g43_targets(p);r$cible[4]<-tg["ATO"];r$cible_modele[1]<-tg["naive"];r$cible_modele[4]<-tg["ATO"]
  r$moyenne_theorie[1:2]<-c(tg["naive"],.3);r$couverture_theorie[2]<-.95
 }
 if(p$id=="MC44"){
  r$cible_modele[1]<-target+1/(p$pi^2+2);r$moyenne_theorie[1]<-r$cible_modele[1]
  r$couverture_theorie[3]<-.95;if(target==0)r$rejet_theorie[3]<-.05
 }
 r
}
bilan_g<-function(ms,ref,id){
 safe_mean<-function(x){x<-x[is.finite(x)];if(length(x))mean(x)else NA_real_}
 safe_med<-function(x){x<-x[is.finite(x)];if(length(x))median(x)else NA_real_}
 do.call(rbind,lapply(seq_along(ms),function(i){
  d<-ms[[i]];B<-nrow(d);tgt<-ref$cible[i]
  estok<-is.finite(d$estimation);x<-d$estimation[estok];nx<-length(x)
  bounded<-is.finite(d$IC_inf)&is.finite(d$IC_sup)
  cov<-ifelse(is.finite(d$cover),d$cover,ifelse(bounded&is.finite(tgt),as.numeric(d$IC_inf<=tgt&d$IC_sup>=tgt),NA_real_))
  rej<-ifelse(is.finite(d$rejet),d$rejet,ifelse(bounded,as.numeric(d$IC_inf>0|d$IC_sup<0),NA_real_))
  ni<-sum(is.finite(cov));valid<-estok
  if(id=="MC44"&&i==3L)valid<-is.finite(cov)
  if(id=="MC45")valid<-is.finite(d$auc)&is.finite(d$brier)&is.finite(d$cal_int)&is.finite(d$cal_slope)
  n<-sum(valid);moments<-nx>0&&!(id=="MC44"&&i==2L)
  data.frame(methode=names(ms)[i],cible=tgt,cible_modele=ref$cible_modele[i],
   moyenne=if(moments)mean(x)else NA_real_,biais=if(moments)mean(x)-tgt else NA_real_,
   RMSE=if(moments)sqrt(mean((x-tgt)^2))else NA_real_,MCSE_moyenne=if(moments&&nx>1)sd(x)/sqrt(nx)else NA_real_,
   mediane=safe_med(x),erreur_abs_mediane=safe_med(abs(x-tgt)),
   couverture=safe_mean(cov),couverture_toutes=if(id=="MC45")NA_real_ else sum(cov,na.rm=TRUE)/B,
   largeur_moyenne=safe_mean(d$IC_sup[bounded]-d$IC_inf[bounded]),taux_rejet=safe_mean(rej),
   nonborne=safe_mean(d$nonborne),ess=safe_mean(d$ess),retention=safe_mean(d$retention),tau2_moyenne=safe_mean(d$tau2),
   auc=safe_mean(d$auc[valid]),brier=safe_mean(d$brier[valid]),cal_int=safe_mean(d$cal_int[valid]),cal_slope=safe_mean(d$cal_slope[valid]),
   validite=n/B,validite_IC=if(id=="MC45")NA_real_ else ni/B,nb_valides=n,nb_invalides=B-n,nb_IC_valides=ni)
 }))
}
executer_g<-function(p,B,seed,production=FALSE,progress=NULL){
 p<-do.call(plan_g,p);choix(B,if(isTRUE(production))PROD_B_G[[p$id]]else B_G,"répétitions")
 t0<-proc.time()[["elapsed"]];ref<-theorie_g(p)
 f<-switch(p$id,MC41=g41,MC42=g42,MC43=g43,MC44=g44,MC45=g45)
 a<-avec_graine(seed,function(){
  pas<-100L;tailles<-rep(pas,ceiling(B/pas));tailles[length(tailles)]<-B-sum(head(tailles,-1))
  z<-vector("list",length(tailles))
  for(i in seq_along(tailles)){z[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))}
  ms<-setNames(lapply(seq_along(METHODES_G[[p$id]]),function(j)do.call(rbind,lapply(z,`[[`,j))),METHODES_G[[p$id]])
  list(table=bilan_g(ms,ref,p$id),mesures=ms)
 })
 c(a,list(plan=p,B=B,seed=seed,ref=ref,secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_g<-function(a){
 p<-a$plan;meta<-data.frame(experience=p$id,repetitions=a$B,graine=a$seed,prediction=a$prediction)
 for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
 cbind(meta[rep(1,nrow(a$table)),,drop=FALSE],a$table,a$ref[,setdiff(names(a$ref),names(a$table)),drop=FALSE])
}
exporter_detail_g<-function(a)do.call(rbind,lapply(seq_along(a$mesures),function(i){
 d<-a$mesures[[i]];cbind(data.frame(experience=a$plan$id,graine=a$seed,repetition=seq_len(nrow(d)),methode=names(a$mesures)[i],cible=a$ref$cible[i],cible_modele=a$ref$cible_modele[i]),d)
}))
calibrer_g<-function(r){
 z<-calibrer_f(r)
 coh<-r$nb_valides+r$nb_invalides==r$repetitions & r$nb_IC_valides<=r$repetitions
 for(k in c("couverture","couverture_toutes","taux_rejet","nonborne","validite","validite_IC","auc","brier","retention")){
  v<-r[[k]];coh<-coh&(is.na(v)|(is.finite(v)&v>=0&v<=1+1e-12))
 }
 z$coherence<-coh;z
}
