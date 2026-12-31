# Bloc F — plans, sélection, synthèse, censure et estimation bayésienne.
NOMS_F<-c(MC36="Pré-post : changement ou ANCOVA",MC37="Inférence après sélection",MC38="Méta-analyse et hétérogénéité",MC39="Survie et censure",MC40="Estimation bayésienne et a priori")
IDS_F<-names(NOMS_F);B_F<-c(200L,500L,1000L)
PROD_B_F<-setNames(c(20000L,20000L,20000L,5000L,20000L),IDS_F)
N_F<-list(MC36=c(20,50,200),MC37=c(30,100,300),MC38=c(5,15,40),MC39=c(30,100,300),MC40=c(10,50,200))
F_PARAMS<-list(MC36=list(rho=c(0,.5,.9),delta=c(0,.3)),
 MC37=list(m=c(5,20,100),delta=c(0,.2)),
 MC38=list(tau=c(0,.2,.5),mu=c(0,.3)),
 MC39=list(censure=c(0,.25,1),horizon=c(1,2)),
 MC40=list(theta=c(0,.5,1),prior=c(.2,1,5)))
METHODES_F<-list(MC36=c("Score final","Score de changement","ANCOVA"),
 MC37=c("Découverte naïve","Découverte Bonferroni","Réplication indépendante"),
 MC38=c("Effet commun","Effets aléatoires DL","DL + Hartung–Knapp modifié","Hétérogénéité connue (oracle)"),
 MC39=c("Censures traitées comme événements","Kaplan–Meier"),
 MC40=c("IC z classique","Intervalle crédible bayésien"))
plan_f<-function(id,n,...){
 choix(id,IDS_F,"expérience");choix(n,N_F[[id]],"effectif")
 a<-list(...);spec<-F_PARAMS[[id]];stopifnot(identical(names(a),names(spec)))
 for(k in names(spec))choix(a[[k]],spec[[k]],k)
 c(list(id=id,n=as.integer(n)),a)
}
revalider_f<-function(p)do.call(plan_f,p)
plans_f<-function(id){
 choix(id,IDS_F,"expérience")
 g<-do.call(expand.grid,c(list(n=N_F[[id]]),F_PARAMS[[id]],list(stringsAsFactors=FALSE)))
 lapply(seq_len(nrow(g)),function(i)do.call(plan_f,c(list(id=id),as.list(g[i,,drop=FALSE]))))
}
f_mes<-function(est,lo,hi,tau2=NA_real_)data.frame(estimation=est,IC_inf=lo,IC_sup=hi,tau2=tau2)
f_ci<-function(est,se,q,tau2=NA_real_)f_mes(est,est-q*se,est+q*se,tau2)
# MC36 : randomisation 1:1, X prétraitement, pentes communes ; Y=delta G+rho X+epsilon.
f36_fit<-function(X0,X1,Y0,Y1){
 n<-nrow(X0);dy<-colMeans(Y1)-colMeans(Y0);dx<-colMeans(X1)-colMeans(X0)
 f<-d_diff(Y0,Y1);g<-d_diff(Y0-X0,Y1-X1)
 x0<-b_center(X0);x1<-b_center(X1);y0<-b_center(Y0);y1<-b_center(Y1)
 xx<-colSums(x0^2+x1^2);b<-colSums(x0*y0+x1*y1)/xx
 e0<-y0-sweep(x0,2,b,"*");e1<-y1-sweep(x1,2,b,"*")
 s2<-colSums(e0^2+e1^2)/(2*n-3)
 list(f_ci(f$e,f$se,qt(.975,f$df)),f_ci(g$e,g$se,qt(.975,g$df)),
  f_ci(dy-b*dx,sqrt(s2*(2/n+dx^2/xx)),qt(.975,2*n-3)))
}
f36<-function(p,B){
 n<-p$n;X0<-c_mat(n,B);X1<-c_mat(n,B);s<-sqrt(1-p$rho^2)
 Y0<-p$rho*X0+s*c_mat(n,B);Y1<-p$delta+p$rho*X1+s*c_mat(n,B)
 f36_fit(X0,X1,Y0,Y1)
}
# MC37 : m effets indépendants tous égaux à delta ; sélection par max |Z|, sigma connu 1.
# Réplication de la seule variable retenue, de taille n indépendante.
f37_fit<-function(z,replication,n){
 m<-nrow(z);B<-ncol(z);ix<-max.col(t(abs(z)),ties.method="first")
 est<-z[cbind(ix,seq_len(B))]/sqrt(n)
 list(f_ci(est,1/sqrt(n),qnorm(.975)),f_ci(est,1/sqrt(n),qnorm(1-.05/(2*m))),
  f_ci(replication/sqrt(n),1/sqrt(n),qnorm(.975)))
}
f37<-function(p,B)f37_fit(matrix(rnorm(p$m*B,mean=p$delta*sqrt(p$n)),p$m,B),rnorm(B,mean=p$delta*sqrt(p$n)),p$n)
# MC38 : synthèse normale, variances intra-étude connues et inégales.
f38_variances<-function(k)seq(.15,.35,length.out=k)^2
f38_fit<-function(Y,v,tau){
 k<-nrow(Y);w<-1/v;sw<-sum(w);mu<-colSums(Y*w)/sw
 Q<-colSums(sweep(Y,2,mu)^2*w);C<-sw-sum(w^2)/sw
 tau2<-pmax(0,(Q-k+1)/C);wr<-1/outer(v,tau2,"+");swr<-colSums(wr)
 mr<-colSums(wr*Y)/swr;qr<-colSums(wr*sweep(Y,2,mr)^2)/(k-1)
 wo<-1/(v+tau^2);mo<-colSums(Y*wo)/sum(wo)
 list(f_ci(mu,rep(1/sqrt(sw),ncol(Y)),qnorm(.975),0),
  f_ci(mr,1/sqrt(swr),qnorm(.975),tau2),
  f_ci(mr,sqrt(pmax(1,qr)/swr),qt(.975,k-1),tau2),
  f_ci(mo,rep(1/sqrt(sum(wo)),ncol(Y)),qnorm(.975),tau^2))
}
f38<-function(p,B){v<-f38_variances(p$n);Y<-p$mu+sqrt(v+p$tau^2)*c_mat(p$n,B);f38_fit(Y,v,p$tau)}
# MC39 : temps continus simulés ; égalités numériques possibles. Censure indépendante.
# Les événements au même temps sont groupés ; les censures au même temps restent
# dans l'ensemble à risque jusqu'après les événements (produit-limite standard).
# Pas d'estimation extrapolée au-delà du dernier suivi si survie positive ; IC log-log non défini aux bornes.
f39_km<-function(time,event,horizon){
 n<-length(time);o<-order(time);tt<-time[o];ev<-event[o]
 if(!anyDuplicated(tt)){
  u<-tt;risk<-n:1L;d<-as.integer(ev)
 }else{
  runs<-rle(tt);u<-runs$values;len<-runs$lengths
  risk<-n-c(0L,head(cumsum(len),-1L))
  grp<-rep(seq_along(u),times=len)
  d<-tabulate(grp[ev],nbins=length(u))
 }
 sel<-d>0&u<=horizon
 if(any(d[sel]==risk[sel]))return(c(0,NA_real_,NA_real_))
 S<-prod(1-d[sel]/risk[sel])
 if(max(tt)<horizon)return(rep(NA_real_,3))
 if(S>=1||S<=0)return(c(S,NA_real_,NA_real_))
 g<-sum(d[sel]/(risk[sel]*(risk[sel]-d[sel])))
 h<-qnorm(.975)*sqrt(g)/abs(log(S));a<-log(-log(S))
 c(S,exp(-exp(a+h)),exp(-exp(a-h)))
}
f39<-function(p,B){
 n<-p$n;T<-matrix(rexp(n*B,.5),n,B)
 C<-if(p$censure==0)matrix(Inf,n,B)else matrix(rexp(n*B,p$censure),n,B)
 time<-pmin(T,C);event<-T<=C
 d<-d30_counts(colSums(time>p$horizon),n)[[2]]
 naive<-f_mes(d$estimation,d$IC_inf,d$IC_sup)
 a<-vapply(seq_len(B),function(i)f39_km(time[,i],event[,i],p$horizon),numeric(3))
 list(naive,f_mes(a[1,],a[2,],a[3,]))
}
# MC40 : Xbar ~ N(theta,1/n), prior N(0,prior^2), variance population connue.
f40_fit<-function(x,n,prior){
 v<-1/(n+1/prior^2);w<-n*v
 list(f_ci(x,rep(1/sqrt(n),length(x)),qnorm(.975)),f_ci(w*x,rep(sqrt(v),length(x)),qnorm(.975)))
}
f40<-function(p,B)f40_fit(rnorm(B,p$theta,1/sqrt(p$n)),p$n,p$prior)
f_rejet_t<-function(nc,df)pt(-qt(.975,df),df,ncp=nc)+pt(qt(.975,df),df,ncp=nc,lower.tail=FALSE)
f_rejet_z<-function(mu,se,crit=qnorm(.975))pnorm(-crit-mu/se)+pnorm(crit-mu/se,lower.tail=FALSE)
theorie_f<-function(p){
 k<-length(METHODES_F[[p$id]])
 cible<-switch(p$id,MC36=p$delta,MC37=p$delta,MC38=p$mu,MC39=exp(-.5*p$horizon),MC40=p$theta)
 r<-data.frame(methode=METHODES_F[[p$id]],cible=rep(cible,k),cible_modele=rep(cible,k),
  moyenne_theorie=rep(cible,k),couverture_theorie=rep(NA_real_,k),rejet_theorie=rep(NA_real_,k))
 if(p$id=="MC36"){
  r$couverture_theorie[]<-.95;df<-2*p$n-2
  r$rejet_theorie[1:2]<-c(f_rejet_t(p$delta/sqrt(2/p$n),df),f_rejet_t(p$delta/sqrt(4*(1-p$rho)/p$n),df))
  if(p$delta==0)r$rejet_theorie[3]<-.05
 }
 if(p$id=="MC37"){
  r$couverture_theorie[3]<-.95;r$rejet_theorie[3]<-f_rejet_z(p$delta,1/sqrt(p$n))
  if(p$delta==0){
   r$couverture_theorie[1:2]<-c(.95^p$m,(1-.05/p$m)^p$m)
   r$rejet_theorie[1:2]<-1-r$couverture_theorie[1:2]
  }else r$moyenne_theorie[1:2]<-NA_real_
 }
 if(p$id=="MC38"){
  v<-f38_variances(p$n);w<-1/v;se<-sqrt(sum(w^2*(v+p$tau^2)))/sum(w);q<-qnorm(.975)/sqrt(sum(w))
  r$couverture_theorie[1]<-2*pnorm(q/se)-1;r$couverture_theorie[4]<-.95
  r$rejet_theorie[1]<-pnorm((-q-p$mu)/se)+pnorm((q-p$mu)/se,lower.tail=FALSE)
  r$rejet_theorie[4]<-f_rejet_z(p$mu,1/sqrt(sum(1/(v+p$tau^2))))
 }
 if(p$id=="MC39"){
  obs<-exp(-(.5+p$censure)*p$horizon);r$moyenne_theorie[1]<-obs;r$cible_modele[1]<-obs
  if(p$censure>0)r$moyenne_theorie[2]<-NA_real_
  counts<-0:p$n;a<-d30_counts(counts,p$n)[[2]]
  r$couverture_theorie[1]<-sum(dbinom(counts,p$n,obs)*(a$IC_inf<=cible&a$IC_sup>=cible))
 }
 if(p$id=="MC40"){
  v<-1/(p$n+1/p$prior^2);w<-p$n*v;mu<-w*p$theta;se<-w/sqrt(p$n);h<-qnorm(.975)*sqrt(v)
  r$moyenne_theorie[2]<-mu;r$couverture_theorie<-c(.95,pnorm((p$theta+h-mu)/se)-pnorm((p$theta-h-mu)/se))
 }
 for(k in c("couverture_theorie","rejet_theorie"))r[[k]]<-pmin(1,pmax(0,r[[k]]))
 r
}
bilan_f<-function(ms,ref,id){
 do.call(rbind,lapply(seq_along(ms),function(i){
  d<-ms[[i]];ok<-is.finite(d$estimation);x<-d$estimation[ok];n<-length(x);B<-nrow(d)
  ic<-ok&is.finite(d$IC_inf)&is.finite(d$IC_sup);ni<-sum(ic);t<-ref$cible[i]
  couv<-sum(d$IC_inf[ic]<=t&d$IC_sup[ic]>=t)
  data.frame(methode=names(ms)[i],cible=t,cible_modele=ref$cible_modele[i],
   moyenne=if(n)mean(x)else NA_real_,biais=if(n)mean(x)-t else NA_real_,RMSE=if(n)sqrt(mean((x-t)^2))else NA_real_,
   MCSE_moyenne=if(n>1)sd(x)/sqrt(n)else NA_real_,couverture=if(ni)couv/ni else NA_real_,
   couverture_toutes=couv/B,largeur_moyenne=if(ni)mean(d$IC_sup[ic]-d$IC_inf[ic])else NA_real_,
   taux_rejet=if(id%in%c("MC36","MC37","MC38")&&ni)mean(d$IC_inf[ic]>0|d$IC_sup[ic]<0)else NA_real_,
   tau2_moyenne=if(id=="MC38")mean(d$tau2[ok])else NA_real_,
   validite=n/B,validite_IC=ni/B,nb_valides=n,nb_invalides=B-n,nb_IC_valides=ni)
 }))
}
executer_f<-function(p,B,seed,production=FALSE,progress=NULL){
 p<-revalider_f(p);choix(B,if(isTRUE(production))PROD_B_F[[p$id]]else B_F,"répétitions")
 t0<-proc.time()[["elapsed"]];ref<-theorie_f(p);f<-switch(p$id,MC36=f36,MC37=f37,MC38=f38,MC39=f39,MC40=f40)
 a<-avec_graine(seed,function(){
  pas<-250L;tailles<-rep(pas,ceiling(B/pas));tailles[length(tailles)]<-B-sum(head(tailles,-1))
  z<-vector("list",length(tailles))
  for(i in seq_along(tailles)){z[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))}
  ms<-setNames(lapply(seq_along(METHODES_F[[p$id]]),function(j)do.call(rbind,lapply(z,`[[`,j))),METHODES_F[[p$id]])
  list(table=bilan_f(ms,ref,p$id),mesures=ms)
 })
 c(a,list(plan=p,B=B,seed=seed,ref=ref,secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_f<-function(a){
 p<-a$plan;meta<-data.frame(experience=p$id,repetitions=a$B,graine=a$seed,prediction=a$prediction)
 for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
 cbind(meta[rep(1,nrow(a$table)),,drop=FALSE],a$table,a$ref[,setdiff(names(a$ref),names(a$table)),drop=FALSE])
}
exporter_detail_f<-function(a)do.call(rbind,lapply(seq_along(a$mesures),function(i){
 d<-a$mesures[[i]];cbind(data.frame(experience=a$plan$id,graine=a$seed,repetition=seq_len(nrow(d)),methode=names(a$mesures)[i],cible=a$ref$cible[i],cible_modele=a$ref$cible_modele[i]),d)
}))
calibrer_f<-function(r){
 p<-r$moyenne_theorie
 ok<-is.na(p)|(is.finite(r$moyenne)&is.finite(r$MCSE_moyenne)&abs(r$moyenne-p)<=7*r$MCSE_moyenne+1e-12)
 prop<-function(x,p,n){
  i<-!is.na(p);out<-rep(TRUE,length(p))
  out[i]<-is.finite(x[i])&n[i]>0&x[i]*n[i]>=qbinom(1e-9,n[i],p[i])-1e-7&x[i]*n[i]<=qbinom(1-1e-9,n[i],p[i])+1e-7
  out
 }
 data.frame(moyenne=ok,couverture=prop(r$couverture,r$couverture_theorie,r$nb_IC_valides),rejet=prop(r$taux_rejet,r$rejet_theorie,r$nb_IC_valides))
}
