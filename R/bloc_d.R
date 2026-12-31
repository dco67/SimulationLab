# Bloc D : paramètres, plans et procédures. R de base.
NOMS_D<-c(MC26="Équivalence et non-significativité",MC27="Données appariées",
 MC28="Moyennes et probabilité de supériorité",MC29="Intervalles de confiance et de prédiction",
 MC30="Intervalles de confiance d’une proportion")
IDS_D<-names(NOMS_D); B_D<-c(200L,500L,1000L)
PROD_B_D<-setNames(c(20000L,20000L,5000L,20000L,20000L),IDS_D)
N_D<-list(MC26=c(30,100,400),MC27=c(20,50,200),MC28=c(20,50,200),MC29=c(20,50,200),MC30=c(20,50,200))
METHODES_D<-list(MC26=c("Non-significativité (t bilatéral)","Équivalence (TOST)"),
 MC27=c("t apparié","t indépendant (appariement ignoré)"),
 MC28=c("Différence de moyennes (Welch)","Probabilité de supériorité (placements)"),
 MC29=c("IC de la moyenne","Intervalle de prédiction"),
 MC30=c("Wald","Wilson","Clopper–Pearson"))
D_PARAMS<-list(MC26=list(delta=c(0,.3,.6),marge=c(.3,.5)),MC27=list(rho=c(-.5,0,.5,.9),delta=c(0,.3)),
 MC28=list(forme=c("Normale","Exponentielle"),delta=c(0,.3,.6)),MC29=list(x0=c(0,2)),MC30=list(p=c(.02,.1,.5)))
plan_d<-function(id,n,...){
 choix(id,IDS_D,"expérience");choix(n,N_D[[id]],"effectif")
 a<-list(...); spec<-D_PARAMS[[id]];stopifnot(identical(names(a),names(spec)))
 for(k in names(spec))choix(a[[k]],spec[[k]],k)
 c(list(id=id,n=as.integer(n)),a)
}
revalider_d<-function(p)do.call(plan_d,p)
plans_d<-function(id){
 choix(id,IDS_D,"expérience")
 g<-do.call(expand.grid,c(list(n=N_D[[id]]),D_PARAMS[[id]],list(stringsAsFactors=FALSE)))
 lapply(seq_len(nrow(g)),function(i)do.call(plan_d,c(list(id=id),as.list(g[i,,drop=FALSE]))))
}
d_mes<-function(est,lo,hi,decision=NA, future=NA_real_){
 data.frame(estimation=est,IC_inf=lo,IC_sup=hi,decision=decision,futur=future)
}
d_v<-function(x)colSums(b_center(x)^2)/(nrow(x)-1)
d_diff<-function(X,Y,paired=FALSE){
 n<-nrow(X);e<-colMeans(Y-X);vx<-d_v(X);vy<-d_v(Y)
 if(paired){se<-sqrt(d_v(Y-X)/n);df<-n-1L}
 else {se<-sqrt((vx+vy)/n);df<-2L*n-2L}
 list(e=e,se=se,df=df)
}
d_ci<-function(f,level=.95,decision=NA,future=NA_real_){
 h<-qt((1+level)/2,f$df)*f$se
 d_mes(f$e,f$e-h,f$e+h,decision,future)
}
d26<-function(p,B){
 # Normale, deux groupes indépendants de même variance 1 ; statistique t poolée.
 n<-p$n;f<-d_diff(c_mat(n,B),p$delta+c_mat(n,B))
 a<-d_ci(f,.95);b<-d_ci(f,.90)
 a$decision<-a$IC_inf<=0&a$IC_sup>=0
 b$decision<-b$IC_inf> -p$marge&b$IC_sup<p$marge
 list(a,b)
}
d27<-function(p,B){
 X<-c_mat(p$n,B);Y<-p$delta+p$rho*X+sqrt(1-p$rho^2)*c_mat(p$n,B)
 lapply(list(d_diff(X,Y,TRUE),d_diff(X,Y,FALSE)),function(f){
  d<-d_ci(f);d$decision<-d$IC_inf>0|d$IC_sup<0;d
 })
}
d28_fit<-function(x,y){
 n<-length(x);m<-length(y)
 # Placements : P(Y>X) avec demi-poids pour les ex aequo.
 r<-rank(c(x,y));px<-1-(r[seq_len(n)]-rank(x))/m
 py<-(r[n+seq_len(m)]-rank(y))/n
 vx<-var(x)/n;vy<-var(y)/m;v<-vx+vy
 f<-list(e=mean(y)-mean(x),se=sqrt(v),df=v^2/(vx^2/(n-1)+vy^2/(m-1)))
 a<-d_ci(f)
 ax<-var(px)/n;ay<-var(py)/m;vv<-ax+ay
 if(vv>0){
  h<-qt(.975,vv^2/(ax^2/(n-1)+ay^2/(m-1)))*sqrt(vv)
  b<-d_mes(mean(py),max(0,mean(py)-h),min(1,mean(py)+h))
 }else b<-d_mes(mean(py),NA_real_,NA_real_)
 list(a,b)
}
d28<-function(p,B){
 X<-c_mat(p$n,B)
 Y<-p$delta+if(p$forme=="Normale")c_mat(p$n,B)else matrix(rexp(p$n*B)-1,p$n,B)
 zz<-lapply(seq_len(B),function(i)d28_fit(X[,i],Y[,i]))
 lapply(1:2,function(j)do.call(rbind,lapply(zz,`[[`,j)))
}
d29_fit<-function(X,Y,x0,futur){
 n<-nrow(X);x<-b_center(X);y<-b_center(Y);xx<-colSums(x*x);b<-colSums(x*y)/xx
 e<-colMeans(Y)+b*(x0-colMeans(X));s<-sqrt(colSums((y-sweep(x,2,b,"*"))^2)/(n-2))
 h<-1/n+(x0-colMeans(X))^2/xx;q<-qt(.975,n-2)
 list(d_mes(e,e-q*s*sqrt(h),e+q*s*sqrt(h),future=futur),
  d_mes(e,e-q*s*sqrt(1+h),e+q*s*sqrt(1+h),future=futur))
}
d29<-function(p,B){
 X<-c_mat(p$n,B);Y<-.5*X+c_mat(p$n,B)
 d29_fit(X,Y,p$x0,.5*p$x0+rnorm(B))
}
d30_counts<-function(k,n){
 ph<-k/n;z<-qnorm(.975);w<-z*sqrt(ph*(1-ph)/n)
 den<-1+z^2/n;centre<-(ph+z^2/(2*n))/den
 h<-z*sqrt(ph*(1-ph)/n+z^2/(4*n^2))/den
 lo<-rep(0,length(k));hi<-rep(1,length(k));i<-k>0;lo[i]<-qbeta(.025,k[i],n-k[i]+1)
 i<-k<n;hi[i]<-qbeta(.975,k[i]+1,n-k[i])
 # Wald non tronqué : montrer aussi les bornes hors [0,1].
 list(d_mes(ph,ph-w,ph+w),d_mes(ph,centre-h,centre+h),d_mes(ph,lo,hi))
}
d30<-function(p,B)d30_counts(rbinom(B,p$n,p$p),p$n)
d26_exact<-function(p){
 df<-2*p$n-2; se<-sqrt(2/p$n)
 calc<-function(u,equiv){
  s<-se*sqrt(qchisq(u,df)/df)
  if(equiv){h<-p$marge-qt(.95,df)*s;h<-pmax(h,0)}
  else h<-qt(.975,df)*s
  pnorm((h-p$delta)/se)-pnorm((-h-p$delta)/se)
 }
 # Une zone d’équivalence réalisable peut être très petite : intégrer seulement sur son support.
 umax<-pchisq(df*(p$marge/(qt(.95,df)*se))^2,df)
 c(integrate(function(u)calc(u,FALSE),0,1,rel.tol=1e-7,abs.tol=1e-12,subdivisions=500L)$value,
   if(umax>0)integrate(function(u)calc(u,TRUE),0,umax,rel.tol=1e-7,abs.tol=1e-12,subdivisions=500L)$value else 0)
}
theorie_d<-function(p){
 k<-length(METHODES_D[[p$id]])
 tgt<-switch(p$id,MC26=rep(p$delta,k),MC27=rep(p$delta,k),
  MC28=c(p$delta,if(p$forme=="Normale")pnorm(p$delta/sqrt(2))else integrate(function(z)pnorm(p$delta+z-1)*dexp(z),0,Inf)$value),
  MC29=rep(.5*p$x0,k),MC30=rep(p$p,k))
 r<-data.frame(methode=METHODES_D[[p$id]],cible=tgt,moyenne_theorie=tgt,
  couverture_theorie=rep(NA_real_,k),decision_theorie=rep(NA_real_,k),future_theorie=rep(NA_real_,k))
 if(p$id=="MC26"){r$couverture_theorie<-c(.95,.90);r$decision_theorie<-d26_exact(p)}
 if(p$id=="MC27"){
  r$couverture_theorie[1]<-.95
  nc<-p$delta*sqrt(p$n/(2*(1-p$rho)));df<-p$n-1
  r$decision_theorie[1]<-pt(-qt(.975,df),df,ncp=nc)+pt(qt(.975,df),df,ncp=nc,lower.tail=FALSE)
  if(p$rho==0){r$couverture_theorie[2]<-.95;df<-2*p$n-2
   r$decision_theorie[2]<-pt(-qt(.975,df),df,ncp=nc)+pt(qt(.975,df),df,ncp=nc,lower.tail=FALSE)}
 }
 if(p$id=="MC28"&&p$forme=="Normale")r$couverture_theorie[1]<-NA_real_ # Welch-Satterthwaite approximatif.
 if(p$id=="MC29"){r$couverture_theorie[1]<-.95;r$future_theorie[2]<-.95}
 if(p$id=="MC30"){
  k<-0:p$n;w<-dbinom(k,p$n,p$p);a<-d30_counts(k,p$n)
  r$couverture_theorie<-vapply(a,function(z)sum(w*(z$IC_inf<=p$p&z$IC_sup>=p$p)),numeric(1))
 }
 for(k in c("couverture_theorie","decision_theorie","future_theorie"))r[[k]]<-pmin(1,pmax(0,r[[k]]))
 r
}
bilan_d<-function(ms,ref){
 do.call(rbind,lapply(seq_along(ms),function(i){
  d<-ms[[i]];x<-d$estimation;ok<-is.finite(x);ic<-ok&is.finite(d$IC_inf)&is.finite(d$IC_sup)
  ni<-sum(ic);B<-nrow(d);n<-sum(ok);t<-ref$cible[i]
  v<-ic&is.finite(d$futur);dec<-!is.na(d$decision)
  data.frame(methode=names(ms)[i],cible=t,moyenne=mean(x[ok]),biais=mean(x[ok])-t,
   RMSE=sqrt(mean((x[ok]-t)^2)),MCSE_moyenne=sd(x[ok])/sqrt(n),
   couverture=if(ni)mean(d$IC_inf[ic]<=t&d$IC_sup[ic]>=t)else NA_real_,
   largeur_moyenne=if(ni)mean(d$IC_sup[ic]-d$IC_inf[ic])else NA_real_,
   taux_decision=if(any(dec))mean(d$decision[dec])else NA_real_,
   couverture_future=if(any(v))mean(d$IC_inf[v]<=d$futur[v]&d$IC_sup[v]>=d$futur[v])else NA_real_,
   validite=sum(ic)/B,nb_valides=n,nb_invalides=B-n,nb_IC_valides=ni,nb_decisions=sum(dec),nb_futurs=sum(v))
 }))
}
executer_d<-function(p,B,seed,production=FALSE,progress=NULL){
 p<-revalider_d(p);choix(B,if(isTRUE(production))PROD_B_D[[p$id]]else B_D,"répétitions")
 t0<-proc.time()[["elapsed"]];ref<-theorie_d(p);f<-switch(p$id,MC26=d26,MC27=d27,MC28=d28,MC29=d29,MC30=d30)
 a<-avec_graine(seed,function(){
  pas<-250L;tailles<-rep(pas,ceiling(B/pas));tailles[length(tailles)]<-B-sum(head(tailles,-1))
  z<-vector("list",length(tailles))
  for(i in seq_along(tailles)){z[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))}
  ms<-setNames(lapply(seq_along(METHODES_D[[p$id]]),function(j)do.call(rbind,lapply(z,`[[`,j))),METHODES_D[[p$id]])
  list(table=bilan_d(ms,ref),mesures=ms)
 })
 c(a,list(plan=p,B=B,seed=seed,ref=ref,secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_d<-function(a){
 p<-a$plan;meta<-data.frame(experience=p$id,repetitions=a$B,graine=a$seed,prediction=a$prediction)
 for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
 cbind(meta[rep(1,nrow(a$table)),,drop=FALSE],a$table,a$ref[,setdiff(names(a$ref),names(a$table)),drop=FALSE])
}
exporter_detail_d<-function(a)do.call(rbind,lapply(seq_along(a$mesures),function(i){
 d<-a$mesures[[i]];cbind(data.frame(experience=a$plan$id,graine=a$seed,repetition=seq_len(nrow(d)),methode=names(a$mesures)[i],cible=a$ref$cible[i]),d)
}))
calibrer_d<-function(r){
 prop<-function(x,p,n){
  i<-!is.na(p);out<-rep(TRUE,length(p))
  out[i]<-is.finite(x[i])&n[i]>0&x[i]*n[i]>=qbinom(1e-9,n[i],p[i])-1e-7&x[i]*n[i]<=qbinom(1-1e-9,n[i],p[i])+1e-7
  out
 }
 data.frame(moyenne=is.finite(r$moyenne)&abs(r$moyenne-r$moyenne_theorie)<=7*r$MCSE_moyenne+1e-12,
  couverture=prop(r$couverture,r$couverture_theorie,r$nb_IC_valides),
  decision=prop(r$taux_decision,r$decision_theorie,r$nb_decisions),futur=prop(r$couverture_future,r$future_theorie,r$nb_futurs))
}
