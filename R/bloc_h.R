# Bloc H — pièges avancés, cinq moteurs autonomes, R de base.
NOMS_H<-c(MC46="Régressions fallacieuses et séries temporelles",MC47="Non-collapsibilité du rapport de cotes",
 MC48="Régularisation et sélection des variables",MC49="Données compositionnelles",MC50="Risques concurrents")
IDS_H<-names(NOMS_H);B_H<-c(50L,100L,200L)
PROD_B_H<-setNames(c(20000L,5000L,300L,20000L,5000L),IDS_H)
N_H<-list(MC46=c(50,200,500),MC47=c(200,1000,3000),MC48=c(80,200,400),MC49=c(30,100,500),MC50=c(40,150,500))
H_PARAMS<-list(MC46=list(phi=c(0,.6,.9,1)),MC47=list(beta=c(0,.8),gamma=c(0,1,2)),
 MC48=list(p=c(20,60),rho=c(0,.8)),MC49=list(s2=c(.5,1,2),sigma=c(.5,1.5)),
 MC50=list(compet=c(0,.25,1),censure=c(0,.5)))
METHODES_H<-list(MC46=c("Niveaux — MCO","Premières différences","Préblanchiment connu"),
 MC47=c("Log OR marginal","Log OR conditionnel","Différence marginale de risques"),
 MC48=c("MCO","Ridge","LASSO","Elastic Net"),
 MC49=c("Log-quantités absolues","Proportions fermées","ALR (référence 3)","CLR (parties 1 et 2)","ILR (balances 1 et 2)"),
 MC50=c("Fraction brute observée","1 − KM (risque net)","Aalen–Johansen (incidence)"))
plan_h<-function(id,n,...){
 choix(id,IDS_H,"expérience");choix(n,N_H[[id]],"effectif")
 a<-list(...);spec<-H_PARAMS[[id]];stopifnot(identical(names(a),names(spec)))
 for(k in names(spec))choix(a[[k]],spec[[k]],k)
 c(list(id=id,n=as.integer(n)),a)
}
plans_h<-function(id){
 choix(id,IDS_H,"expérience")
 g<-do.call(expand.grid,c(list(n=N_H[[id]]),H_PARAMS[[id]],list(stringsAsFactors=FALSE)))
 lapply(seq_len(nrow(g)),function(i)do.call(plan_h,c(list(id=id),as.list(g[i,,drop=FALSE]))))
}
h_mes<-function(est=NA_real_,lo=NA_real_,hi=NA_real_,resid_r1=NA_real_,
 mse_test=NA_real_,risque=NA_real_,coef_RMSE=NA_real_,biais_actifs=NA_real_,
 tpr=NA_real_,fdr=NA_real_,jaccard=NA_real_,lambda=NA_real_){
 data.frame(estimation=est,IC_inf=lo,IC_sup=hi,resid_r1=resid_r1,
 mse_test=mse_test,risque=risque,coef_RMSE=coef_RMSE,biais_actifs=biais_actifs,
 tpr=tpr,fdr=fdr,jaccard=jaccard,lambda=lambda)
}
h_ci<-function(est,se,q=qnorm(.975),...)h_mes(est,est-q*se,est+q*se,...)
# MC46 : deux séries indépendantes. AR(1) stationnaires (initialisation exacte)
# ou marches aléatoires démarrant à T0=0. Préblanchiment utilisant phi connu.
h46_series<-function(n,B,phi){
 e<-c_mat(n,B);x<-e
 if(phi<1)x[1,]<-e[1,]/sqrt(1-phi^2)
 for(i in 2:n)x[i,]<-phi*x[i-1,]+e[i,]
 x
}
h46_filter<-function(x,a)x[-1,,drop=FALSE]-a*x[-nrow(x),,drop=FALSE]
h46_fit<-function(x,y){
 n<-nrow(x);xx<-b_center(x);yy<-b_center(y);sxx<-colSums(xx^2)
 b<-colSums(xx*yy)/sxx;res<-yy-sweep(xx,2,b,"*")
 se<-sqrt(colSums(res^2)/(n-2)/sxx)
 rl<-b_center(res[-n,,drop=FALSE]);rr<-b_center(res[-1,,drop=FALSE])
 r1<-colSums(rl*rr)/sqrt(colSums(rl^2)*colSums(rr^2))
 h_ci(b,se,qt(.975,n-2),resid_r1=r1)
}
h46<-function(p,B){
 x<-h46_series(p$n,B,p$phi);y<-h46_series(p$n,B,p$phi)
 list(h46_fit(x,y),h46_fit(h46_filter(x,1),h46_filter(y,1)),h46_fit(h46_filter(x,p$phi),h46_filter(y,p$phi)))
}
# MC47 : A randomisé, X normal, logit Pr(Y=1|A,X)=-1+beta A+gamma X.
# Comparer log OR marginal et conditionnel, et RD marginal (échelles distinctes).
h47_targets<-function(beta,gamma){
 risks<-vapply(0:1,function(a)integrate(function(x)dnorm(x)*plogis(-1+beta*a+gamma*x),-Inf,Inf,rel.tol=1e-9)$value,numeric(1))
 c(qlogis(risks[2])-qlogis(risks[1]),beta,risks[2]-risks[1])
}
h47_fit<-function(a,x,y){
 n1<-sum(a==1);n0<-length(a)-n1
 if(!n0||!n1)return(rep(list(h_mes()),3))
 k1<-sum(y[a==1]);k0<-sum(y[a==0]);p1<-k1/n1;p0<-k0/n0
 rd<-h_ci(p1-p0,sqrt(p1*(1-p1)/n1+p0*(1-p0)/n0))
 cells<-c(k1,n1-k1,k0,n0-k0)
 marg<-if(all(cells>0))h_ci(qlogis(p1)-qlogis(p0),sqrt(sum(1/cells)))else h_mes()
 D<-cbind(1,a,x)
 cond<-tryCatch({
  fit<-suppressWarnings(glm.fit(D,y,family=binomial()))
  if(!isTRUE(fit$converged)||isTRUE(fit$boundary)||fit$rank!=3L||any(!is.finite(fit$coefficients))||any(fit$fitted.values<=0|fit$fitted.values>=1))stop("ajustement non régulier")
  w<-fit$fitted.values*(1-fit$fitted.values)
  v<-solve(crossprod(D,D*w))
  h_ci(fit$coefficients[2],sqrt(v[2,2]))
 },error=function(e)h_mes())
 list(marg,cond,rd)
}
h47<-function(p,B){
 out<-lapply(seq_len(B),function(i){
  a<-rbinom(p$n,1,.5);x<-rnorm(p$n);y<-rbinom(p$n,1,plogis(-1+p$beta*a+p$gamma*x))
  h47_fit(a,x,y)
 })
 lapply(1:3,function(j)do.call(rbind,lapply(out,`[[`,j)))
}
# MC48 : 5 signaux, p prédicteurs normaux AR(1) en dimension. Standardisation
# apprise sur entraînement ; lambda sélectionné sur validation indépendante.
# FISTA minimise (1/2n)||y-Xb||² + lambda*(alpha*||b||1+(1-alpha)||b||²/2).
# KKT vérifié en norme infinie. Pas de dépendance glmnet.
h48_soft<-function(x,t)sign(x)*pmax(abs(x)-t,0)
h48_kkt<-function(S,z,b,lambda,alpha){
 grad<-as.numeric(S%*%b-z)+lambda*(1-alpha)*b
 active<-abs(b)>1e-9
 max(ifelse(active,abs(grad+lambda*alpha*sign(b)),pmax(abs(grad)-lambda*alpha,0)))
}
h48_fista<-function(S,z,lambda,alpha,L0,start=rep(0,length(z)),maxiter=1500L){
 L<-L0+lambda*(1-alpha);b<-v<-start;tm<-1;tol<-1e-6*(1+max(abs(z)))
 for(i in seq_len(maxiter)){
  gradient<-as.numeric(S%*%v-z)+lambda*(1-alpha)*v
  bn<-h48_soft(v-gradient/L,lambda*alpha/L)
  if(max(abs(bn-b))<tol&&h48_kkt(S,z,bn,lambda,alpha)<=tol)return(bn)
  tn<-(1+sqrt(1+4*tm^2))/2
  v<-bn+(tm-1)/tn*(bn-b);b<-bn;tm<-tn
  # Relance périodique pour stabiliser l'accélération près de l'optimum.
  if(i%%50L==0L){v<-b;tm<-1}
 }
 if(h48_kkt(S,z,b,lambda,alpha)<=tol)b else NULL
}
h48_draw<-function(n,C,beta){
 X<-c_mat(n,ncol(C))%*%C
 list(X=X,y=as.numeric(X%*%beta)+rnorm(n))
}
h48_train<-function(train,val){
 X<-train$X;y<-train$y;n<-nrow(X);p<-ncol(X)
 xm<-colMeans(X);xs<-sqrt(colMeans(sweep(X,2,xm)^2));ym<-mean(y)
 if(any(xs<=0))return(rep(list(NULL),4))
 Xs<-sweep(sweep(X,2,xm),2,xs,"/");S<-crossprod(Xs)/n;z<-as.numeric(crossprod(Xs,y-ym)/n)
 L<-max(eigen(S,symmetric=TRUE,only.values=TRUE)$values)
 convert<-function(b,lambda){
  if(is.null(b)||any(!is.finite(b)))return(NULL)
  bo<-as.numeric(b/xs);list(b=bo,a=ym-sum(xm*bo),lambda=lambda)
 }
 ols<-convert(tryCatch(solve(S,z),error=function(e)NULL),0)
 select<-function(alpha){
  grid<-if(alpha==0)c(1,.3,.05)else c(1.5,.75,.35)*sqrt(2*log(p)/n)
  fits<-vector("list",length(grid));last<-rep(0,p)
  for(j in seq_along(grid)){
   lam<-grid[j]
   b<-if(alpha==0)tryCatch(solve(S+diag(lam,p),z),error=function(e)NULL)else h48_fista(S,z,lam,alpha,L,last)
   if(is.null(b))return(NULL)
   last<-b;ff<-convert(b,lam)
   if(is.null(ff))return(NULL)
   fits[[j]]<-ff
  }
  loss<-vapply(fits,function(f)mean((val$y-f$a-as.numeric(val$X%*%f$b))^2),numeric(1))
  fits[[which.min(loss)]]
 }
 list(ols,select(0),select(1),select(.5))
}
h48_score<-function(f,f2,test,S,beta,selection){
 if(is.null(f))return(h_mes())
 diff<-f$b-beta;act<-beta!=0
 risk<-1+f$a^2+as.numeric(crossprod(diff,S%*%diff))
 mse<-mean((test$y-f$a-as.numeric(test$X%*%f$b))^2)
 tpr<-fdr<-jac<-NA_real_
 if(selection){
  chosen<-abs(f$b)>1e-6;tpr<-mean(chosen[act]);fdr<-sum(chosen&!act)/max(1,sum(chosen))
  if(!is.null(f2)){
   ch2<-abs(f2$b)>1e-6;un<-sum(chosen|ch2);jac<-if(un==0)1 else sum(chosen&ch2)/un
  }
 }
 h_mes(mse_test=mse,risque=risk,coef_RMSE=sqrt(mean(diff^2)),biais_actifs=mean(diff[act]),
  tpr=tpr,fdr=fdr,jaccard=jac,lambda=f$lambda)
}
h48<-function(p,B){
 S<-p$rho^abs(outer(seq_len(p$p),seq_len(p$p),"-"));C<-chol(S)
 beta<-c(.8,.6,.5,.4,.3,rep(0,p$p-5));nv<-max(50L,as.integer(p$n/2))
 out<-lapply(seq_len(B),function(i){
  f<-h48_train(h48_draw(p$n,C,beta),h48_draw(nv,C,beta))
  f2<-h48_train(h48_draw(p$n,C,beta),h48_draw(nv,C,beta))
  test<-h48_draw(300L,C,beta)
  lapply(1:4,function(j)h48_score(f[[j]],f2[[j]],test,S,beta,j>=3))
 })
 lapply(1:4,function(j)do.call(rbind,lapply(out,`[[`,j)))
}
# MC49 : 3 quantités lognormales indépendantes, fermeture et coordonnées log-ratio.
# ALR commun dénominateur partie 3 ; CLR centré géométrique ; ILR Helmert.
h49_corr<-function(x,y){
 n<-nrow(x);x<-b_center(x);y<-b_center(y)
 r<-colSums(x*y)/sqrt(colSums(x^2)*colSums(y^2))
 r<-pmax(-1,pmin(1,r));z<-atanh(pmax(-1+1e-15,pmin(1-1e-15,r)));h<-qnorm(.975)/sqrt(n-3)
 h_mes(r,tanh(z-h),tanh(z+h))
}
h49_fit<-function(z1,z2,z3){
 a<-exp(z1);b<-exp(z2);c<-exp(z3);s<-a+b+c;m<-(z1+z2+z3)/3
 list(h49_corr(z1,z2),h49_corr(a/s,b/s),h49_corr(z1-z3,z2-z3),
  h49_corr(z1-m,z2-m),h49_corr((z1-z2)/sqrt(2),(z1+z2-2*z3)/sqrt(6)))
}
# Quadrature de Gauss–Hermite normale 64 noeuds par dimension ; cible
# des proportions lognormales en précision numérique (cas égaux exact -1/2).
h49_raw_target<-function(s2,sigma,nq=64L){
 if(s2==1)return(-.5)
 J<-matrix(0,nq,nq);for(i in seq_len(nq-1L))J[i,i+1L]<-J[i+1L,i]<-sqrt(i)
 E<-eigen(J,symmetric=TRUE);u<-E$values;w<-E$vectors[1,]^2
 idx<-expand.grid(i=seq_len(nq),j=seq_len(nq),k=seq_len(nq))
 a<-exp(sigma*u[idx$i]);b<-exp(sigma*s2*u[idx$j]);c<-exp(sigma*u[idx$k]);s<-a+b+c
 x<-a/s;y<-b/s;ww<-w[idx$i]*w[idx$j]*w[idx$k]
 mx<-sum(ww*x);my<-sum(ww*y)
 sum(ww*(x-mx)*(y-my))/sqrt(sum(ww*(x-mx)^2)*sum(ww*(y-my)^2))
}
h49_targets<-function(s2,sigma=1){
 v<-s2^2;V<-diag(c(1,v,1))
 alr<-rbind(c(1,0,-1),c(0,1,-1));clr<-diag(3)-matrix(1/3,3,3)
 ilr<-rbind(c(1,-1,0)/sqrt(2),c(1,1,-2)/sqrt(6))
 cor2<-function(L)cov2cor(L%*%V%*%t(L))[1,2]
 c(0,h49_raw_target(s2,sigma),cor2(alr),cor2(clr),cor2(ilr))
}
h49<-function(p,B)h49_fit(p$sigma*c_mat(p$n,B),p$sigma*p$s2*c_mat(p$n,B),p$sigma*c_mat(p$n,B))
# MC50 : risques exponentiels compétitifs et censure indépendante ; horizon 2.
# A-J groupé par temps ; événements avant censures simultanées.
# Pas d'extrapolation si la survie pertinente reste positive et le suivi s'arrête.
h50_fit<-function(time,event,horizon=2){
 n<-length(time);o<-order(time);tt<-time[o];ev<-event[o]
 if(!anyDuplicated(tt)){
  u<-tt;risk<-n:1L;d1<-as.integer(ev==1);d2<-as.integer(ev==2)
 }else{
  r<-rle(tt);u<-r$values;risk<-n-c(0L,head(cumsum(r$lengths),-1L))
  grp<-rep(seq_along(u),times=r$lengths)
  d1<-tabulate(grp[ev==1],nbins=length(u));d2<-tabulate(grp[ev==2],nbins=length(u))
 }
 keep<-u<=horizon;d1<-d1[keep];dd<-d1+d2[keep];risk<-risk[keep]
 skm<-prod(1-d1/risk);surv<-cumprod(1-dd/risk)
 aj<-if(length(risk))sum(c(1,head(surv,-1L))*d1/risk)else 0
 s_all<-if(length(surv))tail(surv,1)else 1
 if(max(tt)<horizon&&skm>0)km<-NA_real_ else km<-1-skm
 if(max(tt)<horizon&&s_all>0)aj<-NA_real_
 c(mean(time<=horizon&event==1),km,aj)
}
h50<-function(p,B){
 n<-p$n;T1<-matrix(rexp(n*B,.5),n,B)
 T2<-if(p$compet==0)matrix(Inf,n,B)else matrix(rexp(n*B,p$compet),n,B)
 C<-if(p$censure==0)matrix(Inf,n,B)else matrix(rexp(n*B,p$censure),n,B)
  tt<-pmin(T1,T2,C);ev<-ifelse(T1<=T2&T1<=C,1L,ifelse(T2<T1&T2<=C,2L,0L))
  z<-vapply(seq_len(B),function(i)h50_fit(tt[,i],ev[,i]),numeric(3))
  lapply(1:3,function(j)h_mes(z[j,]))
}
theorie_h<-function(p){
 k<-length(METHODES_H[[p$id]])
 target<-switch(p$id,MC46=rep(0,k),MC47=h47_targets(p$beta,p$gamma),MC48=rep(NA_real_,k),
 MC49=h49_targets(p$s2,p$sigma),MC50=rep(.5/(.5+p$compet)*(1-exp(-2*(.5+p$compet))),k))
 r<-data.frame(methode=METHODES_H[[p$id]],cible=target,cible_modele=target,
  moyenne_theorie=rep(NA_real_,k),couverture_theorie=rep(NA_real_,k),rejet_theorie=rep(NA_real_,k))
 if(p$id=="MC46"){
  r$moyenne_theorie[]<-0;r$couverture_theorie[3]<-.95
  if(p$phi==0)r$couverture_theorie[1]<-.95
  if(p$phi==1)r$couverture_theorie[2]<-.95
  r$rejet_theorie[!is.na(r$couverture_theorie)]<-.05
 }
 if(p$id=="MC47"&&p$beta==0)r$moyenne_theorie[]<-0
 if(p$id=="MC49"){r$moyenne_theorie[1]<-0;if(p$s2==1)r$moyenne_theorie[5]<-0}
 if(p$id=="MC50"){
  rate<-.5+p$compet+p$censure;r$cible_modele[1]<-.5/rate*(1-exp(-2*rate));r$cible_modele[2]<-1-exp(-1)
  r$moyenne_theorie[1]<-r$cible_modele[1]
  if(p$censure==0){r$moyenne_theorie[3]<-target[3];if(p$compet==0)r$moyenne_theorie[2]<-target[2]}
 }
 r
}
bilan_h<-function(ms,ref,id){
 m<-function(x){x<-x[is.finite(x)];if(length(x))mean(x)else NA_real_}
 med<-function(x){x<-x[is.finite(x)];if(length(x))median(x)else NA_real_}
 do.call(rbind,lapply(seq_along(ms),function(i){
  d<-ms[[i]];B<-nrow(d);tgt<-ref$cible[i]
  ok<-is.finite(d$estimation)
  if(id=="MC48")ok<-is.finite(d$mse_test)&is.finite(d$risque)&is.finite(d$coef_RMSE)
  n<-sum(ok);x<-d$estimation[is.finite(d$estimation)];nx<-length(x)
  ci<-is.finite(d$IC_inf)&is.finite(d$IC_sup);ni<-sum(ci)
  cov<-if(ni&&is.finite(tgt))sum(d$IC_inf[ci]<=tgt&d$IC_sup[ci]>=tgt)else NA_real_
  err<-d$mse_test-d$risque;err<-err[is.finite(err)]
  data.frame(methode=names(ms)[i],cible=tgt,cible_modele=ref$cible_modele[i],
   moyenne=m(x),mediane=med(x),biais=if(is.finite(tgt))m(x)-tgt else NA_real_,
   RMSE=if(is.finite(tgt)&&nx)sqrt(mean((x-tgt)^2))else NA_real_,MCSE_moyenne=if(nx>1)sd(x)/sqrt(nx)else NA_real_,
   OR_cible=if(id=="MC47"&&i<=2)exp(tgt)else NA_real_,OR_mediane=if(id=="MC47"&&i<=2)exp(med(x))else NA_real_,
   couverture=if(ni&&is.finite(cov))cov/ni else NA_real_,couverture_toutes=if(is.finite(cov))cov/B else NA_real_,
   largeur_moyenne=if(ni)m(d$IC_sup[ci]-d$IC_inf[ci])else NA_real_,taux_rejet=if(ni)mean(d$IC_inf[ci]>0|d$IC_sup[ci]<0)else NA_real_,
   resid_r1=m(d$resid_r1),mse_test=m(d$mse_test),risque=m(d$risque),ecart_risque=m(err),
   MCSE_ecart_risque=if(length(err)>1)sd(err)/sqrt(length(err))else NA_real_,
   coef_RMSE=m(d$coef_RMSE),biais_actifs=m(d$biais_actifs),tpr=m(d$tpr),fdr=m(d$fdr),jaccard=m(d$jaccard),
   validite_stabilite=if(id=="MC48"&&i>=3)mean(is.finite(d$jaccard))else NA_real_,lambda=m(d$lambda),
   validite=n/B,validite_IC=if(id%in%c("MC48","MC50"))NA_real_ else ni/B,nb_valides=n,nb_invalides=B-n,nb_IC_valides=ni)
 }))
}
executer_h<-function(p,B,seed,production=FALSE,progress=NULL){
 p<-do.call(plan_h,p);choix(B,if(isTRUE(production))PROD_B_H[[p$id]]else B_H,"répétitions")
 t0<-proc.time()[["elapsed"]];ref<-theorie_h(p)
 f<-switch(p$id,MC46=h46,MC47=h47,MC48=h48,MC49=h49,MC50=h50)
 a<-avec_graine(seed,function(){
  pas<-50L;tailles<-rep(pas,ceiling(B/pas));tailles[length(tailles)]<-B-sum(head(tailles,-1))
  z<-vector("list",length(tailles))
  for(i in seq_along(tailles)){z[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))}
  ms<-setNames(lapply(seq_along(METHODES_H[[p$id]]),function(j)do.call(rbind,lapply(z,`[[`,j))),METHODES_H[[p$id]])
  list(table=bilan_h(ms,ref,p$id),mesures=ms)
 })
 c(a,list(plan=p,B=B,seed=seed,ref=ref,secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_h<-function(a){
 p<-a$plan;meta<-data.frame(experience=p$id,repetitions=a$B,graine=a$seed,prediction=a$prediction)
 for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
 cbind(meta[rep(1,nrow(a$table)),,drop=FALSE],a$table,a$ref[,setdiff(names(a$ref),names(a$table)),drop=FALSE])
}
exporter_detail_h<-function(a)do.call(rbind,lapply(seq_along(a$mesures),function(i){
 d<-a$mesures[[i]];cbind(data.frame(experience=a$plan$id,graine=a$seed,repetition=seq_len(nrow(d)),methode=names(a$mesures)[i],cible=a$ref$cible[i],cible_modele=a$ref$cible_modele[i]),d)
}))
calibrer_h<-function(r){
 z<-calibrer_f(r);coh<-r$nb_valides+r$nb_invalides==r$repetitions & r$nb_IC_valides<=r$repetitions
 for(k in c("couverture","couverture_toutes","taux_rejet","validite","validite_IC","tpr","fdr","jaccard","validite_stabilite")){
  v<-r[[k]];coh<-coh&(is.na(v)|(is.finite(v)&v>=0&v<=1+1e-12))
 }
 ec<-r$ecart_risque;se<-r$MCSE_ecart_risque
 z$risque<-is.na(ec)|(is.finite(se)&abs(ec)<=7*se+1e-12)
 # Un résultat entièrement manquant ne constitue jamais une calibration réussie.
 coh<-coh&r$nb_valides>0
 i<-r$experience=="MC48"
 coh[i]<-coh[i]&is.finite(r$mse_test[i])&is.finite(r$risque[i])&r$risque[i]>=1&
  r$validite[i]>=.95
 j<-i&r$methode%in%c("LASSO","Elastic Net")
 coh[j]<-coh[j]&is.finite(r$jaccard[j])&r$validite_stabilite[j]>=.90
 z$coherence<-coh;z
}
