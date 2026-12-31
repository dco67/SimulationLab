# Bloc C : modèles et inférence. R de base, sans modification des anciens moteurs.
NOMS_C <- c(MC21="Hétéroscédasticité en régression",MC22="Mauvaise spécification du modèle",
 MC23="Observations aberrantes et influentes",MC24="Régression logistique et événements rares",
 MC25="Biais de collision")
IDS_C <- names(NOMS_C)
B_C <- c(200L,500L,1000L)
PROD_B_C <- c(MC21=20000L,MC22=20000L,MC23=5000L,MC24=20000L,MC25=20000L)
N_C <- list(MC21=c(30L,100L,300L),MC22=c(30L,100L,300L),MC23=c(50L,100L,200L),
 MC24=c(25L,100L,300L),MC25=c(50L,200L,500L))
METHODES_C <- list(MC21=c("MCO — IC classique","MCO — IC HC3"),
 MC22=c("Modèle linéaire","Modèle quadratique"),
 MC23=c("Moindres carrés","Huber (MAD initiale)","Huber pondéré en X"),
 MC24=c("Maximum de vraisemblance","Correction de 0,5 (Firth saturé)"),
 MC25=c("Sans ajustement","Ajustement pour C (collision)","Ajustement pour U (oracle)"))
C_COL <- c("#2878B5","#B64A51","#00886F")
plan_c21<-function(n,h,beta){
 choix(n,N_C$MC21,"effectif");choix(h,c(0,2,8),"hétéroscédasticité");choix(beta,c(0,.3),"pente")
 list(id="MC21",n=as.integer(n),h=h,beta=beta)
}
plan_c22<-function(n,gamma){
 choix(n,N_C$MC22,"effectif");choix(gamma,c(0,.3,.8),"courbure")
 list(id="MC22",n=as.integer(n),gamma=gamma)
}
plan_c23<-function(n,contamination,proportion){
 choix(n,N_C$MC23,"effectif");choix(contamination,c("Verticale","Levier"),"contamination")
 choix(proportion,c(0,.1,.2),"proportion")
 list(id="MC23",n=as.integer(n),contamination=contamination,proportion=proportion)
}
plan_c24<-function(n,p0,beta){
 choix(n,N_C$MC24,"effectif par groupe");choix(p0,c(.02,.1,.3),"risque de base")
 choix(beta,c(0,log(2)),"log rapport de cotes")
 list(id="MC24",n=as.integer(n),p0=p0,beta=beta)
}
plan_c25<-function(n,a,beta){
 choix(n,N_C$MC25,"effectif");choix(a,c(0,.5,1),"force de collision");choix(beta,c(0,.3),"effet direct")
 list(id="MC25",n=as.integer(n),a=a,beta=beta)
}
revalider_c<-function(p)switch(p$id,MC21=plan_c21(p$n,p$h,p$beta),
 MC22=plan_c22(p$n,p$gamma),MC23=plan_c23(p$n,p$contamination,p$proportion),
 MC24=plan_c24(p$n,p$p0,p$beta),MC25=plan_c25(p$n,p$a,p$beta),
 stop("Expérience C inconnue."))
plans_c<-function(id){
 choix(id,IDS_C,"expérience");out<-list()
 if(id=="MC21")for(n in N_C$MC21)for(h in c(0,2,8))for(b in c(0,.3))out[[length(out)+1L]]<-plan_c21(n,h,b)
 if(id=="MC22")for(n in N_C$MC22)for(g in c(0,.3,.8))out[[length(out)+1L]]<-plan_c22(n,g)
 if(id=="MC23")for(n in N_C$MC23)for(k in c("Verticale","Levier"))for(r in c(0,.1,.2))out[[length(out)+1L]]<-plan_c23(n,k,r)
 if(id=="MC24")for(n in N_C$MC24)for(p0 in c(.02,.1,.3))for(b in c(0,log(2)))out[[length(out)+1L]]<-plan_c24(n,p0,b)
 if(id=="MC25")for(n in N_C$MC25)for(a in c(0,.5,1))for(b in c(0,.3))out[[length(out)+1L]]<-plan_c25(n,a,b)
 out
}
c_mat<-function(n,B)matrix(rnorm(n*B),n,B)
c_noic<-function(x)data.frame(estimation=x,se=NA_real_,IC_inf=NA_real_,IC_sup=NA_real_)
c_pack<-function(id,mesures) setNames(mesures,METHODES_C[[id]])
# MC21 : variance conditionnelle moyenne égale à 1 ; mêmes coefficients MCO.
c21_fit<-function(X,Y){
 n<-nrow(X);x<-b_center(X);y<-b_center(Y);xx<-colSums(x*x)
 b<-colSums(x*y)/xx;e<-y-sweep(x,2,b,"*")
 h<-1/n+sweep(x*x,2,xx,"/");v<-colSums(x*x*(e/pmax(1-h,1e-12))^2)/xx^2
 list(beta=b,classic=sqrt(colSums(e*e)/(n-2)/xx),hc3=sqrt(v))
}
c21<-function(p,B){
 X<-c_mat(p$n,B);Y<-p$beta*X+sqrt((1+p$h*X^2)/(1+p$h))*c_mat(p$n,B)
 f<-c21_fit(X,Y);crit<-qt(.975,p$n-2)
 c_pack(p$id,list(a_mesure(f$beta,f$classic,crit),a_mesure(f$beta,f$hc3,crit)))
}
# MC22 : moyenne conditionnelle E(Y|X=2), cible commune, pas une prédiction individuelle.
c22_fit<-function(X,Y){
 n<-nrow(X);Z<-X^2-1;x<-b_center(X);z<-b_center(Z);y<-b_center(Y)
 xx<-colSums(x*x);zz<-colSums(z*z);xz<-colSums(x*z);xy<-colSums(x*y);zy<-colSums(z*y)
 d<-xx*zz-xz^2;b<-xy/xx;b1<-(zz*xy-xz*zy)/d;b2<-(xx*zy-xz*xy)/d
 r1<-y-sweep(x,2,b,"*");r2<-y-sweep(x,2,b1,"*")-sweep(z,2,b2,"*")
 u<-2-colMeans(X);v<-3-colMeans(Z)
 list(line=a_mesure(colMeans(Y)+b*u,sqrt(colSums(r1^2)/(n-2)*(1/n+u^2/xx)),qt(.975,n-2)),
 quad=a_mesure(colMeans(Y)+b1*u+b2*v,sqrt(colSums(r2^2)/(n-3)*(1/n+(zz*u^2+xx*v^2-2*xz*u*v)/d)),qt(.975,n-3)))
}
c22<-function(p,B){
 X<-c_mat(p$n,B);Y<-.3*X+p$gamma*(X^2-1)+c_mat(p$n,B)
 c_pack(p$id,c22_fit(X,Y))
}
# MC23 : objectif = pente du processus non contaminé. Pas d'IC pour les trois méthodes.
# Huber IRLS à échelle fixe estimée par MAD des résidus MCO initiaux.
# Pondération du levier : poids externe min(1, (2.5/|X|)^2), X standard normal hors contamination.
c_wls<-function(X,Y,W){
 sw<-colSums(W);mx<-colSums(W*X)/sw;my<-colSums(W*Y)/sw
 x<-sweep(X,2,mx);y<-sweep(Y,2,my)
 b<-colSums(W*x*y)/colSums(W*x*x)
 list(a=my-b*mx,b=b)
}
c_huber<-function(X,Y,levier=FALSE,maxit=100L,tol=1e-6){
 w0<-if(levier) pmin(1,(2.5/pmax(abs(X),1e-12))^2) else matrix(1,nrow(X),ncol(X))
 # pmin avec un scalaire en premier perd les dimensions en R : les rétablir.
 w0<-matrix(w0,nrow(X),ncol(X))
 f<-c_wls(X,Y,w0)
 resid<-function(f)Y-sweep(sweep(X,2,f$b,"*"),2,f$a,"+")
 sc<-pmax(apply(resid(f),2,mad),1e-6)
 ok<-rep(FALSE,ncol(X))
 for(it in seq_len(maxit)){
  r<-abs(sweep(resid(f),2,sc,"/"))
  w<-w0*pmin(1,1.345/pmax(r,1e-12))
  g<-c_wls(X,Y,w)
  ok<-is.finite(g$b)&is.finite(g$a)&pmax(abs(g$a-f$a),abs(g$b-f$b))<=tol
  f<-g
  if(all(ok))break
 }
 f$b[!ok]<-NA_real_
 f$b
}
c23<-function(p,B){
 n<-p$n;X<-c_mat(n,B);E<-c_mat(n,B);Y<-.5*X+E
 bad<-matrix(runif(n*B)<p$proportion,n,B)
 signe<-matrix(sample(c(-1,1),n*B,replace=TRUE),n,B)
 if(p$contamination=="Verticale"){Y[bad]<-Y[bad]+10*signe[bad]} else {X[bad]<-6*signe[bad];Y[bad]<--.5*X[bad]+E[bad]}
 mco<-c_wls(X,Y,matrix(1,n,B))$b
 c_pack(p$id,list(c_noic(mco),c_noic(c_huber(X,Y)),c_noic(c_huber(X,Y,TRUE))))
}
# MC24 : plan 2x2 binomial saturé. ML infini/non identifié si une cellule vaut 0.
# Dans ce cas particulier, Firth = ajout de 0.5 à CHAQUE cellule.
# IC de Wald approximatifs, y compris pour la méthode corrigée.
c24_counts<-function(a,b,n){
 fit<-function(k){
  A<-a+k;B<-n-a+k;C<-b+k;D<-n-b+k
  ok<-A>0&B>0&C>0&D>0
  e<-s<-rep(NA_real_,length(a))
  e[ok]<-log(C[ok]/D[ok])-log(A[ok]/B[ok])
  s[ok]<-sqrt(1/A[ok]+1/B[ok]+1/C[ok]+1/D[ok])
  a_mesure(e,s,qnorm(.975))
 }
 c_pack("MC24",list(fit(0),fit(.5)))
}
c24<-function(p,B){
 p1<-plogis(qlogis(p$p0)+p$beta)
 c24_counts(rbinom(B,p$n,p$p0),rbinom(B,p$n,p1),p$n)
}
# MC25 : X, U, erreurs indépendants ; C=aX+aU+eC. Y=beta X+.6U+eY.
# Ajuster pour le collisionneur C change l'estimand ; U est observable seulement dans l'oracle.
c25_fit<-function(X,Z,Y){
 n<-nrow(X);x<-b_center(X);z<-b_center(Z);y<-b_center(Y)
 xr<-b_resid(x,z);yr<-b_resid(y,z);f<-b_reg(yr,xr,n-3L)
 a_mesure(f$b,f$se,qt(.975,n-3L))
}
c25<-function(p,B){
 n<-p$n;X<-c_mat(n,B);U<-c_mat(n,B);C<-p$a*(X+U)+c_mat(n,B);Y<-p$beta*X+.6*U+c_mat(n,B)
 f<-b_reg(b_center(Y),b_center(X),n-2L)
 c_pack(p$id,list(a_mesure(f$b,f$se,qt(.975,n-2L)),c25_fit(X,C,Y),c25_fit(X,U,Y)))
}
c24_exact<-function(p){
 u<-0:p$n;n<-p$n; p1<-plogis(qlogis(p$p0)+p$beta)
 a<-rep(u,times=n+1L);b<-rep(u,each=n+1L)
 w<-dbinom(a,n,p$p0)*dbinom(b,n,p1)
 ms<-c24_counts(a,b,n)
 do.call(rbind,lapply(ms,function(d){
  ok<-is.finite(d$estimation);v<-sum(w[ok]);ww<-w[ok]/v
  data.frame(moyenne_theorie=sum(ww*d$estimation[ok]),
   couverture_theorie=sum(ww*(d$IC_inf[ok]<=p$beta&d$IC_sup[ok]>=p$beta)),
   rejet_theorie=sum(ww*(d$IC_inf[ok]>0|d$IC_sup[ok]<0)),validite_theorie=v)
 }))
}
theorie_c<-function(p){
 m<-METHODES_C[[p$id]];k<-length(m)
 cible<-switch(p$id,MC21=p$beta,MC22=.6+3*p$gamma,MC23=.5,MC24=p$beta,MC25=p$beta)
 r<-data.frame(methode=m,cible=rep(cible,k),cible_modele=rep(cible,k),
  moyenne_theorie=rep(NA_real_,k),couverture_theorie=rep(NA_real_,k),
  couverture_modele_theorie=rep(NA_real_,k),rejet_theorie=rep(NA_real_,k),validite_theorie=rep(NA_real_,k))
 if(p$id=="MC21"){
  r$moyenne_theorie<-rep(cible,k)
  if(p$h==0){r$couverture_theorie[1]<-.95;r$couverture_modele_theorie[1]<-.95;if(cible==0)r$rejet_theorie[1]<-.05}
 }
 if(p$id=="MC22"){
  r$cible_modele[1]<-.6
  r$moyenne_theorie[2]<-cible;r$couverture_theorie[2]<-.95;r$couverture_modele_theorie[2]<-.95
  if(p$gamma==0){r$moyenne_theorie[1]<-cible;r$couverture_theorie[1]<-.95;r$couverture_modele_theorie[1]<-.95}
 }
 if(p$id=="MC23"&&(p$proportion==0||p$contamination=="Verticale"))r$moyenne_theorie[1]<-.5
 if(p$id=="MC24"){
  e<-c24_exact(p)
  for(k in names(e))r[[k]]<-e[[k]]
  r$couverture_theorie<-pmin(1,pmax(0,r$couverture_theorie))
  r$rejet_theorie<-pmin(1,pmax(0,r$rejet_theorie))
  r$validite_theorie<-pmin(1,pmax(0,r$validite_theorie))
  r$couverture_modele_theorie<-r$couverture_theorie
 }
 if(p$id=="MC25"){
  r$cible_modele[2]<-p$beta-.6*p$a^2/(1+p$a^2)
  r$moyenne_theorie<-r$cible_modele
  r$couverture_modele_theorie<-rep(.95,k)
  r$couverture_theorie[abs(r$cible_modele-cible)<1e-12]<-.95
  r$rejet_theorie[abs(r$cible_modele)<1e-12]<-.05
 }
 r
}
# Tous les dénominateurs sont explicites. Une estimation invalide n'est jamais remplacée par 0.
bilan_c<-function(ms,ref,has_ic=TRUE){
 do.call(rbind,lapply(seq_along(ms),function(i){
  d<-ms[[i]];ok<-is.finite(d$estimation);x<-d$estimation[ok];n<-length(x);B<-nrow(d)
  ic<-ok&is.finite(d$IC_inf)&is.finite(d$IC_sup);ni<-sum(ic);cible<-ref$cible[i];cm<-ref$cible_modele[i]
  couv<-sum(d$IC_inf[ic]<=cible&d$IC_sup[ic]>=cible);couv_m<-sum(d$IC_inf[ic]<=cm&d$IC_sup[ic]>=cm)
  rejet<-sum(d$IC_inf[ic]>0|d$IC_sup[ic]<0)
  data.frame(methode=names(ms)[i],cible=cible,cible_modele=cm,moyenne=if(n)mean(x)else NA_real_,
   biais=if(n)mean(x)-cible else NA_real_,ecart_type=if(n>1)sd(x)else NA_real_,
   MCSE_moyenne=if(n>1)sd(x)/sqrt(n)else NA_real_,RMSE=if(n)sqrt(mean((x-cible)^2))else NA_real_,
   couverture=if(ni)couv/ni else NA_real_,couverture_toutes=if(has_ic)couv/B else NA_real_,
   couverture_modele=if(ni)couv_m/ni else NA_real_,taux_rejet=if(ni)rejet/ni else NA_real_,
   largeur_moyenne=if(ni)mean(d$IC_sup[ic]-d$IC_inf[ic])else NA_real_,
   validite=n/B,nb_valides=n,nb_invalides=B-n,nb_IC_valides=ni)
 }))
}
executer_c<-function(p,B,seed,production=FALSE,progress=NULL){
 p<-revalider_c(p);choix(B,if(isTRUE(production))PROD_B_C[[p$id]]else B_C,"répétitions")
 t0<-proc.time()[["elapsed"]];ref<-theorie_c(p)
 f<-switch(p$id,MC21=c21,MC22=c22,MC23=c23,MC24=c24,MC25=c25)
 a<-avec_graine(seed,function(){
  pas<-if(p$id=="MC23")100L else 250L
  tailles<-rep(pas,ceiling(B/pas));tailles[length(tailles)]<-B-sum(head(tailles,-1))
  z<-vector("list",length(tailles))
  for(i in seq_along(tailles)){z[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))}
  meth<-METHODES_C[[p$id]]
  ms<-setNames(lapply(meth,function(k)do.call(rbind,lapply(z,function(a)a[[k]]))),meth)
  list(table=bilan_c(ms,ref,p$id!="MC23"),mesures=ms)
 })
 c(a,list(plan=p,B=B,seed=seed,ref=ref,secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_c<-function(a){
 p<-a$plan;meta<-data.frame(experience=p$id,repetitions=a$B,graine=a$seed,prediction=a$prediction)
 for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
 cbind(meta[rep(1,nrow(a$table)),,drop=FALSE],a$table,a$ref[,setdiff(names(a$ref),names(a$table)),drop=FALSE])
}
exporter_detail_c<-function(a)do.call(rbind,lapply(seq_along(a$mesures),function(i){
 d<-a$mesures[[i]];cbind(data.frame(experience=a$plan$id,graine=a$seed,repetition=seq_len(nrow(d)),
 methode=names(a$mesures)[i],cible=a$ref$cible[i],cible_modele=a$ref$cible_modele[i]),d)
}))
# Enveloppes binomiales très larges pour les contrôles de calibration multiples.
calibrer_c<-function(r){
 prop<-function(x,p,n){
  i<-!is.na(p);out<-rep(TRUE,length(p))
  out[i]<-is.finite(x[i])&n[i]>0&x[i]*n[i]>=qbinom(1e-9,n[i],p[i])-1e-7&
   x[i]*n[i]<=qbinom(1-1e-9,n[i],p[i])+1e-7
  out
 }
 p<-r$moyenne_theorie
 mean_ok<-is.na(p)|(is.finite(r$moyenne)&is.finite(r$MCSE_moyenne)&abs(r$moyenne-p)<=7*r$MCSE_moyenne+1e-12)
 data.frame(moyenne=mean_ok,couverture=prop(r$couverture,r$couverture_theorie,r$nb_IC_valides),
 modele=prop(r$couverture_modele,r$couverture_modele_theorie,r$nb_IC_valides),
 rejet=prop(r$taux_rejet,r$rejet_theorie,r$nb_IC_valides),
 validite=prop(r$validite,r$validite_theorie,r$repetitions))
}
