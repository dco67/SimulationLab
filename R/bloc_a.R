# SimulationLab, série II, bloc A (MC11–MC15). Dépend uniquement de R de base.
# Les dix moteurs historiques ne sont pas modifiés.
NOMS_A <- c(MC11="Biais d’échantillonnage",MC12="Pseudoréplication",
  MC13="Données manquantes",MC14="Régression vers la moyenne",MC15="Dichotomisation")
IDS_A <- names(NOMS_A)
B_A <- c(200L,500L,1000L)
PROD_B_A <- c(MC11=20000L,MC12=20000L,MC13=5000L,MC14=20000L,MC15=20000L)
N_A <- list(MC11=c(30L,100L,1000L,10000L),MC12=c(10L,30L,60L),
  MC13=c(50L,200L,500L),MC14=c(30L,100L,300L),MC15=c(50L,200L,500L))
METHODES_A <- list(
  MC11=c("Moyenne brute","Post-stratification"),
  MC12=c("Individus supposés indépendants","Moyennes par grappe"),
  MC13=c("Données complètes (oracle)","Cas disponibles","Imputation moyenne (IC naïf)","Imputation multiple"),
  MC14=c("Avant-après sans témoin","Différence des changements"),
  MC15=c("Régression continue","Dichotomisation (contraste standardisé)"))
A_COULEURS <- c("#2878B5","#B64A51","#8172B2","#00886F")
A_CONFIANCE <- .95
plan_a11 <- function(n,q){
  choix(n,N_A$MC11,"effectif");choix(q,c(.5,.65,.8),"composition")
  list(id="MC11",n=as.integer(n),q=q,cible=100)
}
plan_a12 <- function(J,m,rho,mu){
  choix(J,N_A$MC12,"nombre de grappes");choix(m,c(5L,20L),"taille des grappes")
  choix(rho,c(0,.1,.3,.6),"corrélation intraclasse");choix(mu,c(0,.3),"moyenne vraie")
  list(id="MC12",J=as.integer(J),m=as.integer(m),rho=rho,mu=mu,cible=mu)
}
plan_a13 <- function(n,mecanisme,manquant){
  choix(n,N_A$MC13,"effectif");choix(mecanisme,c("MCAR","MAR","MNAR"),"mécanisme")
  choix(manquant,c(.2,.4),"proportion de valeurs manquantes")
  list(id="MC13",n=as.integer(n),mecanisme=mecanisme,manquant=manquant,M=20L,cible=0)
}
plan_a14 <- function(n,R,q,delta){
  choix(n,N_A$MC14,"effectif par groupe");choix(R,c(.4,.7,.9),"fidélité")
  choix(q,c(.1,.25),"seuil de sélection");choix(delta,c(0,.3),"effet vrai")
  list(id="MC14",n=as.integer(n),R=R,q=q,delta=delta,cible=delta)
}
plan_a15 <- function(n,beta,q){
  choix(n,N_A$MC15,"effectif");choix(beta,c(0,.2,.5),"pente vraie")
  choix(q,c(.5,.8),"seuil de dichotomisation")
  list(id="MC15",n=as.integer(n),beta=beta,q=q,cible=beta)
}
revalider_a <- function(p) switch(p$id,
  MC11=plan_a11(p$n,p$q),MC12=plan_a12(p$J,p$m,p$rho,p$mu),
  MC13=plan_a13(p$n,p$mecanisme,p$manquant),MC14=plan_a14(p$n,p$R,p$q,p$delta),
  MC15=plan_a15(p$n,p$beta,p$q),stop("Expérience inconnue."))
plans_a <- function(id){
  choix(id,IDS_A,"expérience");out<-list()
  if(id=="MC11")for(q in c(.5,.65,.8))for(n in N_A$MC11)out[[length(out)+1L]]<-plan_a11(n,q)
  if(id=="MC12")for(mu in c(0,.3))for(rho in c(0,.1,.3,.6))for(m in c(5L,20L))for(J in N_A$MC12)
    out[[length(out)+1L]]<-plan_a12(J,m,rho,mu)
  if(id=="MC13")for(mec in c("MCAR","MAR","MNAR"))for(r in c(.2,.4))for(n in N_A$MC13)
    out[[length(out)+1L]]<-plan_a13(n,mec,r)
  if(id=="MC14")for(delta in c(0,.3))for(q in c(.1,.25))for(R in c(.4,.7,.9))for(n in N_A$MC14)
    out[[length(out)+1L]]<-plan_a14(n,R,q,delta)
  if(id=="MC15")for(beta in c(0,.2,.5))for(q in c(.5,.8))for(n in N_A$MC15)
    out[[length(out)+1L]]<-plan_a15(n,beta,q)
  out
}
# Retour commun : un intervalle et une estimation par étude ; rien n'est tronqué.
a_mesure <- function(est,se,crit){
  B<-length(est);se<-rep_len(se,B);crit<-rep_len(crit,B)
  ok<-is.finite(est)&is.finite(se)&se>0&is.finite(crit)&crit>0
  est[!ok]<-NA_real_;se[!ok]<-NA_real_;crit[!ok]<-NA_real_
  data.frame(estimation=est,se=se,IC_inf=est-crit*se,IC_sup=est+crit*se)
}
a_var <- function(x) {
  mu<-colMeans(x);colSums(sweep(x,2,mu)^2)/(nrow(x)-1L)
}
a_t_moy <- function(x) a_mesure(colMeans(x),sqrt(a_var(x)/nrow(x)),qt(.975,nrow(x)-1L))
a_welch <- function(d,v1,v2,n1,n2){
  a<-v1/n1;b<-v2/n2
  ddl<-(a+b)^2/(a^2/(n1-1)+b^2/(n2-1))
  crit<-suppressWarnings(qt(.975,ddl))
  a_mesure(d,sqrt(a+b),crit)
}
# MC11 : deux strates de moyennes 90 et 110, sigma intra=10, population équilibrée.
# Moyenne brute : IC z avec variance du plan de recrutement connue.
# Post-stratification : proportions cibles et sigma intra connus, IC conditionnel exact.
a11 <- function(p,B){
  n<-p$n;k<-rbinom(B,n,p$q);h<-n-k
  vA<-90+10*rnorm(B)/sqrt(pmax(h,1));vB<-110+10*rnorm(B)/sqrt(pmax(k,1))
  brut<-(h*vA+k*vB)/n
  corr<-(vA+vB)/2;corr[h==0|k==0]<-NA_real_
  se<-5*sqrt(1/pmax(h,1)+1/pmax(k,1))
  list(mesures=setNames(list(a_mesure(brut,sqrt((100+400*p$q*(1-p$q))/n),qnorm(.975)),
    a_mesure(corr,se,qnorm(.975))),METHODES_A$MC11),aux=list(proportion=mean(k/n)))
}
# MC12 : variance individuelle 1 ; grappe = intercept aléatoire + résidu.
# Simulation exacte des moyennes indépendantes et de la somme des carrés intra.
a12 <- function(p,B){
  J<-p$J;m<-p$m;n<-J*m
  v<-p$rho+(1-p$rho)/m
  g<-matrix(p$mu+sqrt(v)*rnorm(J*B),nrow=J)
  av<-colMeans(g);vg<-a_var(g)
  ssw<-(1-p$rho)*rchisq(B,J*(m-1))
  si2<-(ssw+m*(J-1)*vg)/(n-1)
  list(mesures=setNames(list(a_mesure(av,sqrt(si2/n),qt(.975,n-1)),
    a_mesure(av,sqrt(vg/J),qt(.975,J-1))),METHODES_A$MC12),
    aux=list(effet_plan=1+(m-1)*p$rho))
}
# MC13 : X normal observé, Y=.6 X+.8 e, moyenne cible 0.
# MAR : logit de P(R=1) dépend de X ; MNAR : dépend de Y non observé.
# Intercept calibré pour la proportion MARGINALE attendue.
a13_intercept <- function(p){
  if(p$mecanisme=="MCAR")return(qlogis(1-p$manquant))
  uniroot(function(a)integrate(function(z)plogis(a-1.25*z)*dnorm(z),-Inf,Inf)$value-(1-p$manquant),
    c(-12,12),tol=1e-10)$root
}
a13 <- function(p,B){
  n<-p$n;X<-matrix(rnorm(n*B),n);Y<-.6*X+.8*matrix(rnorm(n*B),n)
  driver<-if(p$mecanisme=="MCAR")0 else if(p$mecanisme=="MAR")X else Y
  R<-matrix(runif(n*B),n)<plogis(a13_intercept(p)-1.25*driver)
  o<-colSums(R);m<-n-o
  sx<-colSums(X*R);sy<-colSums(Y*R);sxx<-colSums(X^2*R)
  syy<-colSums(Y^2*R);sxy<-colSums(X*Y*R)
  os<-pmax(o,1L);ms<-pmax(m,1L);xb<-sx/os;yb<-sy/os
  Sxx<-pmax(0,sxx-sx^2/os);Syy<-pmax(0,syy-sy^2/os);Sxy<-sxy-sx*sy/os
  vv<-Syy/pmax(o-1L,1L)
  est<-yb;est[o<2L]<-NA_real_
  complet<-a_t_moy(Y)
  cas<-a_mesure(est,sqrt(vv/os),qt(.975,pmax(o-1L,1L)))
  # Imputation de tous les Y manquants par la moyenne observée :
  # même estimateur ponctuel, variance naïve des données remplies.
  moyen<-a_mesure(est,sqrt(Syy/((n-1)*n)),qt(.975,n-1))
  # Régression d'imputation bayésienne avec prior p(beta,sigma²) ∝ 1/sigma².
  # Tirages postérieurs des paramètres, puis erreurs des valeurs manquantes.
  # Les statistiques suffisantes des valeurs imputées sont générées exactement.
  safe_x<-pmax(Sxx,1e-15);bh<-Sxy/safe_x;rss<-pmax(0,Syy-Sxy^2/safe_x)
  ok<-o>=3L&Sxx>0&rss>0
  xm<-(colSums(X)-sx)/ms
  sxxm<-pmax(0,colSums(X^2)-sxx-m*xm^2)
  Q<-U<-matrix(0,nrow=p$M,ncol=B)
  for(i in seq_len(p$M)){
    sig2<-rss/rchisq(B,pmax(o-2L,1L));sig<-sqrt(sig2)
    b<-bh+sig*rnorm(B)/sqrt(safe_x)
    a<-yb+sig*rnorm(B)/sqrt(os)
    impmu<-a+b*(xm-xb)+sig*rnorm(B)/sqrt(ms)
    within<-(b*sqrt(sxxm)+sig*rnorm(B))^2 + sig2*rchisq(B,pmax(m-2L,0L))
    within[m<2L]<-0
    somme<-sy+m*impmu
    ss<-syy+within+m*impmu^2
    Q[i,]<-somme/n
    U[i,]<-pmax(0,ss-somme^2/n)/(n*(n-1))
  }
  qbar<-colMeans(Q);ubar<-colMeans(U);bv<-a_var(Q)
  total<-ubar+(1+1/p$M)*bv
  lambda<-(1+1/p$M)*bv/pmax(total,1e-15)
  # Ajustement des degrés de liberté de Barnard-Rubin, df complet = n-1.
  dfcom<-n-1;dfold<-(p$M-1)/pmax(lambda,1e-15)^2
  dfobs<-(dfcom+1)/(dfcom+3)*dfcom*pmax(1-lambda,1e-15)
  df<-1/(1/dfold+1/dfobs)
  # Aucun manquant : exactement le même intervalle t que l'oracle.
  df[m==0]<-dfcom
  qbar[!ok]<-NA_real_
  mi<-a_mesure(qbar,sqrt(total),qt(.975,df))
  list(mesures=setNames(list(complet,cas,moyen,mi),METHODES_A$MC13),
       aux=list(proportion_manquante=mean(m/n)))
}
# MC14 : scores standardisés, corrélation test-retest R, sélection au seuil q.
# Tirage direct des sujets sélectionnés dans une population infinie.
# Même groupe traité pour les deux analyses, un groupe témoin indépendant
# tiré dans la même population sélectionnée.
a14 <- function(p,B){
  n<-p$n
  changement<-function(delta){
    pre<-matrix(qnorm(pmax(runif(n*B)*p$q,.Machine$double.xmin)),n)
    (p$R-1)*pre+sqrt(1-p$R^2)*matrix(rnorm(n*B),n)+delta
  }
  T<-changement(p$delta);C<-changement(0)
  list(mesures=setNames(list(a_t_moy(T),
    a_welch(colMeans(T)-colMeans(C),a_var(T),a_var(C),n,n)),METHODES_A$MC14),
    aux=list(changement_temoin=mean(colMeans(C))))
}
# MC15 : dichotomisation du prédicteur X à un seuil population fixé à l'avance.
# On retransforme la différence des moyennes en pente par le contraste
# E[X|X>c]-E[X|X<=c] connu sous le modèle. Même estimand, pas de choix de seuil.
a15 <- function(p,B){
  n<-p$n;X<-matrix(rnorm(n*B),n);Y<-p$beta*X+sqrt(1-p$beta^2)*matrix(rnorm(n*B),n)
  xc<-sweep(X,2,colMeans(X));yc<-sweep(Y,2,colMeans(Y))
  xx<-colSums(xc^2);xy<-colSums(xc*yc);b<-xy/xx
  rss<-colSums((yc-sweep(xc,2,b,"*"))^2)
  continu<-a_mesure(b,sqrt(rss/((n-2)*xx)),qt(.975,n-2))
  g<-X>qnorm(p$q);k<-colSums(g);h<-n-k
  sy1<-colSums(Y*g);sy0<-colSums(Y*!g)
  s1<-pmax(0,colSums(Y^2*g)-sy1^2/pmax(k,1L))/pmax(k-1L,1L)
  s0<-pmax(0,colSums(Y^2*!g)-sy0^2/pmax(h,1L))/pmax(h-1L,1L)
  contrast<-dnorm(qnorm(p$q))/(p$q*(1-p$q))
  d<-(sy1/pmax(k,1L)-sy0/pmax(h,1L))/contrast
  d[k<2L|h<2L]<-NA_real_
  cat<-a_welch(d,s1/contrast^2,s0/contrast^2,pmax(k,2L),pmax(h,2L))
  list(mesures=setNames(list(continu,cat),METHODES_A$MC15),
       aux=list(proportion_superieure=mean(k/n)))
}
# Repères indépendants des tirages. NA = pas d'expression exacte annoncée.
theorie_a <- function(p){
  meth<-METHODES_A[[p$id]];k<-length(meth)
  moy<-rep(p$cible,k);cov<-rej<-rep(NA_real_,k)
  if(p$id=="MC11"){
    moy[1]<-90+20*p$q
    j<-0:p$n;mu<-90+20*j/p$n;s<-10/sqrt(p$n)
    a<-qnorm(.975)*sqrt((100+400*p$q*(1-p$q))/p$n)
    cov[1]<-sum(dbinom(j,p$n,p$q)*(pnorm((100+a-mu)/s)-pnorm((100-a-mu)/s)))
    cov[2]<-.95;rej<-1-cov
  }
  if(p$id=="MC12"){
    ncp<-p$mu*sqrt(p$J/(p$rho+(1-p$rho)/p$m))
    t<-qt(.975,p$J-1);cov[2]<-.95
    rej[2]<-pt(-t,p$J-1,ncp=ncp)+pt(t,p$J-1,ncp=ncp,lower.tail=FALSE)
    if(p$rho==0){n<-p$J*p$m;t<-qt(.975,n-1);cov[1]<-.95
      rej[1]<-pt(-t,n-1,ncp=p$mu*sqrt(n))+pt(t,n-1,ncp=p$mu*sqrt(n),lower.tail=FALSE)}
  }
  if(p$id=="MC13"){
    cov[1]<-.95;rej[1]<-.05
    if(p$mecanisme!="MCAR"){
      a<-a13_intercept(p)
      m<-integrate(function(z)z*plogis(a-1.25*z)*dnorm(z),-Inf,Inf)$value/(1-p$manquant)
      if(p$mecanisme=="MAR")m<-m*.6
      moy[2:3]<-m
      if(p$mecanisme=="MNAR")moy[4]<-NA_real_
    }
  }
  if(p$id=="MC14")moy[1]<-p$delta+(1-p$R)*dnorm(qnorm(p$q))/p$q
  if(p$id=="MC15"){cov[1]<-.95;if(p$beta==0)rej[1]<-.05}
  data.frame(methode=meth,moyenne_theorie=moy,couverture_theorie=cov,rejet_theorie=rej,stringsAsFactors=FALSE)
}
# Agrégation avec dénominateurs explicites par méthode, sans imputation des échecs.
bilan_a <- function(mesures,p){
  null<-if(p$id=="MC11")100 else 0
  do.call(rbind,lapply(names(mesures),function(k){
    d<-mesures[[k]];ok<-complete.cases(d);x<-d$estimation[ok];n<-length(x)
    stopifnot(n>=2L,all(d$IC_inf[ok]<=x),all(x<=d$IC_sup[ok]))
    cvr<-mean(d$IC_inf[ok]<=p$cible&d$IC_sup[ok]>=p$cible)
    rjt<-mean(d$IC_inf[ok]>null|d$IC_sup[ok]<null)
    data.frame(methode=k,cible=p$cible,moyenne=mean(x),biais=mean(x)-p$cible,
      ecart_type=sd(x),MCSE_moyenne=sd(x)/sqrt(n),RMSE=sqrt(mean((x-p$cible)^2)),
      couverture=cvr,MCSE_couverture=sqrt(cvr*(1-cvr)/n),
      taux_rejet=rjt,MCSE_rejet=sqrt(rjt*(1-rjt)/n),
      erreur_standard_moyenne=mean(d$se[ok]),largeur_moyenne=mean(d$IC_sup[ok]-d$IC_inf[ok]),
      nb_valides=n,nb_invalides=nrow(d)-n,stringsAsFactors=FALSE)
  }))
}
executer_a <- function(p,B,seed,production=FALSE,progress=NULL){
  p<-revalider_a(p)
  choix(B,if(isTRUE(production))PROD_B_A[[p$id]] else B_A,"répétitions")
  t0<-proc.time()[["elapsed"]]
  f<-switch(p$id,MC11=a11,MC12=a12,MC13=a13,MC14=a14,MC15=a15)
  # Taille bornée des matrices et une seule boucle de calcul.
  a<-avec_graine(seed,function(){
    tailles<-rep(250L,ceiling(B/250L));tailles[length(tailles)]<-B-sum(head(tailles,-1))
    morceaux<-vector("list",length(tailles))
    for(i in seq_along(tailles)){
      morceaux[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))
    }
    meth<-METHODES_A[[p$id]]
    mesures<-setNames(lapply(meth,function(k)do.call(rbind,lapply(morceaux,function(x)x$mesures[[k]]))),meth)
    aux<-lapply(names(morceaux[[1]]$aux),function(k)weighted.mean(vapply(morceaux,function(x)x$aux[[k]],numeric(1)),tailles))
    names(aux)<-names(morceaux[[1]]$aux)
    list(table=bilan_a(mesures,p),mesures=mesures,aux=aux)
  })
  c(a,list(plan=p,B=B,seed=seed,ref=theorie_a(p),secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_a <- function(ans){
  p<-ans$plan;meta<-data.frame(experience=p$id,repetitions=ans$B,graine=ans$seed,prediction=ans$prediction,
    stringsAsFactors=FALSE)
  for(k in setdiff(names(p),c("id","cible")))meta[[k]]<-p[[k]]
  for(k in names(ans$aux))meta[[k]]<-ans$aux[[k]]
  t<-ans$table;r<-ans$ref[match(t$methode,ans$ref$methode),,drop=FALSE]
  cbind(meta[rep(1,nrow(t)),,drop=FALSE],t,r[,setdiff(names(r),"methode"),drop=FALSE])
}
exporter_detail_a <- function(ans){
  do.call(rbind,lapply(names(ans$mesures),function(k){
    d<-ans$mesures[[k]]
    cbind(data.frame(experience=ans$plan$id,graine=ans$seed,repetition=seq_len(nrow(d)),methode=k),d)
  }))
}
# Diagnostic : repères exacts ou espérances connues, non pas une sélection de résultats.
calibrer_a <- function(r){
  okm<-is.na(r$moyenne_theorie)|abs(r$moyenne-r$moyenne_theorie)<=6*r$MCSE_moyenne+1e-12
  prop_ok<-function(x,p,n){
    ok<-!is.na(p);out<-rep(TRUE,length(x))
    out[ok]<-x[ok]*n[ok]>=qbinom(1e-9,n[ok],p[ok])-1e-7&
      x[ok]*n[ok]<=qbinom(1-1e-9,n[ok],p[ok])+1e-7
    out
  }
  okc<-prop_ok(r$couverture,r$couverture_theorie,r$nb_valides)
  okr<-prop_ok(r$taux_rejet,r$rejet_theorie,r$nb_valides)
  data.frame(moyenne_testee=!is.na(r$moyenne_theorie),moyenne_ok=okm,
    couverture_testee=!is.na(r$couverture_theorie),couverture_ok=okc,
    rejet_teste=!is.na(r$rejet_theorie),rejet_ok=okr)
}
