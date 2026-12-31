# MC06 : puissance exacte du test t bilatéral de Student pour deux groupes
# indépendants, équilibrés, normaux, avec variance commune.
EFFETS_POWER<-c(0,.2,.5,.8)
ALPHAS_POWER<-c(.01,.05,.10)
CIBLES_POWER<-c(.80,.90)
N_MAX_POWER<-1000L
PREDICTIONS_POWER<-c("","Moins de 50 %","De 50 % à moins de 80 %","Au moins 80 %")
plan_power<-function(n,d,alpha,cible){
  if(!scalar(n)||!is.numeric(n)||!is.finite(n)||n!=floor(n)||n<2L||n>N_MAX_POWER)
    stop("L’effectif par groupe doit être un entier de 2 à 1000.",call.=FALSE)
  choix(d,EFFETS_POWER,"effet standardisé");choix(alpha,ALPHAS_POWER,"seuil")
  choix(cible,CIBLES_POWER,"puissance cible")
  list(id="MC06",n=as.integer(n),d=d,alpha=alpha,cible=cible,n_total=2L*as.integer(n),sigma=1)
}
# Sous H1, la statistique suit t non centrale (ddl=2n−2 ; lambda=d sqrt(n/2)).
power_exact<-function(n,d,alpha){
  if(d==0)return(rep(alpha,length(n)))
  # Evaluation numérique de la loi t non centrale par conditionnement
  # sur U ~ chi-deux(ddl). Evite l'annulation et les queues numériques
  # instables lorsque lambda est grand et la puissance proche de 1.
  vapply(n,function(nn){
    ddl<-2*nn-2;crit<-qt(1-alpha/2,df=ddl);nc<-d*sqrt(nn/2)
    pr<-integrate(function(u){
      seuil<-crit*sqrt(qchisq(u,df=ddl)/ddl)
      pnorm(-seuil-nc)+pnorm(nc-seuil)
    },lower=0,upper=1,abs.tol=1e-9,rel.tol=1e-8,subdivisions=300L)$value
    min(1,max(0,pr))
  },numeric(1))
}
n_min_power<-function(d,alpha,cible){
  if(d==0||power_exact(N_MAX_POWER,d,alpha)<cible)return(NA_integer_)
  # Puissance croissante en n pour cet effet et ce modèle.
  lo<-2L;hi<-N_MAX_POWER
  while(lo<hi){
    mid<-as.integer(floor((lo+hi)/2))
    if(power_exact(mid,d,alpha)>=cible)hi<-mid else lo<-mid+1L
  }
  lo
}
calcul_power<-function(p,B){
  ddl<-2*p$n-2L
  nc<-p$d*sqrt(p$n/2)
  # Sous le modèle normal, le contraste des moyennes et la variance poolée
  # sont indépendants. Simuler ces statistiques suffisantes est équivalent
  # à simuler les deux échantillons complets pour calculer le test t.
  numerateur<-rnorm(B,mean=nc,sd=1)
  variance_pool<-rchisq(B,df=ddl)/ddl
  stat<-numerateur/sqrt(variance_pool)
  pval<-2*pt(-abs(stat),df=ddl)
  rej<-pval<p$alpha
  r<-res_prop(rej)
  tab<-data.frame(methode="Student bilatéral",taux=unname(r["taux"]),
    IC_inf=unname(r["IC_inf"]),IC_sup=unname(r["IC_sup"]),MCSE=unname(r["MCSE"]),
    rejets=as.integer(sum(rej)),non_rejets=as.integer(sum(!rej)),stringsAsFactors=FALSE)
  stopifnot(all(is.finite(stat)),all(pval>=0&pval<=1),sum(rej)+sum(!rej)==B)
  list(table=tab)
}
reference_power<-function(p){
  n80<-n_min_power(p$d,p$alpha,.80)
  n90<-n_min_power(p$d,p$alpha,.90)
  data.frame(methode="Student bilatéral",taux_exact=power_exact(p$n,p$d,p$alpha),
    n_min_80=n80,n_min_90=n90,n_min_cible=if(p$cible==.80)n80 else n90,
    stringsAsFactors=FALSE)
}
exporter_power<-function(ans,ref,prediction=""){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n_par_groupe=p$n,n_total=p$n_total,
    effet_d=p$d,alpha=p$alpha,puissance_cible=p$cible,sigma=p$sigma,
    repetitions=ans$B,graine=ans$seed,prediction=prediction,stringsAsFactors=FALSE),
    ans$table,ref[,c("taux_exact","n_min_80","n_min_90","n_min_cible"),drop=FALSE])
}
