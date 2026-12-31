# SimulationLab — moteur pédagogique V0.1
# Simulations indépendantes du corpus de référence ; même modèle statistique.
# Aucun fichier de sortie, aucune dépendance à un chemin serveur.
ALPHA <- .05
NB_CHOIX <- c(200L, 1000L, 2000L, 5000L)
DISTRIBUTIONS <- c("Normale", "Student t(3)", "Exponentielle", "Lognormale")
SCENARIOS <- c("S1", "S2", "S3", "S4", "S5")
METHODES <- c("Sans correction", "Bonferroni", "Holm", "BH")
NOMS <- c("MC01"="Student ou Welch ?", "MC02"="Robustesse à la non-normalité", "MC03"="Comparaisons multiples", "MC04"="Couverture des intervalles de confiance","MC05"="Le bootstrap","MC06"="Taille d’échantillon et puissance","MC07"="Arrêt opportuniste de la collecte","MC08"="Corrélations et variables confondantes","MC09"="Fiabilité et atténuation des corrélations","MC10"="Surajustement et validation croisée")
DES_SCENARIOS <- c("S1"="Groupes équilibrés, variances égales", "S2"="Groupes déséquilibrés, variances égales",
                   "S3"="Groupes équilibrés, variances inégales", "S4"="Petit groupe moins dispersé",
                   "S5"="Petit groupe plus dispersé")
COULEURS <- c("Student"="#B64A51", "Welch"="#2878B5", "Sans correction"="#B64A51",
              "Bonferroni"="#8172B2", "Holm"="#2878B5", "BH"="#00886F")
scalar <- function(x) length(x)==1L && !is.na(x)
choix <- function(x, autorises, nom) {
  if (!scalar(x) || !x %in% autorises) stop(paste("Choix non valide :",nom), call.=FALSE)
  x
}
avec_graine <- function(seed, f) {
  if (!scalar(seed) || !is.numeric(seed) || !is.finite(seed) || seed<1 || seed>2147483646 || seed!=floor(seed))
    stop("Graine non valide.",call.=FALSE)
  existait <- exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  if(existait) ancienne <- get(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  on.exit(if(existait) assign(".Random.seed",ancienne,envir=.GlobalEnv) else
    if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv), add=TRUE)
  set.seed(as.integer(seed)); f()
}
plan_t <- function(id, scenario, distribution="Normale", nbase=30L, delta=0) {
  choix(id,c("MC01","MC02"),"expérience"); choix(scenario,SCENARIOS,"configuration"); choix(delta,c(0,.5),"différence de moyennes")
  if(id=="MC01"){
    n1<-if(scenario %in% c("S1","S3")) 30L else 20L
    n2<-if(scenario %in% c("S1","S3")) 30L else 60L
    distribution<-"Normale";nbase<-NA_integer_
  } else {
    choix(distribution,DISTRIBUTIONS,"distribution");choix(nbase,c(10L,30L,100L),"effectif")
    n1<-nbase;n2<-if(scenario %in% c("S2","S4","S5")) 3L*nbase else nbase
  }
  s1<-if(scenario=="S5") 2 else 1
  s2<-if(scenario %in% c("S3","S4")) 2 else 1
  list(id=id,scenario=scenario,distribution=distribution,nbase=nbase,delta=delta,n1=n1,n2=n2,sigma1=s1,sigma2=s2)
}
plan_m <- function(m,rho,mixte) {
  choix(m,c(5L,10L,20L,50L,100L),"nombre de tests");choix(rho,c(0,.5,.9),"corrélation");choix(mixte,c(FALSE,TRUE),"hypothèses")
  m1<-if(mixte) as.integer(m/5L) else 0L
  list(id="MC03",m=m,rho=rho,m1=m1,m0=m-m1,regime=if(mixte)"20 % de H1" else "H0 globale",delta_Z=if(mixte)2.5 else 0)
}
generer <- function(n,d) switch(d,
  "Normale"=rnorm(n),
  "Student t(3)"=rt(n,df=3)/sqrt(3),
  "Exponentielle"=rexp(n)-1,
  "Lognormale"={s<-1.5; (rlnorm(n,0,s)-exp(s^2/2))/sqrt((exp(s^2)-1)*exp(s^2))},
  stop("Distribution non valide."))
se_mc <- function(x) if(all(is.na(x))) NA_real_ else sd(x)/sqrt(length(x))
res_prop <- function(x) {
  n<-length(x);k<-sum(x);ic<-binom.test(k,n)$conf.int
  c(taux=k/n, IC_inf=ic[1], IC_sup=ic[2], MCSE=se_mc(as.numeric(x)), rejets=k)
}
calcul_t <- function(p,B) {
  x<-matrix(generer(p$n1*B,p$distribution)*p$sigma1,nrow=p$n1)
  y<-matrix(generer(p$n2*B,p$distribution)*p$sigma2+p$delta,nrow=p$n2)
  m1<-colMeans(x);m2<-colMeans(y)
  # Variances centrées : évite l'annulation numérique pour les distributions asymétriques.
  v1<-colSums(sweep(x,2,m1,"-")^2)/(p$n1-1)
  v2<-colSums(sweep(y,2,m2,"-")^2)/(p$n2-1)
  stopifnot(all(is.finite(v1)),all(is.finite(v2)),all(v1>0),all(v2>0))
  ddl_s<-p$n1+p$n2-2;vp<-((p$n1-1)*v1+(p$n2-1)*v2)/ddl_s
  t_s<-(m1-m2)/sqrt(vp*(1/p$n1+1/p$n2))
  a<-v1/p$n1;b<-v2/p$n2
  dfw<-(a+b)^2/(a^2/(p$n1-1)+b^2/(p$n2-1))
  t_w<-(m1-m2)/sqrt(a+b)
  ps<-2*pt(-abs(t_s),df=ddl_s);pw<-2*pt(-abs(t_w),df=dfw)
  # Contrôle contre R sur une répétition dans chaque nouvelle simulation.
  stopifnot(isTRUE(all.equal(ps[1],t.test(x[,1],y[,1],var.equal=TRUE)$p.value,tolerance=1e-9)),
            isTRUE(all.equal(pw[1],t.test(x[,1],y[,1],var.equal=FALSE)$p.value,tolerance=1e-9)))
  rs<-ps<ALPHA;rw<-pw<ALPHA;a1<-res_prop(rs);a2<-res_prop(rw)
  tab<-data.frame(methode=c("Student","Welch"),rbind(a1,a2),row.names=NULL)
  dif<-as.integer(rw)-as.integer(rs)
  list(table=tab, difference=mean(dif), difference_mcse=se_mc(dif))
}
calcul_m <- function(p,B) {
  m<-p$m
  z<-sqrt(1-p$rho)*matrix(rnorm(m*B),nrow=m,ncol=B)
  z<-sweep(z,2,sqrt(p$rho)*rnorm(B),"+")
  if(p$m1>0)z[seq_len(p$m1),]<-z[seq_len(p$m1),,drop=FALSE]+p$delta_Z
  pv<-matrix(2*pnorm(-abs(z)),nrow=m,ncol=B)
  dec<-list("Sans correction"=pv<=ALPHA,"Bonferroni"=pmin(pv*m,1)<=ALPHA,
            "Holm"=vapply(seq_len(B),function(j)p.adjust(pv[,j],"holm")<=ALPHA,logical(m)),
            "BH"=vapply(seq_len(B),function(j)p.adjust(pv[,j],"BH")<=ALPHA,logical(m)))
  stopifnot(all(dec[["Bonferroni"]]<=dec[["Holm"]]),
            all(vapply(dec,function(x)all(x<=dec[["Sans correction"]]),logical(1))))
  idx0<-seq.int(p$m1+1L,m);idx1<-seq_len(p$m1)
  vals<-lapply(dec,function(rej){
    V<-colSums(rej[idx0,,drop=FALSE]);S<-if(p$m1>0)colSums(rej[idx1,,drop=FALSE]) else rep(0,B)
    list(fwer=V>0,fdp=V/pmax(V+S,1),power=if(p$m1>0)S/p$m1 else rep(NA_real_,B))
  })
  if(p$m1==0)stopifnot(all(vapply(vals,function(v)all(v$fwer==v$fdp),logical(1))),
                      identical(vals[["Bonferroni"]]$fwer,vals[["Holm"]]$fwer))
  tab<-do.call(rbind,lapply(METHODES,function(k){
    v<-vals[[k]];q<-res_prop(v$fwer)
    data.frame(methode=k,FWER=unname(q["taux"]),FWER_IC_inf=unname(q["IC_inf"]),FWER_IC_sup=unname(q["IC_sup"]),
               FWER_MCSE=unname(q["MCSE"]),FDR=mean(v$fdp),FDR_MCSE=se_mc(v$fdp),
               puissance=if(p$m1>0)mean(v$power) else NA_real_,puissance_MCSE=se_mc(v$power))
  }))
  list(table=tab,theorie=if(p$rho==0) -expm1(p$m0*log1p(-ALPHA)) else NA_real_)
}
executer <- function(p, B, seed, progress=NULL) {
  choix(B,if(p$id=="MC10")NB_CHOIX_OVER else if(p$id=="MC05")NB_CHOIX_BOOT else NB_CHOIX,"répétitions")
  # Revalider les paramètres côté serveur, même si les contrôles UI ont été contournés.
  q<-if(p$id=="MC10") plan_over(p$n,p$nb_pred,p$signal) else if(p$id=="MC09") plan_fid(p$n,p$rho,p$Rx,p$Ry) else if(p$id=="MC08") plan_conf(p$n,p$a,p$beta,p$gamma) else if(p$id=="MC07") plan_stop(p$nmax,p$K,p$d) else if(p$id=="MC06") plan_power(p$n,p$d,p$alpha,p$cible) else if(p$id=="MC05") plan_boot(p$distribution,p$n,p$Rboot) else if(p$id=="MC04") plan_ic(p$distribution,p$n,p$confiance) else if(p$id=="MC03") plan_m(p$m,p$rho,p$m1>0) else plan_t(p$id,p$scenario,p$distribution,p$nbase,p$delta)
  t0<-proc.time()[["elapsed"]]
  ans<-avec_graine(seed,function() if(q$id=="MC10")calcul_over(q,B,progress) else if(q$id=="MC09")calcul_fid(q,B) else if(q$id=="MC08")calcul_conf(q,B) else if(q$id=="MC07")calcul_stop(q,B) else if(q$id=="MC06")calcul_power(q,B) else if(q$id=="MC05")calcul_boot(q,B,progress) else if(q$id=="MC04")calcul_ic(q,B) else if(q$id=="MC03")calcul_m(q,B) else calcul_t(q,B))
  c(ans,list(plan=q,B=B,seed=seed,secondes=proc.time()[["elapsed"]]-t0))
}
lire_references <- function(root=".") {
  ids<-c("MC01","MC02","MC03")
  setNames(lapply(ids,function(id)read.csv(file.path(root,"data",paste0(id,".csv")),stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA"),fileEncoding="UTF-8")),ids)
}
reference <- function(p, refs) {
  if(p$id=="MC10")return(reference_over(p))
  if(p$id=="MC09")return(reference_fid(p))
  if(p$id=="MC08")return(reference_conf(p))
  if(p$id=="MC07")return(reference_stop(p))
  if(p$id=="MC06")return(reference_power(p))
  if(p$id=="MC05")return(reference_boot(p))
  if(p$id=="MC04")return(reference_ic(p))
  r<-refs[[p$id]]
  if(p$id=="MC03") a<-r[r$m==p$m & r$rho==p$rho & r$regime==p$regime,,drop=FALSE] else {
    a<-r[r$scenario==p$scenario & r$delta==p$delta,,drop=FALSE]
    if(p$id=="MC02")a<-a[a$distribution==p$distribution & a$nbase==p$nbase,,drop=FALSE]
  }
  meth<-if(p$id=="MC03") METHODES else c("Student","Welch")
  if(nrow(a)!=length(meth)||!setequal(a$methode,meth)||any(a$repetitions!=20000L)) stop("Référence manquante pour cette condition.")
  a[match(meth,a$methode),,drop=FALSE]
}
exporter <- function(ans,ref,prediction="") {
  p<-ans$plan;tab<-ans$table
  if(p$id=="MC10")return(exporter_over(ans,ref,prediction))
  if(p$id=="MC09")return(exporter_fid(ans,ref,prediction))
  if(p$id=="MC08")return(exporter_conf(ans,ref,prediction))
  if(p$id=="MC07")return(exporter_stop(ans,ref,prediction))
  if(p$id=="MC06")return(exporter_power(ans,ref,prediction))
  if(p$id=="MC05")return(exporter_boot(ans,ref,prediction))
  if(p$id=="MC04")return(exporter_ic(ans,ref,prediction))
  meta<-data.frame(experience=p$id,repetitions=ans$B,graine=ans$seed,seuil=ALPHA,prediction=prediction,stringsAsFactors=FALSE)
  for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
  out<-cbind(meta[rep(1,nrow(tab)),,drop=FALSE],tab)
  if(p$id=="MC03"){
    out$reference_FWER<-ref$FWER;out$reference_FDR<-ref$FDR;out$reference_puissance<-ref$puissance
    out$theorie_FWER_sans_correction<-ans$theorie
  }else{
    out$reference_taux<-ref$taux;out$delta_Welch_Student<-ans$difference;out$MCSE_delta<-ans$difference_mcse
  }
  out$reference_repetitions<-20000L
  out
}

# MC04 — couverture d'intervalles de confiance pour une moyenne.
# Toutes les populations sont centrées sur 0 et ont un écart-type de 1.
# Les trois méthodes sont appliquées exactement aux mêmes échantillons.
METHODES_IC <- c("t — s estimé", "z — s estimé", "z — sigma connu")
COULEURS_IC <- setNames(c("#2878B5","#B64A51","#00886F"),METHODES_IC)
NIVEAUX_IC <- c(.90,.95,.99)
EFFECTIFS_IC <- c(10L,30L,100L)
PREDICTIONS_IC <- c("", "Proche du niveau annoncé", "Inférieure au niveau annoncé", "Supérieure au niveau annoncé")
plan_ic <- function(distribution,n,confiance) {
  choix(distribution,DISTRIBUTIONS,"distribution");choix(n,EFFECTIFS_IC,"effectif")
  choix(confiance,NIVEAUX_IC,"niveau de confiance")
  list(id="MC04",distribution=distribution,n=as.integer(n),confiance=confiance,mu=0,sigma=1)
}
calcul_ic <- function(p,B) {
  x<-matrix(generer(p$n*B,p$distribution)*p$sigma+p$mu,nrow=p$n,ncol=B)
  moy<-colMeans(x)
  s<-sqrt(colSums(sweep(x,2,moy,"-")^2)/(p$n-1L))
  stopifnot(all(is.finite(moy)),all(is.finite(s)),all(s>0))
  z<-qnorm((1+p$confiance)/2)
  t<-qt((1+p$confiance)/2,df=p$n-1L)
  marges<-cbind(t*s/sqrt(p$n),z*s/sqrt(p$n),rep(z*p$sigma/sqrt(p$n),B))
  # Contrôle indépendant avec l'intervalle de t.test sur le premier échantillon.
  limite_t<-as.numeric(t.test(x[,1],conf.level=p$confiance)$conf.int)
  stopifnot(isTRUE(all.equal(limite_t,moy[1]+c(-1,1)*marges[1,1],tolerance=1e-10)))
  details<-do.call(rbind,lapply(seq_along(METHODES_IC),function(j){
    inf<-moy-marges[,j];sup<-moy+marges[,j]
    data.frame(repetition=seq_len(B),methode=METHODES_IC[j],moyenne=moy,
      IC_inf=inf,IC_sup=sup,couvre=inf<=p$mu & sup>=p$mu,
      stringsAsFactors=FALSE)
  }))
  tab<-do.call(rbind,lapply(METHODES_IC,function(k){
    a<-details[details$methode==k,,drop=FALSE]
    res<-res_prop(a$couvre);largeur<-a$IC_sup-a$IC_inf
    data.frame(methode=k,couverture=unname(res["taux"]),
      MC_IC_inf=unname(res["IC_inf"]),MC_IC_sup=unname(res["IC_sup"]),
      MCSE=unname(res["MCSE"]),nb_couverts=as.integer(sum(a$couvre)),
      nb_sous=as.integer(sum(a$IC_sup<p$mu)),nb_dessus=as.integer(sum(a$IC_inf>p$mu)),
      largeur_moyenne=mean(largeur),largeur_MCSE=se_mc(largeur),
      stringsAsFactors=FALSE)
  }))
  stopifnot(all(tab$nb_couverts+tab$nb_sous+tab$nb_dessus==B),
    all(details$IC_inf<=details$IC_sup),tab$couverture[1]>=tab$couverture[2])
  list(table=tab,intervalles=details)
}
reference_ic <- function(p) {
  # Sous normalité, le pivot utilisant s suit t(n-1), alors que le pivot
  # utilisant sigma vrai suit N(0,1). Hors normalité, ne pas inventer de référence.
  z<-qnorm((1+p$confiance)/2)
  exact<-if(p$distribution=="Normale") c(p$confiance,2*pt(z,df=p$n-1L)-1,p$confiance) else rep(NA_real_,3L)
  data.frame(methode=METHODES_IC,cible_nominale=p$confiance,couverture_exacte=exact,stringsAsFactors=FALSE)
}
exporter_ic <- function(ans,ref,prediction="") {
  p<-ans$plan
  cbind(data.frame(experience=p$id,distribution=p$distribution,n=p$n,
    niveau_confiance=p$confiance,mu_vrai=p$mu,sigma_vrai=p$sigma,
    repetitions=ans$B,graine=ans$seed,prediction=prediction,stringsAsFactors=FALSE),
    ans$table,ref[,c("cible_nominale","couverture_exacte")])
}
exporter_intervalles <- function(ans) {
  stopifnot(ans$plan$id=="MC04")
  p<-ans$plan
  cbind(data.frame(experience=p$id,distribution=p$distribution,n=p$n,
    niveau_confiance=p$confiance,mu_vrai=p$mu,sigma_vrai=p$sigma,
    repetitions=ans$B,graine=ans$seed,stringsAsFactors=FALSE),
    ans$intervalles)
}

# MC05, isolée dans son propre fichier pour limiter les régressions.
source("R/mc05.R",local=TRUE,encoding="UTF-8")

# MC06 : planification des recherches sous le modèle t normal.
source("R/mc06.R",local=TRUE,encoding="UTF-8")

# MC07 : analyses successives sur les mêmes données cumulées.
source("R/mc07.R",local=TRUE,encoding="UTF-8")

# MC08 : modèle confondant linéaire gaussien.
source("R/mc08.R",local=TRUE,encoding="UTF-8")

# MC09 : erreur de mesure classique et correction de Spearman.
source("R/mc09.R",local=TRUE,encoding="UTF-8")

# MC10 : prédiction hors échantillon et choix de modèle.
source("R/mc10.R",local=TRUE,encoding="UTF-8")
