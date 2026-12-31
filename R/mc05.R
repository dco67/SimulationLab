# MC05 : bootstrap non paramétrique de la moyenne, avec échantillons appariés.
METHODES_BOOT <- c("t classique","Percentile","Basic","Bootstrap-t")
COULEURS_BOOT <- setNames(c("#2878B5","#00886F","#8172B2","#B64A51"),METHODES_BOOT)
NB_CHOIX_BOOT <- c(100L,300L,500L)
R_CHOIX_BOOT <- c(199L,499L,999L)
PREDICTIONS_BOOT <- c("","Meilleure","Comparable","Moins bonne")
plan_boot <- function(distribution,n,Rboot){
  choix(distribution,DISTRIBUTIONS,"distribution")
  choix(n,EFFECTIFS_IC,"effectif")
  choix(Rboot,R_CHOIX_BOOT,"nombre de rééchantillonnages")
  list(id="MC05",distribution=distribution,n=as.integer(n),Rboot=as.integer(Rboot),confiance=.95,mu=0,sigma=1)
}
# Fonction indépendante réutilisée en validation avec des tirages imposés.
# Quantiles empiriques de type 7, explicitement fixés.
intervalle_boot <- function(x,indices,confiance=.95){
  n<-length(x);Rboot<-ncol(indices)
  stopifnot(nrow(indices)==n,Rboot>=1L)
  m<-mean(x);s<-sd(x);se<-s/sqrt(n)
  stopifnot(is.finite(se),se>0)
  a<-(1-confiance)/2;probs<-c(a,1-a)
  tcrit<-qt(1-a,n-1L)
  classique<-m+c(-1,1)*tcrit*se
  xb<-matrix(x[indices],nrow=n,ncol=Rboot)
  mb<-colMeans(xb)
  sb<-sqrt(colSums(sweep(xb,2,mb,"-")^2)/(n-1L))
  # Les tirages constants ont un écart-type nul ; ils restent dans
  # les méthodes percentile et basic, mais pas dans le pivot studentisé.
  constant<-colSums(xb!=rep(xb[1,],each=n))==0L
  valide<-is.finite(sb)&sb>0&!constant
  pivot<-rep(NA_real_,Rboot)
  pivot[valide]<-(mb[valide]-m)/(sb[valide]/sqrt(n))
  valide<-valide&is.finite(pivot)
  percentile<-as.numeric(quantile(mb,probs=probs,type=7,names=FALSE))
  basic<-2*m-rev(percentile)
  studentise<-rep(NA_real_,2L)
  if(sum(valide)>=ceiling(.95*Rboot)){
    q<-as.numeric(quantile(pivot[valide],probs=probs,type=7,names=FALSE))
    studentise<-m-rev(q)*se
    if(any(!is.finite(studentise)))studentise[]<-NA_real_
  }
  limites<-rbind(classique,percentile,basic,studentise)
  rownames(limites)<-METHODES_BOOT
  colnames(limites)<-c("IC_inf","IC_sup")
  list(limites=limites,moyenne=m,moyennes_boot=mb,pivots_valides=sum(valide),
       pivots_ecartes=Rboot-sum(valide))
}
calcul_boot <- function(p,B,progress=NULL){
  k<-length(METHODES_BOOT)
  inf<-sup<-matrix(NA_real_,nrow=B,ncol=k)
  moy<-numeric(B);ecartes<-integer(B);premier<-NULL
  # Tirages initiaux générés avant tout bootstrap : même graine et même B
  # donnent les mêmes échantillons initiaux quand Rboot change.
  initiaux<-matrix(generer(p$n*B,p$distribution)*p$sigma+p$mu,nrow=p$n,ncol=B)
  for(i in seq_len(B)){
    x<-initiaux[,i]
    idx<-matrix(sample.int(p$n,p$n*p$Rboot,replace=TRUE),nrow=p$n)
    z<-intervalle_boot(x,idx,p$confiance)
    inf[i,]<-z$limites[,1];sup[i,]<-z$limites[,2]
    moy[i]<-z$moyenne;ecartes[i]<-z$pivots_ecartes
    if(i==1L){
      premier<-list(x=x,moyenne=z$moyenne,moyennes_boot=z$moyennes_boot,limites=z$limites)
      stopifnot(isTRUE(all.equal(as.numeric(z$limites[1,]),as.numeric(t.test(x,conf.level=p$confiance)$conf.int),tolerance=1e-10)))
    }
    if(!is.null(progress) && (i%%max(1L,B%/%10L)==0L||i==B))progress(i/B)
  }
  details<-do.call(rbind,lapply(seq_len(k),function(j){
    lo<-inf[,j];hi<-sup[,j];ok<-is.finite(lo)&is.finite(hi)&lo<=hi
    data.frame(repetition=seq_len(B),methode=METHODES_BOOT[j],moyenne=moy,
      IC_inf=lo,IC_sup=hi,valide=ok,couvre=ifelse(ok,lo<=p$mu & hi>=p$mu,NA),
      stringsAsFactors=FALSE)
  }))
  tab<-do.call(rbind,lapply(METHODES_BOOT,function(m){
    d<-details[details$methode==m,,drop=FALSE];v<-d[d$valide,,drop=FALSE]
    nv<-nrow(v)
    r<-if(nv>0L)res_prop(v$couvre)else c(taux=NA_real_,IC_inf=NA_real_,IC_sup=NA_real_,MCSE=NA_real_)
    largeur<-v$IC_sup-v$IC_inf
    data.frame(methode=m,couverture=unname(r["taux"]),MC_IC_inf=unname(r["IC_inf"]),
       MC_IC_sup=unname(r["IC_sup"]),MCSE=unname(r["MCSE"]),nb_valides=nv,
       nb_invalides=B-nv,nb_couverts=sum(v$couvre),nb_sous=sum(v$IC_sup<p$mu),
       nb_dessus=sum(v$IC_inf>p$mu),largeur_moyenne=if(nv>0L)mean(largeur)else NA_real_,
       largeur_MCSE=if(nv>1L)se_mc(largeur)else NA_real_,stringsAsFactors=FALSE)
  }))
  stopifnot(all(tab$nb_valides+tab$nb_invalides==B),
      all(tab$nb_couverts+tab$nb_sous+tab$nb_dessus==tab$nb_valides),
      all(tab$nb_invalides[1:3]==0L),
      all(is.finite(tab$couverture[1:3])),
      isTRUE(all.equal(tab$largeur_moyenne[2],tab$largeur_moyenne[3],tolerance=1e-10)))
  list(table=tab,intervalles=details,premier=premier,pivots_ecartes=sum(ecartes),
       echantillons_avec_pivots_ecartes=sum(ecartes>0L))
}
reference_boot <- function(p){
  data.frame(methode=METHODES_BOOT,cible_nominale=p$confiance,
    couverture_exacte=c(if(p$distribution=="Normale")p$confiance else NA_real_,rep(NA_real_,3L)),
    stringsAsFactors=FALSE)
}
exporter_boot <- function(ans,ref,prediction=""){
  p<-ans$plan
  cbind(data.frame(experience=p$id,distribution=p$distribution,n=p$n,mu_vrai=p$mu,sigma_vrai=p$sigma,
    niveau_confiance=p$confiance,repetitions=ans$B,reechantillonnages=p$Rboot,graine=ans$seed,
    prediction=prediction,pivots_ecartes=ans$pivots_ecartes,
    echantillons_avec_pivots_ecartes=ans$echantillons_avec_pivots_ecartes,stringsAsFactors=FALSE),
    ans$table,ref[,c("cible_nominale","couverture_exacte")])
}
exporter_boot_premier <- function(ans){
  p<-ans$plan;z<-ans$premier
  data.frame(experience=p$id,distribution=p$distribution,n=p$n,graine=ans$seed,
    repetitions=ans$B,reechantillonnages=p$Rboot,moyenne_initiale=z$moyenne,
    reechantillon=seq_len(p$Rboot),moyenne_boot=z$moyennes_boot,stringsAsFactors=FALSE)
}
