# MC07 : arrêt optionnel pour une comparaison t bilatérale de deux groupes.
# Toutes les stratégies sont évaluées sur les mêmes trajectoires cumulatives.
NMAX_STOP<-c(50L,100L,200L)
K_STOP<-c(1L,2L,5L,10L)
D_STOP<-c(0,.2,.5,.8)
METHODES_STOP<-c("Analyse finale","Arrêt naïf","Arrêt Bonferroni")
COULEURS_STOP<-setNames(c("#2878B5","#B64A51","#00886F"),METHODES_STOP)
PREDICTIONS_STOP<-c("","Proche de l’analyse finale","Plus élevé","Moins élevé")
plan_stop<-function(nmax,K,d){
  choix(nmax,NMAX_STOP,"effectif maximal par groupe");choix(K,K_STOP,"nombre d’analyses");choix(d,D_STOP,"effet vrai")
  nmax<-as.integer(nmax);K<-as.integer(K)
  stopifnot(nmax%%K==0L,nmax/K>=2L)
  list(id="MC07",nmax=nmax,K=K,d=d,alpha=.05,sigma=1,n_total_max=2L*nmax,
    n_bloc=as.integer(nmax/K))
}
# Combinaison stable de statistiques résumées (moyenne et somme des carrés
# centrés) pour deux blocs indépendants, en conservant les données passées.
fusion_bloc<-function(n1,m1,sse1,n2,m2,sse2){
  n<-n1+n2
  list(m=(n1*m1+n2*m2)/n,sse=sse1+sse2+(m1-m2)^2*n1*n2/n)
}
p_stop<-function(mx,my,ssex,ssey,n){
  vp<-(ssex+ssey)/(2*n-2)
  stopifnot(all(is.finite(vp)),all(vp>0))
  2*pt(-abs((my-mx)/sqrt(vp*2/n)),df=2*n-2)
}
simuler_trajectoires_stop<-function(p,B){
  pv<-matrix(NA_real_,nrow=B,ncol=p$K)
  n<-0L;mx<-my<-sx<-sy<-rep(0,B);m<-p$n_bloc
  for(j in seq_len(p$K)){
    # Moyennes et sommes des carrés intra-bloc suivent exactement N et chi².
    # Seuls les nouveaux participants sont générés à chaque analyse.
    bx<-fusion_bloc(n,mx,sx,m,rnorm(B,0,p$sigma/sqrt(m)),p$sigma^2*rchisq(B,m-1L))
    by<-fusion_bloc(n,my,sy,m,rnorm(B,p$d*p$sigma,p$sigma/sqrt(m)),p$sigma^2*rchisq(B,m-1L))
    n<-n+m;mx<-bx$m;sx<-bx$sse;my<-by$m;sy<-by$sse
    pv[,j]<-p_stop(mx,my,sx,sy,n)
  }
  stopifnot(all(is.finite(pv)),all(pv>=0&pv<=1),n==p$nmax)
  pv
}
decision_stop<-function(pv,seuil){
  B<-nrow(pv);K<-ncol(pv)
  premier<-rep(K,B);rejet<-rep(FALSE,B)
  for(j in seq_len(K)){
    nouveau<-!rejet&pv[,j]<seuil
    premier[nouveau]<-j
    rejet[nouveau]<-TRUE
  }
  list(rejet=rejet,premier=premier)
}
calcul_stop<-function(p,B){
  pv<-simuler_trajectoires_stop(p,B)
  finale<-list(rejet=pv[,p$K]<p$alpha,premier=rep(p$K,B))
  naive<-decision_stop(pv,p$alpha)
  bonf<-decision_stop(pv,p$alpha/p$K)
  dec<-setNames(list(finale,naive,bonf),METHODES_STOP)
  stopifnot(all(finale$rejet<=naive$rejet),all(bonf$rejet<=naive$rejet),
    all(naive$premier<=bonf$premier),all(bonf$premier<=finale$premier))
  if(p$K==1L)stopifnot(identical(finale$rejet,naive$rejet),identical(naive,bonf))
  tab<-do.call(rbind,lapply(METHODES_STOP,function(k){
    a<-dec[[k]];r<-res_prop(a$rejet);n_arret<-a$premier*p$n_bloc
    data.frame(methode=k,taux=unname(r["taux"]),IC_inf=unname(r["IC_inf"]),
      IC_sup=unname(r["IC_sup"]),MCSE=unname(r["MCSE"]),rejets=sum(a$rejet),
      arrets_precoces=sum(a$rejet&a$premier<p$K),
      n_moyen_par_groupe=mean(n_arret),n_moyen_total=2*mean(n_arret),
      MCSE_n=se_mc(n_arret),stringsAsFactors=FALSE)
  }))
  courbe<-do.call(rbind,lapply(METHODES_STOP,function(k){
    a<-dec[[k]]
    data.frame(methode=k,analyse=seq_len(p$K),n_par_groupe=seq_len(p$K)*p$n_bloc,
       cumul=vapply(seq_len(p$K),function(j)mean(a$rejet&a$premier<=j),numeric(1)),
       stringsAsFactors=FALSE)
  }))
  # Sélection explicite d'un contre-exemple, pas d'un cas représentatif.
  reversals<-which(naive$rejet&!finale$rejet)
  i<-if(length(reversals))reversals[1L]else 1L
  exemple<-data.frame(analyse=seq_len(p$K),n_par_groupe=seq_len(p$K)*p$n_bloc,p_value=as.numeric(pv[i,]))
  list(table=tab,courbe=courbe,exemple=exemple,exemple_index=i,
    exemple_selectionne=length(reversals)>0L,nb_reversions=length(reversals),
    difference_naive_finale=mean(naive$rejet)-mean(finale$rejet),
    difference_MCSE=se_mc(as.integer(naive$rejet)-as.integer(finale$rejet)))
}
reference_stop<-function(p){
  data.frame(methode=METHODES_STOP,
    taux_exact=c(power_exact(p$nmax,p$d,p$alpha),rep(if(p$K==1L)power_exact(p$nmax,p$d,p$alpha)else NA_real_,2L)),
    borne_type_I=if(p$d==0)c(p$alpha,NA_real_,p$alpha)else rep(NA_real_,3L),
    stringsAsFactors=FALSE)
}
exporter_stop<-function(ans,ref,prediction=""){
  p<-ans$plan
  cbind(data.frame(experience=p$id,nmax_par_groupe=p$nmax,n_total_max=p$n_total_max,
    analyses=p$K,participants_par_bloc=p$n_bloc,effet_d=p$d,alpha=p$alpha,
    seuil_bonferroni=p$alpha/p$K,repetitions=ans$B,graine=ans$seed,prediction=prediction,
    nb_reversions=ans$nb_reversions,difference_naive_finale=ans$difference_naive_finale,
    difference_MCSE=ans$difference_MCSE,stringsAsFactors=FALSE),
    ans$table,ref[,c("taux_exact","borne_type_I"),drop=FALSE])
}
exporter_stop_courbe<-function(ans){
  p<-ans$plan
  cbind(data.frame(experience=p$id,nmax_par_groupe=p$nmax,analyses=p$K,
    effet_d=p$d,alpha=p$alpha,repetitions=ans$B,graine=ans$seed,stringsAsFactors=FALSE),ans$courbe)
}
