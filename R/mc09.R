# MC09 : erreur de mesure classique, variables latentes et erreurs normales.
RHO_FID<-c(0,.3,.6,.9)
FID_CHOIX<-c(.4,.7,1)
N_FID<-c(30L,100L,300L)
METHODES_FID<-c("Scores vrais (oracle)","Scores observés","Correction pour atténuation")
COULEURS_FID<-setNames(c("#00886F","#B64A51","#2878B5"),METHODES_FID)
PREDICTIONS_FID<-c("","Plus faible","Pratiquement identique","Plus élevée")
plan_fid<-function(n,rho,Rx,Ry){
  choix(n,N_FID,"effectif");choix(rho,RHO_FID,"corrélation latente")
  choix(Rx,FID_CHOIX,"fidélité X");choix(Ry,FID_CHOIX,"fidélité Y")
  list(id="MC09",n=as.integer(n),rho=rho,Rx=Rx,Ry=Ry,alpha=.05,
    facteur=sqrt(Rx*Ry))
}
sigma_fid<-function(p){
  S<-diag(4L);S[1,2]<-S[2,1]<-p$rho;S
}
reference_fid<-function(p){
  data.frame(methode=METHODES_FID,cible_population=c(p$rho,p$rho*p$facteur,p$rho),
    stringsAsFactors=FALSE)
}
calcul_fid<-function(p,B){
  # Scores latents standardisés, erreurs indépendantes.
  tx<-rnorm(p$n);ty<-p$rho*tx+sqrt(1-p$rho^2)*rnorm(p$n)
  ex<-rnorm(p$n);ey<-rnorm(p$n)
  ax<-sqrt(p$Rx);bx<-sqrt(1-p$Rx);ay<-sqrt(p$Ry);by<-sqrt(1-p$Ry)
  x<-ax*tx+bx*ex;y<-ay*ty+by*ey
  premier<-data.frame(X_vrai=tx,Y_vrai=ty,X_obs=x,Y_obs=y,erreur_X=ex,erreur_Y=ey)
  # La matrice de Wishart des 4 variables latentes/erreurs permet une
  # simulation exacte et peu coûteuse des produits croisés des autres études.
  # Sa matrice d'échelle reste définie positive même si Rx ou Ry vaut 1.
  S<-array(NA_real_,dim=c(4L,4L,B))
  S[,,1L]<-cov(cbind(tx,ty,ex,ey))*(p$n-1L)
  if(B>1L)S[,,2:B]<-rWishart(B-1L,p$n-1L,sigma_fid(p))
  vX<-ax^2*S[1,1,]+bx^2*S[3,3,]+2*ax*bx*S[1,3,]
  vY<-ay^2*S[2,2,]+by^2*S[4,4,]+2*ay*by*S[2,4,]
  cXY<-ax*ay*S[1,2,]+ax*by*S[1,4,]+bx*ay*S[3,2,]+bx*by*S[3,4,]
  rl<-S[1,2,]/sqrt(S[1,1,]*S[2,2,])
  ro<-cXY/sqrt(vX*vY)
  rc<-ro/p$facteur
  stopifnot(all(vX>0&vY>0),all(is.finite(rc)),all(abs(rl)<1),all(abs(ro)<1))
  if(p$Rx==1&&p$Ry==1)stopifnot(isTRUE(all.equal(rl,ro,tolerance=1e-12)),
                                 isTRUE(all.equal(rl,rc,tolerance=1e-12)))
  # Tests de Pearson des deux corrélations effectivement observables dans
  # leurs jeux de données, pas de t-test appliqué à une corrélation corrigée.
  df<-p$n-2L
  pl<-2*pt(-abs(rl*sqrt(df/(1-rl^2))),df=df)
  po<-2*pt(-abs(ro*sqrt(df/(1-ro^2))),df=df)
  tl<-cor.test(tx,ty,method="pearson");to<-cor.test(x,y,method="pearson")
  stopifnot(isTRUE(all.equal(rl[1],unname(tl$estimate),tolerance=1e-10)),
    isTRUE(all.equal(ro[1],unname(to$estimate),tolerance=1e-10)),
    isTRUE(all.equal(pl[1],tl$p.value,tolerance=1e-9)),
    isTRUE(all.equal(po[1],to$p.value,tolerance=1e-9)))
  ref<-reference_fid(p)
  vals<-list(rl,ro,rc);pvals<-list(pl,po)
  tab<-do.call(rbind,lapply(seq_along(METHODES_FID),function(j){
    v<-vals[[j]];q<-if(j<=2L)res_prop(pvals[[j]]<p$alpha) else c(taux=NA_real_,IC_inf=NA_real_,IC_sup=NA_real_)
    data.frame(methode=METHODES_FID[j],moyenne=mean(v),ecart_type=sd(v),MCSE=se_mc(v),
      biais_cible=mean(v)-ref$cible_population[j],biais_latent=mean(v)-p$rho,
      RMSE_latent=sqrt(mean((v-p$rho)^2)),hors_bornes=mean(abs(v)>1),
      nb_hors_bornes=sum(abs(v)>1),taux_rejet=unname(q["taux"]),IC_inf=unname(q["IC_inf"]),
      IC_sup=unname(q["IC_sup"]),rejets=if(j<=2L)sum(pvals[[j]]<p$alpha)else NA_integer_,
      stringsAsFactors=FALSE)
  }))
  detail<-data.frame(repetition=seq_len(B),r_vrai=rl,r_observe=ro,r_corrige=rc,
     p_vrai=pl,p_observe=po,corrige_hors_bornes=abs(rc)>1,stringsAsFactors=FALSE)
  list(table=tab,detail=detail,premier=premier,
    perte_moyenne=mean(rl-ro),perte_MCSE=se_mc(rl-ro))
}
exporter_fid<-function(ans,ref,prediction=""){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n=p$n,rho_latent=p$rho,fiabilite_X=p$Rx,fiabilite_Y=p$Ry,
    facteur_attenuation=p$facteur,alpha=p$alpha,repetitions=ans$B,graine=ans$seed,
    prediction=prediction,perte_moyenne=ans$perte_moyenne,perte_MCSE=ans$perte_MCSE,stringsAsFactors=FALSE),
    ans$table,ref[,"cible_population",drop=FALSE])
}
exporter_fid_detail<-function(ans){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n=p$n,rho_latent=p$rho,fiabilite_X=p$Rx,fiabilite_Y=p$Ry,
    repetitions=ans$B,graine=ans$seed,stringsAsFactors=FALSE),ans$detail)
}
