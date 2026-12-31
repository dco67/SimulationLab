# MC08 : confondant observé Z, modèle linéaire gaussien connu.
# Z et erreurs U,E sont indépendants N(0,1).
# X=a Z + sqrt(1-a²) U ; Y=beta X + gamma Z + sigma_e E.
# Var(X)=Var(Y)=Var(Z)=1 (standardisation de population).
A_CONF<-c(0,.4,.8)
BETA_CONF<-c(-.3,0,.3)
GAMMA_CONF<-c(0,.6)
N_CONF<-c(30L,100L,300L)
METHODES_CONF<-c("Sans ajustement","Avec ajustement pour Z")
COULEURS_CONF<-setNames(c("#B64A51","#2878B5"),METHODES_CONF)
PREDICTIONS_CONF<-c("","Plus positive","Plus négative","Proche de zéro","Peu de changement")
plan_conf<-function(n,a,beta,gamma){
  choix(n,N_CONF,"effectif");choix(a,A_CONF,"lien Z-X");choix(beta,BETA_CONF,"effet direct X-Y")
  choix(gamma,GAMMA_CONF,"effet direct Z-Y")
  variance_e<-1-beta^2-gamma^2-2*a*beta*gamma
  stopifnot(variance_e>0)
  list(id="MC08",n=as.integer(n),a=a,beta=beta,gamma=gamma,sigma_e=sqrt(variance_e),alpha=.05)
}
sigma_conf<-function(p){
  rxy<-p$beta+p$a*p$gamma;ryz<-p$a*p$beta+p$gamma
  matrix(c(1,rxy,p$a,rxy,1,ryz,p$a,ryz,1),3L,3L,
    dimnames=list(c("X","Y","Z"),c("X","Y","Z")))
}
reference_conf<-function(p){
  S<-sigma_conf(p)
  part<-(S[1,2]-S[1,3]*S[2,3])/sqrt((1-S[1,3]^2)*(1-S[2,3]^2))
  # Les pentes de population et les corrélations sont différentes
  # pour l'ajustement partiel, même si les variables marginales sont réduites.
  data.frame(methode=METHODES_CONF,
    pente_population=c(S[1,2],p$beta),correlation_population=c(S[1,2],part),
    stringsAsFactors=FALSE)
}
calcul_conf<-function(p,B){
  z<-rnorm(p$n);x<-p$a*z+sqrt(1-p$a^2)*rnorm(p$n)
  y<-p$beta*x+p$gamma*z+p$sigma_e*rnorm(p$n)
  premier<-data.frame(X=x,Y=y,Z=z)
  # Pour les autres échantillons, Wishart est la distribution exacte du
  # produit croisé centré pour un échantillon normal multivarié.
  S<-array(NA_real_,dim=c(3L,3L,B))
  S[,,1L]<-cov(premier)*(p$n-1L)
  if(B>1L)S[,,2:B]<-rWishart(B-1L,p$n-1L,sigma_conf(p))
  xx<-S[1,1,];yy<-S[2,2,];zz<-S[3,3,]
  xy<-S[1,2,];xz<-S[1,3,];yz<-S[2,3,]
  det<-xx*zz-xz^2
  stopifnot(all(xx>0&yy>0&zz>0&det>0))
  b0<-xy/xx;b1<-(xy*zz-xz*yz)/det
  r0<-xy/sqrt(xx*yy)
  # Résidualiser X et Y par rapport à Z.
  r1<-(xy-xz*yz/zz)/sqrt((xx-xz^2/zz)*(yy-yz^2/zz))
  stopifnot(all(is.finite(b0)),all(is.finite(b1)),all(abs(r0)<1),all(abs(r1)<1))
  pv0<-2*pt(-abs(r0*sqrt((p$n-2)/(1-r0^2))),df=p$n-2)
  pv1<-2*pt(-abs(r1*sqrt((p$n-3)/(1-r1^2))),df=p$n-3)
  lm0<-summary(lm(Y~X,data=premier))$coefficients
  lm1<-summary(lm(Y~X+Z,data=premier))$coefficients
  # Contrôle indépendant de la première observation, avec lm.
  stopifnot(isTRUE(all.equal(b0[1],unname(lm0["X","Estimate"]),tolerance=1e-9)),
    isTRUE(all.equal(b1[1],unname(lm1["X","Estimate"]),tolerance=1e-9)),
    isTRUE(all.equal(pv0[1],unname(lm0["X","Pr(>|t|)"]),tolerance=1e-9)),
    isTRUE(all.equal(pv1[1],unname(lm1["X","Pr(>|t|)"]),tolerance=1e-9)))
  ref<-reference_conf(p)
  tab<-do.call(rbind,lapply(seq_along(METHODES_CONF),function(j){
    b<-if(j==1L)b0 else b1;r<-if(j==1L)r0 else r1;pv<-if(j==1L)pv0 else pv1
    q<-res_prop(pv<p$alpha)
    data.frame(methode=METHODES_CONF[j],pente_moyenne=mean(b),pente_MCSE=se_mc(b),
      biais_estimand=mean(b)-ref$pente_population[j],ecart_effet_direct=mean(b)-p$beta,
      correlation_moyenne=mean(r),correlation_MCSE=se_mc(r),
      taux_rejet=unname(q["taux"]),IC_inf=unname(q["IC_inf"]),IC_sup=unname(q["IC_sup"]),
      rejets=as.integer(sum(pv<p$alpha)),stringsAsFactors=FALSE)
  }))
  detail<-data.frame(repetition=seq_len(B),pente_brute=b0,pente_ajustee=b1,
    r_brut=r0,r_partiel=r1,p_brut=pv0,p_ajuste=pv1,stringsAsFactors=FALSE)
  list(table=tab,detail=detail,premier=premier,
    signes_opposes=mean(b0*b1<0),brut_significatif_ajuste_non=mean(pv0<p$alpha&pv1>=p$alpha),
    ecart_pentes=mean(b0-b1),ecart_pentes_MCSE=se_mc(b0-b1))
}
exporter_conf<-function(ans,ref,prediction=""){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n=p$n,a=p$a,beta=p$beta,gamma=p$gamma,sigma_e=p$sigma_e,
    alpha=p$alpha,repetitions=ans$B,graine=ans$seed,prediction=prediction,
    signes_opposes=ans$signes_opposes,brut_significatif_ajuste_non=ans$brut_significatif_ajuste_non,
    ecart_pentes=ans$ecart_pentes,ecart_pentes_MCSE=ans$ecart_pentes_MCSE,stringsAsFactors=FALSE),
    ans$table,ref[,c("pente_population","correlation_population"),drop=FALSE])
}
exporter_conf_detail<-function(ans){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n=p$n,a=p$a,beta=p$beta,gamma=p$gamma,
    repetitions=ans$B,graine=ans$seed,stringsAsFactors=FALSE),ans$detail)
}
