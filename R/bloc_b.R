# SimulationLab, série II, bloc B. R de base. Le bloc A fournit les IC élémentaires.
NOMS_B <- c(MC16="Multicolinéarité",MC17="Interactions et modération",
 MC18="Médiation",MC19="Fidélité : alpha et oméga",MC20="Biais de publication")
IDS_B <- names(NOMS_B)
B_B <- c(200L,500L,1000L)
PROD_B_B <- c(MC16=20000L,MC17=20000L,MC18=20000L,MC19=5000L,MC20=20000L)
N_B <- list(MC16=c(50L,200L,500L),MC17=c(30L,100L,300L),MC18=c(50L,200L,500L),
 MC19=c(100L,300L,1000L),MC20=c(30L,100L))
METHODES_B <- list(MC16=c("Pente de X1","Pente de X2","Somme des pentes","Différence des pentes"),
 MC17=c("Pente commune (additif)","Pente groupe A","Pente groupe B","Différence B − A (interaction)"),
 MC18=c("Indirect sans ajustement","Indirect ajusté pour Z"),
 MC19=c("Alpha de Cronbach","Oméga à un facteur (moindres carrés hors diagonale)"),
 MC20=c("Toutes les études (oracle)","Études publiées"))
B_COULEURS <- c("#2878B5","#B64A51","#8172B2","#00886F")
plan_b16 <- function(n,rho,b){
 choix(n,N_B$MC16,"effectif");choix(rho,c(0,.5,.9,.99),"corrélation des prédicteurs");choix(b,c(0,.3),"pentes vraies")
 list(id="MC16",n=as.integer(n),rho=rho,b=b)
}
plan_b17 <- function(n,beta,delta){
 choix(n,N_B$MC17,"effectif par groupe");choix(beta,c(0,.3),"pente moyenne");choix(delta,c(0,.3,.6),"modération")
 list(id="MC17",n=as.integer(n),beta=beta,delta=delta)
}
plan_b18 <- function(n,a,b,gamma){
 choix(n,N_B$MC18,"effectif");choix(a,c(0,.4),"chemin a");choix(b,c(0,.4),"chemin b");choix(gamma,c(0,.5),"confusion")
 list(id="MC18",n=as.integer(n),a=a,b=b,gamma=gamma)
}
plan_b19 <- function(n,k,profil,local){
 choix(n,N_B$MC19,"effectif");choix(k,c(6L,10L),"nombre d’items");choix(profil,c("Égal","Hétérogène"),"saturations")
 choix(local,c(0,.3),"corrélation résiduelle")
 list(id="MC19",n=as.integer(n),k=as.integer(k),profil=profil,local=local)
}
plan_b20 <- function(n,K,delta,retention){
 choix(n,N_B$MC20,"effectif par groupe");choix(K,c(10L,50L,100L),"nombre d’études")
 choix(delta,c(0,.2,.5),"effet vrai");choix(retention,c(.1,.5,1),"probabilité de publication")
 list(id="MC20",n=as.integer(n),K=as.integer(K),delta=delta,retention=retention)
}
revalider_b<-function(p)switch(p$id,MC16=plan_b16(p$n,p$rho,p$b),MC17=plan_b17(p$n,p$beta,p$delta),
 MC18=plan_b18(p$n,p$a,p$b,p$gamma),MC19=plan_b19(p$n,p$k,p$profil,p$local),MC20=plan_b20(p$n,p$K,p$delta,p$retention),stop("Expérience inconnue."))
plans_b<-function(id){
 choix(id,IDS_B,"expérience");out<-list()
 if(id=="MC16")for(b in c(0,.3))for(rho in c(0,.5,.9,.99))for(n in N_B$MC16)out[[length(out)+1L]]<-plan_b16(n,rho,b)
 if(id=="MC17")for(beta in c(0,.3))for(delta in c(0,.3,.6))for(n in N_B$MC17)out[[length(out)+1L]]<-plan_b17(n,beta,delta)
 if(id=="MC18")for(a in c(0,.4))for(b in c(0,.4))for(g in c(0,.5))for(n in N_B$MC18)out[[length(out)+1L]]<-plan_b18(n,a,b,g)
 if(id=="MC19")for(k in c(6L,10L))for(profil in c("Égal","Hétérogène"))for(loc in c(0,.3))for(n in N_B$MC19)out[[length(out)+1L]]<-plan_b19(n,k,profil,loc)
 if(id=="MC20")for(delta in c(0,.2,.5))for(ret in c(.1,.5,1))for(K in c(10L,50L,100L))for(n in N_B$MC20)out[[length(out)+1L]]<-plan_b20(n,K,delta,ret)
 out
}
b_center<-function(x)sweep(x,2,colMeans(x))
b_resid<-function(y,x)y-sweep(x,2,colSums(x*y)/colSums(x*x),"*")
# Centre les matrices avant l’appel ; projection d’une réponse sur un prédicteur.
b_reg<-function(y,x,df){
 xx<-colSums(x*x);b<-colSums(x*y)/xx
 rss<-colSums((y-sweep(x,2,b,"*"))^2)
 list(b=b,se=sqrt(rss/(df*xx)),rss=rss,xx=xx)
}
b_rej<-function(d,h=0) d$IC_inf>h|d$IC_sup<h
# MC16 : deux prédicteurs normaux corrélés ; sigma résiduel 1.
# Une même régression, quatre contrastes. Les cibles diffèrent.
b16<-function(p,B){
 n<-p$n;X<-matrix(rnorm(n*B),n);Z<-p$rho*X+sqrt(1-p$rho^2)*matrix(rnorm(n*B),n)
 Y<-p$b*(X+Z)+matrix(rnorm(n*B),n)
 x<-b_center(X);z<-b_center(Z);y<-b_center(Y)
 xx<-colSums(x*x);zz<-colSums(z*z);xz<-colSums(x*z);xy<-colSums(x*y);zy<-colSums(z*y)
 det<-xx*zz-xz^2;b1<-(zz*xy-xz*zy)/det;b2<-(xx*zy-xz*xy)/det
 rss<-colSums((y-sweep(x,2,b1,"*")-sweep(z,2,b2,"*"))^2)
 df<-n-3L;s2<-rss/df;v1<-s2*zz/det;v2<-s2*xx/det;v12<--s2*xz/det;crit<-qt(.975,df)
 F<-pmax(0,(b1*xy+b2*zy)/2)/s2
 list(mesures=setNames(list(a_mesure(b1,sqrt(v1),crit),a_mesure(b2,sqrt(v2),crit),
  a_mesure(b1+b2,sqrt(v1+v2+2*v12),crit),a_mesure(b1-b2,sqrt(v1+v2-2*v12),crit)),METHODES_B$MC16),
  aux=list(VIF_moyen=mean(xx*zz/det),VIF_population=1/(1-p$rho^2),rejet_F_joint=mean(F>qf(.95,2,df)),rejet_F_theorie=if(p$b==0).05 else NA_real_))
}
# MC17 : deux groupes équilibrés, X normal dans chacun ; pentes beta±delta.
# Variance résiduelle commune, écarts de pente testés dans un modèle avec interaction.
b17<-function(p,B){
 n<-p$n
 groupe<-function(b){x<-matrix(rnorm(n*B),n);y<-b*x+matrix(rnorm(n*B),n)
  b_reg(b_center(y),b_center(x),n-2L)}
 g1<-groupe(p$beta-p$delta);g2<-groupe(p$beta+p$delta)
 df<-2*n-4L;rss<-g1$rss+g2$rss;s2<-rss/df
 v1<-s2/g1$xx;v2<-s2/g2$xx;c<-qt(.975,df)
 gA<-a_mesure(g1$b,sqrt(v1),c);gB<-a_mesure(g2$b,sqrt(v2),c)
 dif<-a_mesure(g2$b-g1$b,sqrt(v1+v2),c)
 commun<-(g1$b*g1$xx+g2$b*g2$xx)/(g1$xx+g2$xx)
 rss0<-rss+(g1$b-commun)^2*g1$xx+(g2$b-commun)^2*g2$xx
 add<-a_mesure(commun,sqrt(rss0/((df+1)*(g1$xx+g2$xx))),qt(.975,df+1))
 discord<-xor(b_rej(gA),b_rej(gB))
 list(mesures=setNames(list(add,gA,gB,dif),METHODES_B$MC17),
  aux=list(significativite_discordante=mean(discord),rejet_interaction=mean(b_rej(dif)),
   discordance_sans_interaction=mean(discord&!b_rej(dif))))
}
# MC18 : X, Z, erreurs ~ N(0,1) indépendants.
# M=a X+gamma Z+eM ; Y=.2 X+b M+gamma Z+eY.
# Delta/Sobel : approximation de 1er ordre, distincte du test conjoint.
b18<-function(p,B){
 n<-p$n;X<-matrix(rnorm(n*B),n);Z<-matrix(rnorm(n*B),n)
 M<-p$a*X+p$gamma*Z+matrix(rnorm(n*B),n)
 Y<-.2*X+p$b*M+p$gamma*Z+matrix(rnorm(n*B),n)
 x<-b_center(X);z<-b_center(Z);m<-b_center(M);y<-b_center(Y)
 aa<-b_reg(m,x,n-2L);bb<-b_reg(b_resid(y,x),b_resid(m,x),n-3L)
 a2<-b_reg(b_resid(m,z),b_resid(x,z),n-3L)
 zx<-b_resid(z,x);m2<-b_resid(b_resid(m,x),zx);y2<-b_resid(b_resid(y,x),zx)
 b2<-b_reg(y2,m2,n-4L)
 prod<-function(a,b)a_mesure(a$b*b$b,sqrt(b$b^2*a$se^2+a$b^2*b$se^2),qnorm(.975))
 conjoint<-function(a,b,da,db)mean(abs(a$b/a$se)>qt(.975,da)&abs(b$b/b$se)>qt(.975,db))
 list(mesures=setNames(list(prod(aa,bb),prod(a2,b2)),METHODES_B$MC18),
  aux=list(rejet_conjoint_brut=conjoint(aa,bb,n-2L,n-3L),rejet_conjoint_ajuste=conjoint(a2,b2,n-3L,n-4L)))
}
# MC19 : fidélité du score somme attribuable au facteur commun.
# Alpha sur covariance empirique. Oméga: moindres carrés hors diagonale,
# lambda positifs, variance unique non négative ; pas de pseudo-IC.
b19_sigma<-function(p){
 l<-if(p$profil=="Égal")rep(.65,p$k)else seq(.35,.85,length.out=p$k)
 psi<-1-l^2;S<-tcrossprod(l)+diag(psi)
 S[1,2]<-S[2,1]<-S[1,2]+p$local*sqrt(psi[1]*psi[2])
 list(lambda=l,psi=psi,S=S,cible=sum(l)^2/sum(S))
}
b19_ajuster<-function(S,tol=1e-7,maxit=150L){
 k<-dim(S)[1];B<-dim(S)[3];D<-matrix(0,k,B)
 for(i in seq_len(k))D[i,]<-S[i,i,]
 total<-apply(S,3,sum);upper<-sqrt(pmax(D,1e-15))*(1-1e-6)
 ini<-sqrt(pmax((total-colSums(D))/(k*(k-1)),1e-4))
 L<-pmin(matrix(rep(ini,each=k),k,B),upper)
 for(iter in seq_len(maxit)){
  old<-L
  for(i in seq_len(k)){
   Si<-matrix(S[i,,],k,B)
   den<-colSums(L^2)-L[i,]^2;num<-colSums(Si*L)-D[i,]*L[i,]
   L[i,]<-pmin(upper[i,],pmax(0,ifelse(den>1e-15,num/pmax(den,1e-15),0)))
  }
  diff<-apply(abs(L-old),2,max)
  if(max(diff)<=tol)break
 }
 variance<-colSums(L)^2+colSums(D-L^2)
 ok<-diff<=tol&variance>0&colSums(L^2)>0
 omega<-colSums(L)^2/variance;omega[!ok]<-NA_real_
 alpha<-k/(k-1)*(1-colSums(D)/total);alpha[!is.finite(alpha)|total<=0]<-NA_real_
 err<-rep(0,B)
 for(i in seq_len(k-1L))for(j in (i+1L):k)
  err<-err+(S[i,j,]-L[i,]*L[j,])^2/pmax(D[i,]*D[j,],1e-15)
 srmr<-sqrt(err/(k*(k-1)/2));srmr[!ok]<-NA_real_
 list(alpha=alpha,omega=omega,ok=ok,frontiere=colSums(L<=1e-6|L>=upper-1e-6)>0,
  srmr=srmr,lambda=L)
}
b19<-function(p,B){
 n<-p$n;k<-p$k;pop<-b19_sigma(p);F<-matrix(rnorm(n*B),n)
 e1<-matrix(rnorm(n*B),n);items<-vector("list",k)
 for(i in seq_len(k)){
  e<-if(i==1L)e1 else if(i==2L)p$local*e1+sqrt(1-p$local^2)*matrix(rnorm(n*B),n) else matrix(rnorm(n*B),n)
  items[[i]]<-b_center(pop$lambda[i]*F+sqrt(pop$psi[i])*e)
 }
 S<-array(0,c(k,k,B))
 for(i in seq_len(k))for(j in i:k)S[i,j,]<-S[j,i,]<-colSums(items[[i]]*items[[j]])/(n-1)
 f<-b19_ajuster(S)
 noic<-function(v)data.frame(estimation=v,se=NA_real_,IC_inf=NA_real_,IC_sup=NA_real_)
 list(mesures=setNames(list(noic(f$alpha),noic(f$omega)),METHODES_B$MC19),
  aux=list(proportion_convergence=mean(f$ok),frontiere=mean(f$frontiere&f$ok),
   SRMR_hors_diagonale=if(any(f$ok))mean(f$srmr,na.rm=TRUE)else NA_real_))
}
# MC20 : méta-analyse à variance connue et effet commun, choix directionnel.
# Les études positives z > 1.96 sont toujours publiées ; les autres avec proba r.
b20<-function(p,B){
 se<-sqrt(2/p$n);x<-matrix(p$delta+se*rnorm(p$K*B),p$K)
 publie<-matrix(runif(p$K*B),p$K)<ifelse(x>qnorm(.975)*se,1,p$retention)
 k<-colSums(publie);mu<-colSums(x*publie)/pmax(k,1);mu[k==0]<-NA_real_
 list(mesures=setNames(list(a_mesure(colMeans(x),se/sqrt(p$K),qnorm(.975)),
  a_mesure(mu,se/sqrt(pmax(k,1)),qnorm(.975))),METHODES_B$MC20),
  aux=list(proportion_publiee=mean(k/p$K),nb_etudes_publiees=mean(k),aucune_publication=mean(k==0)))
}
theorie_b<-function(p){
 m<-METHODES_B[[p$id]];k<-length(m);moy<-cov<-rej<-limite<-rep(NA_real_,k)
 cible<-switch(p$id,MC16=c(p$b,p$b,2*p$b,0),MC17=c(p$beta,p$beta-p$delta,p$beta+p$delta,2*p$delta),
   MC18=rep(p$a*p$b,k),MC19=rep(b19_sigma(p)$cible,k),MC20=rep(p$delta,k))
 if(p$id=="MC16"){moy<-cible;cov[]<-.95;rej[cible==0]<-.05}
 if(p$id=="MC17"){moy<-cible;cov[2:4]<-.95;if(p$delta==0)cov[1]<-.95;rej[cible==0&!is.na(cov)]<-.05}
 if(p$id=="MC18")moy<-c(p$a*(p$b+p$gamma^2/(1+p$gamma^2)),p$a*p$b)
 if(p$id=="MC19"){
  s<-b19_sigma(p)$S;f<-b19_ajuster(array(s,c(p$k,p$k,1L)));limite<-c(f$alpha,f$omega)
 }
 if(p$id=="MC20"){
  s<-sqrt(2/p$n);u<-qnorm(.975)-p$delta/s
  prob<-p$retention+(1-p$retention)*pnorm(u,lower.tail=FALSE)
  moy<-c(p$delta,p$delta+s*(1-p$retention)*dnorm(u)/prob)
  cov[1]<-.95
  t<-p$delta*sqrt(p$K)/s
  rej[1]<-pnorm(-qnorm(.975)-t)+pnorm(t-qnorm(.975))
  if(p$retention==1){cov[2]<-cov[1];rej[2]<-rej[1]}
 }
 data.frame(methode=m,cible=cible,moyenne_theorie=moy,couverture_theorie=cov,rejet_theorie=rej,
  limite_population=limite,stringsAsFactors=FALSE)
}
bilan_b<-function(mesures,ref){
 do.call(rbind,lapply(seq_along(mesures),function(i){
  d<-mesures[[i]];v<-is.finite(d$estimation);x<-d$estimation[v];n<-length(x)
  stopifnot(n>=2L)
  ic<-v&is.finite(d$IC_inf)&is.finite(d$IC_sup);ni<-sum(ic);cible<-ref$cible[i]
  cov<-if(ni)mean(d$IC_inf[ic]<=cible&d$IC_sup[ic]>=cible)else NA_real_
  rej<-if(ni)mean(d$IC_inf[ic]>0|d$IC_sup[ic]<0)else NA_real_
  data.frame(methode=names(mesures)[i],cible=cible,moyenne=mean(x),biais=mean(x)-cible,
   ecart_type=sd(x),MCSE_moyenne=sd(x)/sqrt(n),RMSE=sqrt(mean((x-cible)^2)),
   couverture=cov,MCSE_couverture=if(ni)sqrt(cov*(1-cov)/ni)else NA_real_,
   taux_rejet=rej,MCSE_rejet=if(ni)sqrt(rej*(1-rej)/ni)else NA_real_,
   erreur_standard_moyenne=if(ni)mean(d$se[ic])else NA_real_,
   largeur_moyenne=if(ni)mean(d$IC_sup[ic]-d$IC_inf[ic])else NA_real_,
   nb_valides=n,nb_invalides=nrow(d)-n,nb_IC_valides=ni,stringsAsFactors=FALSE)
 }))
}
executer_b<-function(p,B,seed,production=FALSE,progress=NULL){
 p<-revalider_b(p);choix(B,if(isTRUE(production))PROD_B_B[[p$id]]else B_B,"répétitions")
 t0<-proc.time()[["elapsed"]];ref<-theorie_b(p)
 f<-switch(p$id,MC16=b16,MC17=b17,MC18=b18,MC19=b19,MC20=b20)
 a<-avec_graine(seed,function(){
  pas<-if(p$id=="MC19")100L else 250L
  tailles<-rep(pas,ceiling(B/pas));tailles[length(tailles)]<-B-sum(head(tailles,-1))
  z<-vector("list",length(tailles))
  for(i in seq_along(tailles)){z[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))}
  meth<-METHODES_B[[p$id]];mesures<-setNames(lapply(meth,function(k)do.call(rbind,lapply(z,function(a)a$mesures[[k]]))),meth)
  aux<-lapply(names(z[[1]]$aux),function(k){
   v<-vapply(z,function(x)x$aux[[k]],numeric(1));if(all(is.na(v)))NA_real_ else weighted.mean(v,if(k=="SRMR_hors_diagonale")tailles*vapply(z,function(x)x$aux$proportion_convergence,numeric(1))else tailles,na.rm=TRUE)
  });names(aux)<-names(z[[1]]$aux)
  list(table=bilan_b(mesures,ref),mesures=mesures,aux=aux)
 })
 c(a,list(plan=p,B=B,seed=seed,ref=ref,secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_b<-function(ans){
 p<-ans$plan;meta<-data.frame(experience=p$id,repetitions=ans$B,graine=ans$seed,prediction=ans$prediction,stringsAsFactors=FALSE)
 for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
 for(k in names(ans$aux))meta[[k]]<-ans$aux[[k]]
 t<-ans$table;r<-ans$ref[match(t$methode,ans$ref$methode),,drop=FALSE]
 cbind(meta[rep(1,nrow(t)),,drop=FALSE],t,r[,setdiff(names(r),c("methode","cible")),drop=FALSE])
}
exporter_detail_b<-function(ans){
 do.call(rbind,lapply(seq_along(ans$mesures),function(i){
  d<-ans$mesures[[i]];cbind(data.frame(experience=ans$plan$id,graine=ans$seed,repetition=seq_len(nrow(d)),
  methode=names(ans$mesures)[i],cible=ans$ref$cible[i]),d)
 }))
}
calibrer_b<-function(r){
 okm<-is.na(r$moyenne_theorie)|abs(r$moyenne-r$moyenne_theorie)<=6*r$MCSE_moyenne+1e-12
 prop<-function(x,p,n){
  ok<-!is.na(p);out<-rep(TRUE,length(x));stopifnot(all(n[ok]>0))
  out[ok]<-x[ok]*n[ok]>=qbinom(1e-9,n[ok],p[ok])-1e-7&x[ok]*n[ok]<=qbinom(1-1e-9,n[ok],p[ok])+1e-7
  out
 }
 data.frame(moyenne_testee=!is.na(r$moyenne_theorie),moyenne_ok=okm,
  couverture_testee=!is.na(r$couverture_theorie),couverture_ok=prop(r$couverture,r$couverture_theorie,r$nb_IC_valides),
  rejet_teste=!is.na(r$rejet_theorie),rejet_ok=prop(r$taux_rejet,r$rejet_theorie,r$nb_IC_valides))
}
