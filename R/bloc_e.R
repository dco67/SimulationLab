# Psychométrie et analyse multivariée. R de base ; les paramètres de mesure fixés sont explicites.
NOMS_E<-c(MC31="Nombre de facteurs à retenir",MC32="Indicateurs ordinaux",MC33="Invariance de mesure",
 MC34="Classes et profils latents",MC35="Stabilité des coefficients en SEM")
IDS_E<-names(NOMS_E);B_E<-c(100L,200L,500L)
PROD_B_E<-setNames(c(2000L,1000L,20000L,500L,10000L),IDS_E)
N_E<-list(MC31=c(100,300,800),MC32=c(100,300,1000),MC33=c(50,200,500),MC34=c(100,300,600),MC35=c(100,300,1000))
E_PARAMS<-list(MC31=list(k=c(1,2,3),lambda=c(.45,.75)),
 MC32=list(categories=c(2,5),profil=c("Équilibré","Asymétrique"),rho=c(0,.4,.8)),
 MC33=list(violation=c(0,.3,.6),delta=c(0,.4)),
 MC34=list(population=c("Normale indépendante","Normale corrélée","Deux profils")),
 MC35=list(lambda=c(.45,.8),complexite=c(1,3)))
METHODES_E<-list(MC31=c("Kaiser (ACP)","Analyse parallèle (ACP, 95e centile)","MAP de Velicer (ACP)"),
 MC32=c("Pearson des scores ordinaux","Polychorique en deux étapes"),
 MC33=c("Scalaire imposée (6 items)","Scalaire partielle (3 ancres connues)"),
 MC34=c("Choix par AIC","Choix par BIC"),
 MC35=c("Régression sur scores composites","SEM à mesure fixée (moments corrigés)","Facteurs vrais (oracle)"))
plan_e<-function(id,n,...){
 choix(id,IDS_E,"expérience");choix(n,N_E[[id]],"effectif")
 a<-list(...);spec<-E_PARAMS[[id]];stopifnot(identical(names(a),names(spec)))
 for(k in names(spec))choix(a[[k]],spec[[k]],k)
 c(list(id=id,n=as.integer(n)),a)
}
revalider_e<-function(p)do.call(plan_e,p)
plans_e<-function(id){
 choix(id,IDS_E,"expérience")
 g<-do.call(expand.grid,c(list(n=N_E[[id]]),E_PARAMS[[id]],list(stringsAsFactors=FALSE)))
 lapply(seq_len(nrow(g)),function(i)do.call(plan_e,c(list(id=id),as.list(g[i,,drop=FALSE]))))
}
e_mes<-function(est,lo=NA_real_,hi=NA_real_,borne=NA,convergence=NA){
 data.frame(estimation=est,IC_inf=lo,IC_sup=hi,borne=borne,convergence=convergence)
}
e_ci<-function(est,se)e_mes(est,est-qnorm(.975)*se,est+qnorm(.975)*se)
# MC31 : 12 indicateurs standards, facteurs orthogonaux, structure simple.
# ACP : Kaiser, analyse parallèle par centile de valeurs propres nulles, MAP original (carrés).
e31_pa<-local({
 cache<-new.env(parent=emptyenv())
 function(n){
  key<-as.character(n)
  if(!exists(key,envir=cache,inherits=FALSE)){
   vals<-avec_graine(20263100L+as.integer(n),function(){
    replicate(300L,eigen(cor(matrix(rnorm(n*12),n,12)),symmetric=TRUE,only.values=TRUE)$values)
   })
   assign(key,apply(vals,1,quantile,probs=.95,names=FALSE,type=7),envir=cache)
  }
  get(key,envir=cache,inherits=FALSE)
 }
})
e31_rules<-function(R,pa){
 d<-eigen(R,symmetric=TRUE);v<-d$values;U<-d$vectors
 ka<-sum(v>1)
 # Rétention séquentielle : arrêter au premier échec dans l'ordre des valeurs propres.
 ap<-sum(cumprod(as.integer(v>pa)))
 # MAP original ; borne de 0 à 6 composantes, annoncée dans l'interface.
 z<-R;map<-numeric(7L)
 for(k in 0:6){
  if(k>0)z<-z-v[k]*tcrossprod(U[,k])
  if(any(diag(z)<=1e-12)){map[k+1L]<-Inf;next}
  rr<-cov2cor(z);map[k+1L]<-mean(rr[row(rr)!=col(rr)]^2)
 }
 c(ka,ap,which.min(map)-1L)
}
e31<-function(p,B,pa){
 n<-p$n;group<-rep(seq_len(p$k),each=12/p$k)
 ans<-vapply(seq_len(B),function(i){
  F<-matrix(rnorm(n*p$k),n,p$k);X<-p$lambda*F[,group,drop=FALSE]+sqrt(1-p$lambda^2)*matrix(rnorm(n*12),n,12)
  e31_rules(cor(X),pa)
 },numeric(3))
 lapply(1:3,function(i)e_mes(ans[i,]))
}
# MC32 : polychorique à deux étapes. Seuils des marges empiriques ;
# probabilités bivariées via intégration conditionnelle, quadrature Gauss–Legendre fixe.
e32_quad<-local({
 k<-32L;i<-seq_len(k-1);off<-i/sqrt(4*i^2-1);J<-matrix(0,k,k)
 J[cbind(i,i+1)]<-off;J[cbind(i+1,i)]<-off
 d<-eigen(J,symmetric=TRUE)
 list(nodes=(d$values+1)/2,weights=d$vectors[1,]^2)
})
e32_prob<-function(px,py,rho){
 nx<-length(px);ny<-length(py);w<-e32_quad$weights
 u<-c(0,cumsum(px));u[length(u)]<-1
 grid<-outer(px,e32_quad$nodes)+u[seq_len(nx)];z<-qnorm(grid)
 ty<-qnorm(c(0,head(cumsum(py),-1),1))
 h<-outer(as.vector(z),ty,function(z,t)(t-rho*z)/sqrt(1-rho^2))
 F<-matrix(pnorm(h),nrow(h),ncol(h));V<-F[,-1,drop=FALSE]-F[,-ncol(F),drop=FALSE]
 out<-vapply(seq_len(ny),function(j)px*rowSums(sweep(matrix(V[,j],nx,length(w)),2,w,"*")),numeric(nx))
 matrix(out,nx,ny)
}
e32_poly<-function(tab){
 tab<-tab[rowSums(tab)>0,colSums(tab)>0,drop=FALSE]
 if(nrow(tab)<2||ncol(tab)<2)return(NA_real_)
 px<-rowSums(tab)/sum(tab);py<-colSums(tab)/sum(tab)
 obj<-function(r)-sum(tab*log(pmax(e32_prob(px,py,r),1e-15)))
 # La limite est visible dans le bilan ; aucune estimation n'est artificiellement portée à 1.
 optimize(obj,c(-.98,.98),tol=1e-5)$minimum
}
e32_thresholds<-function(p){
 pr<-if(p$profil=="Équilibré")rep(1/p$categories,p$categories)else if(p$categories==2)c(.85,.15)else c(.55,.20,.12,.08,.05)
 qnorm(head(cumsum(pr),-1))
}
e32<-function(p,B){
 n<-p$n;cut<-e32_thresholds(p)
 ans<-vapply(seq_len(B),function(i){
  x<-rnorm(n);y<-p$rho*x+sqrt(1-p$rho^2)*rnorm(n)
  X<-findInterval(x,cut)+1L;Y<-findInterval(y,cut)+1L
  tab<-matrix(tabulate(X+p$categories*(Y-1L),nbins=p$categories^2),p$categories)
  pe<-if(sd(X)>0&&sd(Y)>0)cor(X,Y)else NA_real_
  c(pe,e32_poly(tab))
 },numeric(2))
 list(e_mes(ans[1,]),e_mes(ans[2,],borne=abs(ans[2,])>=.975))
}
# MC33 : modèle de mesure normal congeneric ; charges et covariance IDENTIQUES, connues.
# Différences des moyennes observées simulées exactement ; GLS scalaire complet/partiel.
e33_model<-function(p){
 L<-c(.65,.75,.85,.70,.80,.65);S<-tcrossprod(L)+diag(1-L^2)
 b<-c(rep(0,3),rep(p$violation,3));list(L=L,S=S,b=b)
}
e33_gls<-function(d,n,L,S,ix){
 l<-L[ix];w<-solve(S[ix,ix,drop=FALSE],l);den<-sum(l*w)
 e_ci(as.numeric(crossprod(w,d[ix,,drop=FALSE]))/den,sqrt(2/n/den))
}
e33<-function(p,B){
 m<-e33_model(p)
 d<-p$delta*m$L+m$b+sqrt(2/p$n)*(t(chol(m$S))%*%matrix(rnorm(6*B),6,B))
 list(e33_gls(d,p$n,m$L,m$S,1:6),e33_gls(d,p$n,m$L,m$S,1:3))
}
# MC34 : LPA de 3 variables ; K=1 ou 2, variances diagonales communes aux classes.
# Deux classes ajustées par EM à trois départs déterministes ; optimum local possible.
e34_logdens<-function(X,mu,v,w){
 n<-nrow(X);k<-nrow(mu);d<-ncol(X)
 out<-vapply(seq_len(k),function(j)log(w[j])-.5*(d*log(2*pi)+sum(log(v))+rowSums(sweep(sweep(X,2,mu[j,])^2,2,v,"/"))),numeric(n))
 matrix(out,n,k)
}
e34_lse<-function(l){
 if(ncol(l)==1L)return(list(ll=sum(l),r=matrix(1,nrow(l),1)))
 stopifnot(ncol(l)==2L)
 mx<-pmax(l[,1],l[,2]);a<-exp(l[,1]-mx);b<-exp(l[,2]-mx);s<-a+b
 list(ll=sum(mx+log(s)),r=cbind(a/s,b/s))
}
e34_em<-function(X,g,maxit=200L,tol=1e-6){
 n<-nrow(X);d<-ncol(X)
 if(length(unique(g))<2)return(list(ok=FALSE,ll=NA_real_))
 mu<-rbind(colMeans(X[g==1,,drop=FALSE]),colMeans(X[g==2,,drop=FALSE]))
 w<-tabulate(g,2)/n;v<-pmax(colMeans((X-mu[g,,drop=FALSE])^2),1e-4)
 prev<--Inf
 for(i in seq_len(maxit)){
  a<-e34_lse(e34_logdens(X,mu,v,w))
  if(!is.finite(a$ll))break
  if(i>1&&abs(a$ll-prev)<=tol*(1+abs(prev)))return(list(ok=TRUE,ll=a$ll))
  prev<-a$ll;nk<-colSums(a$r)
  if(any(nk<1e-6*n))break
  w<-nk/n;mu<-crossprod(a$r,X)/nk
  v<-pmax(colMeans(X^2)-as.numeric(crossprod(w,mu^2)),1e-4)
 }
 list(ok=FALSE,ll=NA_real_)
}
e34_fit<-function(X){
 n<-nrow(X);d<-ncol(X);mu<-matrix(colMeans(X),1,d)
 v<-pmax(colMeans(sweep(X,2,mu[1,])^2),1e-4)
 l1<-e34_lse(e34_logdens(X,mu,v,1))$ll
 pc<-as.numeric(b_center(X)%*%eigen(cov(X),symmetric=TRUE)$vectors[,1])
 z<-list(pc,X[,1],X[,2])
 fits<-lapply(z,function(a)e34_em(X,ifelse(a>median(a),2L,1L)))
 ok<-vapply(fits,function(a)a$ok,logical(1))
 if(!any(ok))return(c(NA_real_,NA_real_,0))
 l2<-max(l1,vapply(fits[ok],function(a)a$ll,numeric(1))) # le modèle 1 est imbriqué (classes identiques).
 pars<-c(2*d,3*d+1) # moyennes, 3 variances communes, proportion libre
 ll<-c(l1,l2);c(which.min(-2*ll+2*pars),which.min(-2*ll+log(n)*pars),1)
}
e34_data<-function(p){
 n<-p$n;X<-matrix(rnorm(n*3),n,3)
 if(p$population=="Normale corrélée")X<-X%*%chol(matrix(.7,3,3)+diag(.3,3))
 if(p$population=="Deux profils")X<-X+.85*sample(c(-1,1),n,replace=TRUE)
 X
}
e34<-function(p,B){
 a<-vapply(seq_len(B),function(i)e34_fit(e34_data(p)),numeric(3))
 list(e_mes(a[1,],convergence=a[3,]==1),e_mes(a[2,],convergence=a[3,]==1))
}
# MC35 : facteurs normaux ; 1 ou 3 prédicteurs corrélés, 3 indicateurs par facteur.
# Les composites sont exactement leurs moyennes, simulées directement ; mise à l'échelle par lambda connue.
# Méthode des moments SEM : covariance composites - variance d'erreur connue.
e35_model<-function(p){
 k<-as.integer(p$complexite);P<-matrix(.3,k,k)+diag(.7,k);b<-c(.3,rep(.2,k-1))
 list(P=P,b=b,erreur=(1-p$lambda^2)/(3*p$lambda^2),sigma=sqrt(1-as.numeric(crossprod(b,P%*%b))))
}
e35_beta<-function(S,k,require_pd=FALSE){
 if(require_pd&&inherits(try(chol(S),silent=TRUE),"try-error"))return(NA_real_)
 tryCatch(as.numeric(solve(S[seq_len(k),seq_len(k),drop=FALSE],S[seq_len(k),k+1]))[1],error=function(e)NA_real_)
}
e35_fit<-function(F,C,erreur){
 k<-ncol(F)-1L;Sc<-cov(C);Sf<-cov(F)
 c(e35_beta(Sc,k),e35_beta(Sc-diag(erreur,k+1),k,TRUE),e35_beta(Sf,k))
}
e35<-function(p,B){
 m<-e35_model(p);n<-p$n;k<-as.integer(p$complexite)
 a<-vapply(seq_len(B),function(i){
  X<-matrix(rnorm(n*k),n,k)%*%chol(m$P)
  Y<-as.numeric(X%*%m$b)+m$sigma*rnorm(n);F<-cbind(X,Y)
  C<-F+sqrt(m$erreur)*matrix(rnorm(n*(k+1)),n,k+1)
  e35_fit(F,C,m$erreur)
 },numeric(3))
 lapply(1:3,function(i)e_mes(a[i,]))
}
theorie_e<-function(p){
 k<-length(METHODES_E[[p$id]])
 cible<-switch(p$id,MC31=p$k,MC32=p$rho,MC33=p$delta,MC34=if(p$population=="Deux profils")2 else 1,MC35=.3)
 r<-data.frame(methode=METHODES_E[[p$id]],cible=rep(cible,k),moyenne_theorie=rep(NA_real_,k),couverture_theorie=rep(NA_real_,k))
 if(p$id=="MC33"){
  m<-e33_model(p);ix<-list(1:6,1:3)
  for(i in 1:2){
   j<-ix[[i]];l<-m$L[j];w<-solve(m$S[j,j,drop=FALSE],l);den<-sum(w*l)
   mu<-p$delta+sum(w*m$b[j])/den;se<-sqrt(2/p$n/den);h<-qnorm(.975)*se
   r$moyenne_theorie[i]<-mu;r$couverture_theorie[i]<-pnorm((cible+h-mu)/se)-pnorm((cible-h-mu)/se)
  }
 }
 if(p$id=="MC35"){
  m<-e35_model(p)
  r$moyenne_theorie[c(1,3)]<-c(as.numeric(solve(m$P+diag(m$erreur,nrow(m$P)),m$P%*%m$b))[1],.3)
 }
 r
}
bilan_e<-function(ms,ref,id){
 compte<-id%in%c("MC31","MC34")
 do.call(rbind,lapply(seq_along(ms),function(i){
  d<-ms[[i]];ok<-is.finite(d$estimation);x<-d$estimation[ok];n<-length(x);B<-nrow(d)
  ic<-ok&is.finite(d$IC_inf)&is.finite(d$IC_sup);ni<-sum(ic);t<-ref$cible[i]
  data.frame(methode=names(ms)[i],cible=t,moyenne=if(n)mean(x)else NA_real_,biais=if(n)mean(x)-t else NA_real_,
   RMSE=if(n)sqrt(mean((x-t)^2))else NA_real_,MCSE_moyenne=if(n>1)sd(x)/sqrt(n)else NA_real_,
   couverture=if(ni)mean(d$IC_inf[ic]<=t&d$IC_sup[ic]>=t)else NA_real_,
   largeur_moyenne=if(ni)mean(d$IC_sup[ic]-d$IC_inf[ic])else NA_real_,
   correct=if(compte&&n)mean(x==t)else NA_real_,sous=if(compte&&n)mean(x<t)else NA_real_,
   sur=if(compte&&n)mean(x>t)else NA_real_,correct_toutes=if(compte)sum(x==t)/B else NA_real_,
   borne=if(any(!is.na(d$borne)))mean(d$borne,na.rm=TRUE)else NA_real_,
   convergence=if(any(!is.na(d$convergence)))mean(d$convergence,na.rm=TRUE)else NA_real_,
   validite=n/B,nb_valides=n,nb_invalides=B-n,nb_IC_valides=ni)
 }))
}
executer_e<-function(p,B,seed,production=FALSE,progress=NULL){
 p<-revalider_e(p);choix(B,if(isTRUE(production))PROD_B_E[[p$id]]else B_E,"répétitions")
 t0<-proc.time()[["elapsed"]];ref<-theorie_e(p)
 pa<-if(p$id=="MC31")e31_pa(p$n)else NULL
 f<-switch(p$id,MC31=function(p,B)e31(p,B,pa),MC32=e32,MC33=e33,MC34=e34,MC35=e35)
 a<-avec_graine(seed,function(){
  pas<-if(p$id%in%c("MC32","MC34"))25L else 100L
  tailles<-rep(pas,ceiling(B/pas));tailles[length(tailles)]<-B-sum(head(tailles,-1))
  z<-vector("list",length(tailles))
  for(i in seq_along(tailles)){z[[i]]<-f(p,tailles[i]);if(!is.null(progress))progress(i/length(tailles))}
  ms<-setNames(lapply(seq_along(METHODES_E[[p$id]]),function(j)do.call(rbind,lapply(z,`[[`,j))),METHODES_E[[p$id]])
  list(table=bilan_e(ms,ref,p$id),mesures=ms)
 })
 c(a,list(plan=p,B=B,seed=seed,ref=ref,secondes=proc.time()[["elapsed"]]-t0,prediction=""))
}
exporter_e<-function(a){
 p<-a$plan;meta<-data.frame(experience=p$id,repetitions=a$B,graine=a$seed,prediction=a$prediction)
 for(k in setdiff(names(p),"id"))meta[[k]]<-p[[k]]
 cbind(meta[rep(1,nrow(a$table)),,drop=FALSE],a$table,a$ref[,setdiff(names(a$ref),names(a$table)),drop=FALSE])
}
exporter_detail_e<-function(a)do.call(rbind,lapply(seq_along(a$mesures),function(i){
 d<-a$mesures[[i]];cbind(data.frame(experience=a$plan$id,graine=a$seed,repetition=seq_len(nrow(d)),methode=names(a$mesures)[i],cible=a$ref$cible[i]),d)
}))
calibrer_e<-function(r){
 p<-r$moyenne_theorie
 ok<-is.na(p)|(is.finite(r$moyenne)&is.finite(r$MCSE_moyenne)&abs(r$moyenne-p)<=7*r$MCSE_moyenne+1e-12)
 p<-r$couverture_theorie;i<-!is.na(p);cov<-rep(TRUE,length(p));n<-r$nb_IC_valides
 cov[i]<-is.finite(r$couverture[i])&n[i]>0&r$couverture[i]*n[i]>=qbinom(1e-9,n[i],p[i])-1e-7&r$couverture[i]*n[i]<=qbinom(1-1e-9,n[i],p[i])+1e-7
 data.frame(moyenne=ok,couverture=cov)
}
