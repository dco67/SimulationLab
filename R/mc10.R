# MC10 : deux modèles linéaires préspécifiés, inclusion de prédicteurs bruit,
# validation croisée réellement hors échantillon et test indépendant.
N_OVER<-c(50L,100L,300L)
P_OVER<-c(3L,10L,20L,30L)
SIGNAL_OVER<-c(0,.3,.6)
NB_CHOIX_OVER<-c(50L,100L,250L)
K_OVER<-5L
NTEST_OVER<-200L
METHODES_OVER<-c("Modèle 3 prédicteurs","Modèle complet")
COULEURS_OVER<-setNames(c("#2878B5","#B64A51"),METHODES_OVER)
PREDICTIONS_OVER<-c("","Meilleur sur le test","Comparable","Moins bon sur le test")
plan_over<-function(n,nb_pred,signal){
  choix(n,N_OVER,"effectif d'entraînement");choix(nb_pred,P_OVER,"nombre de prédicteurs")
  choix(signal,SIGNAL_OVER,"signal")
  n<-as.integer(n);nb_pred<-as.integer(nb_pred)
  stopifnot(n%%K_OVER==0L,n*(K_OVER-1L)/K_OVER>nb_pred+2L)
  list(id="MC10",n=n,nb_pred=nb_pred,signal=signal,sigma2=1-signal,
    K=K_OVER,n_test=NTEST_OVER,n_signal=3L)
}
# Espérance de la MSE de resubstitution et du risque de prédiction
# pour OLS avec intercept, X ~ N_p(0,I) et modèle correctement spécifié.
risque_pop_over<-function(n,p,sigma2){
  sigma2*(1+1/n)*(1+p/(n-p-2))
}
reference_over<-function(p){
  k<-c(3L,p$nb_pred);m<-p$n*(p$K-1L)/p$K
  data.frame(methode=METHODES_OVER,nb_pred=k,
    train_theorie=p$sigma2*(p$n-k-1)/p$n,
    cv_theorie=risque_pop_over(m,k,p$sigma2),
    test_theorie=risque_pop_over(p$n,k,p$sigma2),stringsAsFactors=FALSE)
}
# X contient explicitement l'intercept et les p colonnes retenues.
ajuster_over<-function(X,y,Xtest,ytest,folds,beta,sigma2){
  fit<-lm.fit(X,y)
  stopifnot(fit$rank==ncol(X),all(is.finite(fit$coefficients)))
  mse_train<-mean(fit$residuals^2)
  mse_test<-mean((ytest-drop(Xtest%*%fit$coefficients))^2)
  risque<-sigma2+sum((fit$coefficients-beta)^2)
  # Aucune donnée du pli de validation n'entre dans son ajustement.
  pred<-rep(NA_real_,length(y))
  for(k in sort(unique(folds))){
    v<-folds==k
    f<-lm.fit(X[!v,,drop=FALSE],y[!v])
    stopifnot(f$rank==ncol(X),all(is.finite(f$coefficients)))
    pred[v]<-drop(X[v,,drop=FALSE]%*%f$coefficients)
  }
  stopifnot(all(is.finite(pred)))
  c(train=mse_train,cv=mean((y-pred)^2),test=mse_test,risque=risque)
}
calcul_over<-function(p,B,progress=NULL){
  n<-p$n;nt<-p$n_test;k<-p$nb_pred
  beta<-c(0,rep(sqrt(p$signal/3),3L),rep(0,k-3L))
  vals<-array(NA_real_,dim=c(B,2L,4L),
    dimnames=list(NULL,METHODES_OVER,c("train","cv","test","risque")))
  premier<-NULL
  for(i in seq_len(B)){
    X<-cbind(1,matrix(rnorm(n*k),nrow=n,ncol=k))
    y<-drop(X%*%beta)+rnorm(n,sd=sqrt(p$sigma2))
    Xt<-cbind(1,matrix(rnorm(nt*k),nrow=nt,ncol=k))
    yt<-drop(Xt%*%beta)+rnorm(nt,sd=sqrt(p$sigma2))
    folds<-sample(rep(seq_len(p$K),each=n/p$K))
    petit<-ajuster_over(X[,1:4,drop=FALSE],y,Xt[,1:4,drop=FALSE],yt,folds,beta[1:4],p$sigma2)
    grand<-if(k==3L)petit else ajuster_over(X,y,Xt,yt,folds,beta,p$sigma2)
    vals[i,1,]<-petit;vals[i,2,]<-grand
    if(i==1L){
      # Contrôle du premier échantillon contre un lm de référence.
      f<-lm(y~X[,-1,drop=FALSE])
      stopifnot(isTRUE(all.equal(unname(grand["train"]),mean(residuals(f)^2),tolerance=1e-10)))
      premier<-data.frame(methode=METHODES_OVER,train=c(petit["train"],grand["train"]),
        cv=c(petit["cv"],grand["cv"]),test=c(petit["test"],grand["test"]),
        risque=c(petit["risque"],grand["risque"]),row.names=NULL)
    }
    if(!is.null(progress)&&(i%%max(1L,B%/%10L)==0L||i==B))progress(i/B)
  }
  stopifnot(all(is.finite(vals)),all(vals>=0),
    all(vals[,2,"train"]<=vals[,1,"train"]+1e-10))
  if(k==3L)stopifnot(identical(unname(vals[,1,]),unname(vals[,2,])))
  # Sélection de deux modèles préspécifiés : égalité -> petit modèle.
  choix_train<-vals[,2,"train"]<vals[,1,"train"]-1e-12
  choix_cv<-vals[,2,"cv"]<vals[,1,"cv"]-1e-12
  test_train<-ifelse(choix_train,vals[,2,"test"],vals[,1,"test"])
  test_cv<-ifelse(choix_cv,vals[,2,"test"],vals[,1,"test"])
  sel<-data.frame(regle=c("Sur l'entraînement","Sur la validation croisée"),
    proportion_complet=c(mean(choix_train),mean(choix_cv)),
    MSE_test=c(mean(test_train),mean(test_cv)),
    MCSE_test=c(se_mc(test_train),se_mc(test_cv)),stringsAsFactors=FALSE)
  tab<-do.call(rbind,lapply(seq_along(METHODES_OVER),function(j){
    v<-vals[,j,]
    data.frame(methode=METHODES_OVER[j],
      train=mean(v[,"train"]),train_MCSE=se_mc(v[,"train"]),
      cv=mean(v[,"cv"]),cv_MCSE=se_mc(v[,"cv"]),
      test=mean(v[,"test"]),test_MCSE=se_mc(v[,"test"]),
      risque=mean(v[,"risque"]),risque_MCSE=se_mc(v[,"risque"]),
      ecart_test_train=mean(v[,"test"]-v[,"train"]),ecart_MCSE=se_mc(v[,"test"]-v[,"train"]),
      test_moins_risque=mean(v[,"test"]-v[,"risque"]),
      test_moins_risque_MCSE=se_mc(v[,"test"]-v[,"risque"]),
      stringsAsFactors=FALSE)
  }))
  detail<-data.frame(repetition=seq_len(B),
    train_petit=vals[,1,"train"],train_complet=vals[,2,"train"],
    cv_petit=vals[,1,"cv"],cv_complet=vals[,2,"cv"],
    test_petit=vals[,1,"test"],test_complet=vals[,2,"test"],
    risque_petit=vals[,1,"risque"],risque_complet=vals[,2,"risque"],
    complet_choisi_train=choix_train,complet_choisi_cv=choix_cv,
    test_selection_train=test_train,test_selection_cv=test_cv,stringsAsFactors=FALSE)
  list(table=tab,selections=sel,detail=detail,premier=premier,
    difference_test=mean(vals[,2,"test"]-vals[,1,"test"]),
    difference_test_MCSE=se_mc(vals[,2,"test"]-vals[,1,"test"]))
}
exporter_over<-function(ans,ref,prediction=""){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n_train=p$n,n_test=p$n_test,nb_pred_complet=p$nb_pred,
    R2_population=p$signal,sigma2=p$sigma2,plis=p$K,repetitions=ans$B,graine=ans$seed,
    prediction=prediction,difference_test=ans$difference_test,
    difference_test_MCSE=ans$difference_test_MCSE,stringsAsFactors=FALSE),
    ans$table,ref[,c("nb_pred","train_theorie","cv_theorie","test_theorie"),drop=FALSE])
}
exporter_over_selection<-function(ans){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n_train=p$n,n_test=p$n_test,nb_pred_complet=p$nb_pred,
    R2_population=p$signal,plis=p$K,repetitions=ans$B,graine=ans$seed,stringsAsFactors=FALSE),ans$selections)
}
exporter_over_detail<-function(ans){
  p<-ans$plan
  cbind(data.frame(experience=p$id,n_train=p$n,n_test=p$n_test,nb_pred_complet=p$nb_pred,
    R2_population=p$signal,plis=p$K,repetitions=ans$B,graine=ans$seed,stringsAsFactors=FALSE),ans$detail)
}
