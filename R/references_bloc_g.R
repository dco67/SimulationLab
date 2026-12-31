lire_refs_g<-function(root="."){
 f<-file.path(root,"data","bloc_g",paste0(IDS_G,"_reference.csv"))
 if(!any(file.exists(f)))return(setNames(vector("list",length(IDS_G)),IDS_G))
 stopifnot(all(file.exists(f)))
 setNames(lapply(seq_along(IDS_G),function(i){
  id<-IDS_G[i];a<-read.csv(f[i],fileEncoding="UTF-8",stringsAsFactors=FALSE,check.names=FALSE)
  plans<-plans_g(id);cles<-setdiff(names(plans[[1]]),"id")
  stopifnot(nrow(a)==length(plans)*length(METHODES_G[[id]]),all(a$experience==id),
    all(a$repetitions==PROD_B_G[[id]]),all(c(cles,"methode","graine","moyenne","RMSE","couverture","taux_rejet","validite")%in%names(a)),
    !anyDuplicated(a[c(cles,"methode")]),all(a$nb_valides+a$nb_invalides==a$repetitions))
  for(p in plans)stopifnot(nrow(ref_g_condition(p,setNames(list(a),id)))==length(METHODES_G[[id]]))
  a
 }),IDS_G)
}
ref_g_condition<-function(p,refs){
 a<-refs[[p$id]];if(is.null(a))return(NULL)
 ok<-rep(TRUE,nrow(a))
 for(k in setdiff(names(p),"id")){
  x<-a[[k]];v<-p[[k]];egal<-if(is.numeric(v))abs(x-v)<1e-10 else x==v
  ok<-ok&!is.na(x)&egal
 }
 a<-a[ok,,drop=FALSE];m<-METHODES_G[[p$id]]
 stopifnot(nrow(a)==length(m),setequal(a$methode,m))
 a[match(m,a$methode),,drop=FALSE]
}
exporter_g_interactif<-function(a){
 r<-exporter_g(a);camp<-a$campagne
 if(!is.null(camp)){
  camp<-camp[match(r$methode,camp$methode),,drop=FALSE]
  for(k in c("moyenne","biais","RMSE","mediane","erreur_abs_mediane","couverture","couverture_toutes","largeur_moyenne","taux_rejet","nonborne","ess","retention","tau2_moyenne","auc","brier","cal_int","cal_slope","validite_IC","validite","nb_valides","nb_IC_valides","repetitions","graine"))
   r[[paste0("reference_",k)]]<-camp[[k]]
 }
 r
}
