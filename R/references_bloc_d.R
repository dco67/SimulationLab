lire_refs_d<-function(root="."){
 f<-file.path(root,"data","bloc_d",paste0(IDS_D,"_reference.csv"))
 if(!any(file.exists(f)))return(setNames(vector("list",length(IDS_D)),IDS_D))
 stopifnot(all(file.exists(f)))
 setNames(lapply(seq_along(IDS_D),function(i){
  id<-IDS_D[i];a<-read.csv(f[i],fileEncoding="UTF-8",stringsAsFactors=FALSE,check.names=FALSE)
  plans<-plans_d(id);cles<-setdiff(names(plans[[1]]),"id")
  stopifnot(nrow(a)==length(plans)*length(METHODES_D[[id]]),all(a$experience==id),
    all(a$repetitions==PROD_B_D[[id]]),all(c(cles,"methode","graine","moyenne","RMSE","couverture","taux_decision","validite")%in%names(a)),
    !anyDuplicated(a[c(cles,"methode")]),all(a$nb_valides+a$nb_invalides==a$repetitions))
  for(p in plans)stopifnot(nrow(ref_d_condition(p,setNames(list(a),id)))==length(METHODES_D[[id]]))
  a
 }),IDS_D)
}
ref_d_condition<-function(p,refs){
 a<-refs[[p$id]];if(is.null(a))return(NULL)
 ok<-rep(TRUE,nrow(a))
 for(k in setdiff(names(p),"id")){
  x<-a[[k]];v<-p[[k]];egal<-if(is.numeric(v))abs(x-v)<1e-10 else x==v
  ok<-ok&!is.na(x)&egal
 }
 a<-a[ok,,drop=FALSE];m<-METHODES_D[[p$id]]
 stopifnot(nrow(a)==length(m),setequal(a$methode,m))
 a[match(m,a$methode),,drop=FALSE]
}
exporter_d_interactif<-function(a){
 r<-exporter_d(a);camp<-a$campagne
 if(!is.null(camp)){
  camp<-camp[match(r$methode,camp$methode),,drop=FALSE]
  for(k in c("moyenne","RMSE","couverture","couverture_future","taux_decision","validite","nb_valides","nb_IC_valides","repetitions","graine"))
   r[[paste0("reference_",k)]]<-camp[[k]]
 }
 r
}
