lire_refs_e<-function(root="."){
 f<-file.path(root,"data","bloc_e",paste0(IDS_E,"_reference.csv"))
 if(!any(file.exists(f)))return(setNames(vector("list",length(IDS_E)),IDS_E))
 stopifnot(all(file.exists(f)))
 setNames(lapply(seq_along(IDS_E),function(i){
  id<-IDS_E[i];a<-read.csv(f[i],fileEncoding="UTF-8",stringsAsFactors=FALSE,check.names=FALSE)
  plans<-plans_e(id);cles<-setdiff(names(plans[[1]]),"id")
  stopifnot(nrow(a)==length(plans)*length(METHODES_E[[id]]),all(a$experience==id),
    all(a$repetitions==PROD_B_E[[id]]),all(c(cles,"methode","graine","moyenne","RMSE","couverture","correct","validite")%in%names(a)),
    !anyDuplicated(a[c(cles,"methode")]),all(a$nb_valides+a$nb_invalides==a$repetitions))
  for(p in plans)stopifnot(nrow(ref_e_condition(p,setNames(list(a),id)))==length(METHODES_E[[id]]))
  a
 }),IDS_E)
}
ref_e_condition<-function(p,refs){
 a<-refs[[p$id]];if(is.null(a))return(NULL)
 ok<-rep(TRUE,nrow(a))
 for(k in setdiff(names(p),"id")){
  x<-a[[k]];v<-p[[k]];egal<-if(is.numeric(v))abs(x-v)<1e-10 else x==v
  ok<-ok&!is.na(x)&egal
 }
 a<-a[ok,,drop=FALSE];m<-METHODES_E[[p$id]]
 stopifnot(nrow(a)==length(m),setequal(a$methode,m))
 a[match(m,a$methode),,drop=FALSE]
}
exporter_e_interactif<-function(a){
 r<-exporter_e(a);camp<-a$campagne
 if(!is.null(camp)){
  camp<-camp[match(r$methode,camp$methode),,drop=FALSE]
  for(k in c("moyenne","biais","RMSE","couverture","largeur_moyenne","sous","sur","correct_toutes","borne","convergence","correct","validite","nb_valides","nb_IC_valides","repetitions","graine"))
   r[[paste0("reference_",k)]]<-camp[[k]]
 }
 r
}
