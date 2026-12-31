# Les résultats de production restent distincts de la simulation interactive.
lire_refs_b<-function(root="."){
  d<-file.path(root,"data","bloc_b")
  f<-file.path(d,paste0(IDS_B,"_reference.csv"))
  if(!any(file.exists(f)))return(setNames(vector("list",length(IDS_B)),IDS_B))
  stopifnot(all(file.exists(f)))
  setNames(lapply(seq_along(IDS_B),function(i){
    id<-IDS_B[i];a<-read.csv(f[i],fileEncoding="UTF-8",stringsAsFactors=FALSE,check.names=FALSE)
    plans<-plans_b(id);cles<-setdiff(names(plans[[1]]),c("id","cible"))
    stopifnot(nrow(a)==length(plans)*length(METHODES_B[[id]]),all(a$experience==id),
      all(a$repetitions==PROD_B_B[[id]]),all(c(cles,"methode","graine","moyenne","RMSE","couverture","taux_rejet")%in%names(a)),
      !anyDuplicated(a[c(cles,"methode")]))
    for(p in plans)stopifnot(nrow(ref_b_condition(p,setNames(list(a),id)))==length(METHODES_B[[id]]))
    a
  }),IDS_B)
}
ref_b_condition<-function(p,refs){
  a<-refs[[p$id]];if(is.null(a))return(NULL)
  ok<-rep(TRUE,nrow(a))
  for(k in setdiff(names(p),c("id","cible"))){
    x<-a[[k]];v<-p[[k]]
    egal<-if(is.numeric(v))abs(x-v)<1e-10 else x==v
    ok<-ok&!is.na(x)&egal
  }
  a<-a[ok,,drop=FALSE];m<-METHODES_B[[p$id]]
  stopifnot(nrow(a)==length(m),setequal(a$methode,m))
  a[match(m,a$methode),,drop=FALSE]
}
exporter_b_interactif<-function(ans){
  r<-exporter_b(ans);camp<-ans$campagne
  if(!is.null(camp)){
    camp<-camp[match(r$methode,camp$methode),,drop=FALSE]
    for(k in c("moyenne","RMSE","couverture","taux_rejet","nb_valides","nb_invalides","repetitions","graine"))
      r[[paste0("reference_",k)]]<-camp[[k]]
  }
  r
}
