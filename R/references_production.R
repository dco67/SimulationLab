# Campagne empirique indépendante des repères analytiques du moteur.
PROD_IDS <- sprintf("MC%02d",4:10)
PROD_FICHIERS <- setNames(paste0(PROD_IDS,"_reference.csv"),PROD_IDS)
PROD_CLES <- list(
  MC04=c(distribution="distribution",n="n",niveau_confiance="confiance"),
  MC05=c(distribution="distribution",n="n",reechantillonnages="Rboot"),
  MC06=c(n_par_groupe="n",effet_d="d",alpha="alpha"),
  MC07=c(nmax_par_groupe="nmax",analyses="K",effet_d="d"),
  MC08=c(n="n",a="a",beta="beta",gamma="gamma"),
  MC09=c(n="n",rho_latent="rho",fiabilite_X="Rx",fiabilite_Y="Ry"),
  MC10=c(n_train="n",nb_pred_complet="nb_pred",R2_population="signal"))
PROD_METRIQUES <- list(
  MC04=c("Couverture (%)"="couverture","Largeur moyenne"="largeur_moyenne"),
  MC05=c("Couverture (%)"="couverture","Largeur moyenne"="largeur_moyenne"),
  MC06=c("Taux de rejet (%)"="taux"),
  MC07=c("Taux de rejet (%)"="taux","Effectif moyen par groupe"="n_moyen_par_groupe"),
  MC08=c("Pente moyenne"="pente_moyenne","Corrélation moyenne"="correlation_moyenne","Taux de rejet (%)"="taux_rejet"),
  MC09=c("Corrélation moyenne"="moyenne","Écart-type"="ecart_type","RMSE latent"="RMSE_latent","Hors limites (%)"="hors_bornes","Taux de rejet (%)"="taux_rejet"),
  MC10=c("MSE entraînement"="train","MSE validation croisée"="cv","MSE test"="test","Risque exact"="risque"))
PROD_N <- c(MC04=108L,MC05=48L,MC06=84L,MC07=144L,MC08=108L,MC09=324L,MC10=72L)
PROD_B <- c(MC04=20000L,MC05=5000L,MC06=20000L,MC07=20000L,MC08=20000L,MC09=20000L,MC10=2000L)
lire_production <- function(root="."){
  setNames(lapply(PROD_IDS,function(id){
    a<-read.csv(file.path(root,"data","production",PROD_FICHIERS[[id]]),
        stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA"),fileEncoding="UTF-8")
    stopifnot(nrow(a)==PROD_N[[id]],all(a$experience==id),all(a$repetitions==PROD_B[[id]]),
      all(c(names(PROD_CLES[[id]]),unname(PROD_METRIQUES[[id]]),"methode","graine")%in%names(a)),
      !anyDuplicated(a[c(names(PROD_CLES[[id]]),"methode")]))
    a
  }),PROD_IDS)
}
production_condition<-function(p,prod){
  if(!p$id%in%PROD_IDS)return(NULL)
  a<-prod[[p$id]];cles<-PROD_CLES[[p$id]]
  ok<-rep(TRUE,nrow(a))
  for(k in names(cles)){
    v<-p[[cles[[k]]]];x<-a[[k]]
    stopifnot(length(v)==1L,!is.na(v))
    egal<-if(is.numeric(x))abs(x-as.numeric(v))<1e-10 else x==v
    ok<-ok & !is.na(x) & egal
  }
  a[ok,,drop=FALSE]
}
comparaison_production<-function(ans,prod){
  a<-production_condition(ans$plan,prod)
  if(is.null(a)||nrow(a)==0L)return(NULL)
  t<-ans$table;met<-PROD_METRIQUES[[ans$plan$id]]
  stopifnot(nrow(a)==nrow(t),setequal(a$methode,t$methode),all(unname(met)%in%names(t)))
  a<-a[match(t$methode,a$methode),,drop=FALSE]
  do.call(rbind,lapply(seq_len(nrow(t)),function(i){
    data.frame(methode=t$methode[i],indicateur=names(met),variable=unname(met),
       simulation=vapply(unname(met),function(k)t[[k]][i],numeric(1)),
       reference=vapply(unname(met),function(k)a[[k]][i],numeric(1)),
       repetitions_simulation=ans$B,repetitions_reference=a$repetitions[i],
       graine_simulation=ans$seed,graine_reference=a$graine[i],row.names=NULL,stringsAsFactors=FALSE)
  }))
}
production_panel<-function(ans,prod){
  id<-ans$plan$id
  if(!id%in%PROD_IDS)return(NULL)
  a<-comparaison_production(ans,prod)
  fmt<-function(v,percent)if(is.na(v))"Non définie"else
    if(percent)paste0(formatC(v*100,format="f",digits=2,decimal.mark=",")," %")else
      formatC(v,format="f",digits=3,decimal.mark=",")
  aide<-if(id=="MC05"){
    "La simulation de référence utilise 999 rééchantillonnages. Sélectionnez 999 et relancez pour comparer exactement la même configuration."
  } else if(id=="MC06"){
    "La simulation de référence couvre 10, 30, 50, 100, 200, 500 et 1 000 sujets par groupe. Les repères théoriques demeurent valables pour les autres effectifs."
  } else "Aucune configuration correspondante n'est disponible."
  div(class="panel",
    h2("Comparer à la simulation de référence"),
    p(class="hint","Les références empiriques proviennent d’une simulation Monte-Carlo distincte, réalisée avec davantage de répétitions. Les valeurs théoriques affichées plus haut conservent leur signification. Un écart n'est pas nécessairement une erreur."),
    if(is.null(a))div(class="callout",aide)else tagList(
      p(paste(format(a$repetitions_reference[1],big.mark=" ",scientific=FALSE),"répétitions de référence pour cette configuration.")),
      div(class="table-wrap",tags$table(class="result-table",
        tags$thead(tags$tr(tags$th("Méthode"),tags$th("Indicateur"),tags$th("Votre simulation"),tags$th("Simulation de référence"))),
        tags$tbody(lapply(seq_len(nrow(a)),function(i){
          pc<-grepl("(%)",a$indicateur[i],fixed=TRUE)
          tags$tr(tags$th(scope="row",a$methode[i]),tags$td(a$indicateur[i]),
            tags$td(fmt(a$simulation[i],pc)),tags$td(fmt(a$reference[i],pc)))
        })))),
      downloadLink("download_comparaison","Télécharger la comparaison (CSV)")),
    div(class="result-actions",downloadLink("download_reference_complete","Télécharger la simulation de référence complète (CSV)"),
      if(id=="MC07")downloadLink("download_reference_aux","Télécharger les courbes de référence (CSV)"),
      if(id=="MC10")downloadLink("download_reference_aux","Télécharger les sélections de référence (CSV)")))
}
