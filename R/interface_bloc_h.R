QUESTIONS_H<-list(
 MC46=list(t="Deux séries indépendantes peuvent-elles sembler liées ?",p="Comparez les régressions sur les niveaux, les différences et les innovations lorsque les observations sont autocorrélées."),
 MC47=list(t="Un rapport de cotes ajusté différent indique-t-il forcément une confusion ?",p="Le traitement est randomisé : examinez les cibles marginale et conditionnelle et la différence de risques."),
 MC48=list(t="Faut-il pénaliser les coefficients ou sélectionner les prédicteurs ?",p="MCO, Ridge, LASSO et Elastic Net. Les paramètres sont choisis sur un échantillon de validation séparé."),
 MC49=list(t="La fermeture des données peut-elle créer une dépendance ?",p="Comparez des quantités indépendantes, leurs proportions et différentes coordonnées log-ratio."),
 MC50=list(t="Que signifie la survenue d'un événement en présence d'un risque concurrent ?",p="Comparez la fraction observée, le risque net de Kaplan–Meier et l'incidence cumulée d'Aalen–Johansen."))
PRED_H<-list(
 MC46=c("Je préfère observer","Les niveaux autocorrélés peuvent produire trop de faux positifs","L'indépendance des séries suffit toujours à valider le test t naïf"),
 MC47=c("Je préfère observer","Les OR marginal et conditionnel peuvent différer sans confusion","La différence entre OR prouve toujours la confusion"),
 MC48=c("Je préfère observer","La pénalisation peut réduire l'erreur prédictive mais biaiser des coefficients","Le modèle sélectionné est nécessairement stable"),
 MC49=c("Je préfère observer","La fermeture peut produire des corrélations négatives","Les log-ratios sont toujours indépendants"),
 MC50=c("Je préfère observer","Traiter les événements concurrents comme censures change la cible","1−KM est toujours l'incidence observée"))
h_sel<-function(key,label,choices,selected=choices[1])selectInput(key,label,choices,selected=selected,width="100%")
h_control<-function(id,...)conditionalPanel(paste0("input.experiment === '",id,"'"),...,
 div(class="prediction",selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",choices=setNames(c("",PRED_H[[id]][-1]),PRED_H[[id]]),width="100%")))
h_controls<-function()tagList(
 h_control("MC46",h_sel("h46_n","Longueur des séries",N_H$MC46),h_sel("h46_phi","Persistance (1 = marche aléatoire)",H_PARAMS$MC46$phi),
  div(class="mini-plan",p("Deux séries indépendantes, innovations normales de variance 1. φ inférieur à 1 : AR(1) stationnaire ; φ=1 : marche aléatoire. La pente vraie est nulle. Innovations préblanchies avec φ connu."))),
 h_control("MC47",h_sel("h47_n","Effectif",N_H$MC47),h_sel("h47_beta","Effet conditionnel log OR",H_PARAMS$MC47$beta),h_sel("h47_gamma","Effet de X sur le résultat",H_PARAMS$MC47$gamma),
  div(class="mini-plan",p("A randomisé indépendamment de X normal. Logit P(Y=1|A,X)=−1+βA+γX. Deux log OR et une différence de risques : paramètres distincts. Cibles marginales par intégration normale."))),
 h_control("MC48",h_sel("h48_n","Effectif d'entraînement",N_H$MC48),h_sel("h48_p","Nombre de prédicteurs",H_PARAMS$MC48$p),h_sel("h48_rho","Corrélation des prédicteurs voisins",H_PARAMS$MC48$rho),
  div(class="mini-plan",p("Cinq coefficients vrais non nuls, erreur de variance 1. Standardisation sur entraînement uniquement. Trois λ par pénalisation, choisis sur validation indépendante ; test 300 observations et risque exact. Deuxième entraînement indépendant pour la stabilité des supports."))),
 h_control("MC49",h_sel("h49_n","Effectif",N_H$MC49),h_sel("h49_s2","Écart-type relatif du log de la partie 2",H_PARAMS$MC49$s2),h_sel("h49_sigma","Dispersion globale des logs",H_PARAMS$MC49$sigma),
  div(class="mini-plan",p("Trois quantités positives lognormales indépendantes. Les écarts-types des logs valent σ, σ×s₂, σ. Fermeture à somme 1 ; ALR référence 3, CLR et deux coordonnées ILR de Helmert."))),
 h_control("MC50",h_sel("h50_n","Effectif",N_H$MC50),h_sel("h50_compet","Taux de l'événement concurrent",H_PARAMS$MC50$compet),h_sel("h50_censure","Taux de censure indépendante",H_PARAMS$MC50$censure),
  div(class="mini-plan",p("Temps exponentiels indépendants, taux de cause 1 = 0,5 ; horizon t=2. Taux 0 signifie absence de cette cause ou censure. Cible : probabilité que la cause 1 survienne avant t et avant la cause 2."))),
 conditionalPanel("['MC46','MC47','MC48','MC49','MC50'].indexOf(input.experiment) !== -1",
 h_sel("B_H","Nombre de répétitions",c("50 — aperçu"="50","100 — exploration"="100","200 — plus précis"="200"),"100")))
plan_h_input<-function(input){
 id<-input$experiment;prefix<-paste0("h",substring(id,3),"_");n<-input[[paste0(prefix,"n")]];req(n)
 a<-lapply(names(H_PARAMS[[id]]),function(k){v<-input[[paste0(prefix,k)]];req(v);if(is.numeric(H_PARAMS[[id]][[k]]))as.numeric(v)else v})
 names(a)<-names(H_PARAMS[[id]]);do.call(plan_h,c(list(id=id,n=as.numeric(n)),a))
}
h_param<-function(p)switch(p$id,MC46=paste("T =",p$n,"· φ =",p$phi),MC47=paste("n =",p$n,"· β =",p$beta,"· γ =",p$gamma),
 MC48=paste("entraînement =",p$n,"· p =",p$p,"· ρ =",p$rho),MC49=paste("n =",p$n,"· s₂ =",p$s2,"· σ =",p$sigma),
 MC50=paste("n =",p$n,"· cause 2 =",p$compet,"· censure =",p$censure,"· t = 2"))
LECTURE_H<-list(
 MC46=c("Les deux processus sont générés séparément. Ils ne se causent pas mutuellement et la pente vraie est nulle. La régression en niveaux traite pourtant chaque observation comme indépendante.",
 "Avec des séries autocorrélées, et particulièrement des marches aléatoires, l'erreur-type MCO naïve peut être incorrecte. Le taux de rejet empirique révèle la calibration.",
 "Les premières différences correspondent aux innovations d'une marche aléatoire. Pour un AR(1) stationnaire, différencier n'élimine pas forcément la dépendance. Le préblanchiment de chaque série utilise ici φ connu, ce qui constitue un repère théorique et non une estimation de φ."),
 MC47=c("Le traitement est randomisé : il n'existe aucune confusion par X dans cette population. Le log OR marginal compare les risques intégrés sur X ; le log OR conditionnel est β, à X fixé.",
 "Pour un résultat binaire, la transformation logit est non linéaire. Les deux OR peuvent donc différer même lorsque le traitement et X sont indépendants. Cela ne rend pas l'un d'eux incorrect.",
 "La différence marginale de risques est exprimée sur une autre échelle. N'interprétez pas les RMSE absolues entre les trois méthodes comme un classement. Les IC Wald sont approximatifs, les cellules vides ou ajustements non réguliers sont comptés."),
 MC48=c("Ridge contracte tous les coefficients ; LASSO peut les annuler ; Elastic Net combine les deux pénalités (α=0,5). MCO ne pénalise pas. Le moteur résout les objectifs convexes ; les solutions LASSO/EN sont contrôlées par les conditions KKT.",
 "Chaque méthode pénalisée choisit son λ sur des données de validation indépendantes. Les grilles sont limitées : Ridge 1, 0,3, 0,05 ; LASSO/EN 1,5, 0,75, 0,35 fois √(2 log(p)/n). Ni le test, ni le vrai coefficient ne participent au choix. Ce n'est pas une recherche de λ optimal universel.",
 "Le risque exact est 1 + erreur de l'intercept² + erreur de coefficients pondérée par la covariance vraie. Le test indépendant estime ce risque. Regardez aussi le biais moyen des 5 coefficients actifs et leur erreur quadratique. La récupération (TPR), la proportion de faux prédicteurs parmi les sélectionnés (FDR) et Jaccard concernent LASSO/EN seulement.",
 "Un deuxième entraînement/validation indépendant évalue Jaccard = intersection/union des supports (1 si les deux sont vides). Une sélection stable n'est pas forcément correcte ; les convergences et la validité de cette comparaison sont comptées."),
 MC49=c("Les trois log-quantités et les quantités initiales sont indépendantes. Après fermeture, les proportions somment à 1 : une augmentation relative d'une partie impose une diminution relative des autres.",
 "ALR compare les parties 1 et 2 à la même partie 3, ce qui peut créer une corrélation positive par le dénominateur commun. CLR soustrait la moyenne des logs, ce qui introduit une autre contrainte.",
 "Les balances ILR sont des contrastes orthonormés de logs ; leur corrélation vaut zéro quand les log-variances sont égales, mais une base orthonormée ne garantit pas l'indépendance pour toute covariance.",
 "Les cibles sont des corrélations de population dans cinq représentations différentes. Celle des proportions fermées est exacte −0,5 à dispersions égales, sinon calculée par quadrature normale à 64 nœuds par dimension. Les IC Fisher sont approximatifs, particulièrement pour les proportions non normales."),
 MC50=c("L'incidence cumulée de cause 1 est F1(t)=λ1/(λ1+λ2)×[1−exp(−(λ1+λ2)t)]. La cause concurrente empêche par définition l'événement 1 observé.",
 "1−Kaplan–Meier avec les concurrents censurés estime un risque net dans un monde où la cause concurrente est supprimée, ici 1−exp(−λ1t). Ce n'est pas l'incidence réelle lorsqu'il existe une cause concurrente.",
 "Aalen–Johansen pondère chaque risque instantané de cause 1 par la survie à toutes causes. Les événements simultanés sont groupés et les censures au même instant restent dans le risque avant l'événement.",
 "La fraction brute observée ignore les événements masqués par la censure ; sans censure, elle coïncide avec Aalen–Johansen. Nous ne construisons pas d'IC dans cet atelier : comparez biais, précision et validité. Pas d'extrapolation après le dernier suivi lorsque la survie pertinente reste positive."))
h_cols<-function(id)switch(id,
 MC46=c("cible","moyenne","RMSE","couverture","taux_rejet","resid_r1","validite"),
 MC47=c("cible","moyenne","OR_cible","OR_mediane","biais","couverture","validite"),
 MC48=c("mse_test","risque","coef_RMSE","biais_actifs","tpr","fdr","jaccard","validite","validite_stabilite","lambda"),
 MC49=c("cible","moyenne","biais","RMSE","couverture","taux_rejet","validite"),
 MC50=c("cible","cible_modele","moyenne","biais","RMSE","validite"))
H_LABELS<-c(cible="Cible",cible_modele="Cible du modèle",moyenne="Moyenne",mediane="Médiane",biais="Biais",RMSE="RMSE",
 OR_cible="OR cible",OR_mediane="OR médian",couverture="Couverture",taux_rejet="Rejet de zéro",resid_r1="Autocorr. résidus (lag 1)",
 mse_test="MSE test",risque="Risque exact",coef_RMSE="RMSE coefficients",biais_actifs="Biais actifs",
 tpr="Récupération",fdr="Faux sélectionnés",jaccard="Jaccard",validite="Résultats valides",validite_stabilite="Stabilité valide",lambda="λ moyen")
H_PERCENT<-c("couverture","taux_rejet","tpr","fdr","validite","validite_stabilite")
resultats_h<-function(a){
 id<-a$plan$id;t<-a$table;camp<-a$campagne;ref<-a$ref;cols<-h_cols(id);lab<-H_LABELS[cols]
 th<-c(moyenne="moyenne_theorie",couverture="couverture_theorie",taux_rejet="rejet_theorie")
 fmt<-function(x,k)if(length(x)!=1||!is.finite(x))"—"else if(k%in%H_PERCENT)pct(x)else formatC(x,digits=3,format="f",decimal.mark=",")
 cellule<-function(i,k){
  v<-t[[k]][i];q<-if(k%in%names(th))ref[[th[[k]]]][i]else NA_real_
  z<-if(!is.null(camp))camp[[k]][i]else NA_real_
  tags$td(strong(fmt(v,k)),if(is.finite(q))tags$small(paste("Théorie :",fmt(q,k))),if(length(z)&&is.finite(z))tags$small(paste("Référence :",fmt(z,k))))
 }
 div(class="panel results-panel",
  div(class="result-heading",div(span(class="eyebrow",paste(id,"· Résultats de votre simulation")),h2(NOMS_H[[id]]),p(class="subtle",h_param(a$plan))),
   div(class="count",strong(format(a$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
  if(nzchar(a$prediction))div(class="callout",strong("Votre prédiction : "),a$prediction),
  plotOutput("plot_h_est",height="320px"),
  p(class="hint",switch(id,MC46="Pentes estimées, cible commune zéro.",MC47="Les deux log OR seulement ; la différence de risques figure au tableau sur son échelle propre.",
   MC48="MSE du test indépendant et risque exact, plus petit = meilleur.",MC49="Corrélations estimées ; losanges = cibles propres à chaque représentation.",
   MC50="Estimations de la probabilité de cause 1, ligne horizontale = incidence réelle.")),
  plotOutput("plot_h_rates",height="300px"),
  p(class="hint",switch(id,MC48="Récupération des vrais signaux, FDR et Jaccard pour les méthodes qui sélectionnent.",
   MC50="Incidence moyenne et validité. Aucun intervalle de confiance construit.",
   "Couverture et rejet de zéro parmi IC valides, validité globale. Le rejet de zéro n’est un faux positif que si la cible est nulle.")),
  div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Méthode"),lapply(lab,tags$th))),
   tags$tbody(lapply(seq_len(nrow(t)),function(i)tags$tr(tags$th(scope="row",t$methode[i]),lapply(cols,function(k)cellule(i,k))))))),
  p(class="hint",if(is.null(camp))"Simulation de référence non installée."else paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions par condition dans la simulation de référence.")),
  div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_H[[id]],tags$p)),
  div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
   downloadLink("download_detail_h","Télécharger les répétitions appariées (CSV)"),
   if(!is.null(camp))downloadLink("download_campagne_h","Télécharger toute la simulation de référence (CSV)")),
  tags$details(class="advanced",tags$summary("Informations de reproduction"),p(paste("Graine :",a$seed,"| Durée :",round(a$secondes,2),"s.")),
   p("Cellule vide : non défini ou non applicable. Les échecs ne sont pas remplacés par zéro. Les données de test sont distinctes de l'entraînement et de la validation.")))
}
plot_h_est<-function(a){
 t<-a$table;id<-a$plan$id;par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 labs<-ped_short_labels(id)
 if(id=="MC48"){
  zz<-base::t(as.matrix(t[,c("mse_test","risque")]))
  if(!any(is.finite(zz))){plot.new();text(.5,.5,"Aucun résultat valide");return(invisible(NULL))}
  barplot(zz,beside=TRUE,names.arg=labs,ylim=c(0,max(zz,na.rm=TRUE)*1.2),col=c("#2878B5","#B64A51"),border=NA,ylab="Erreur prédictive")
  legend("top",c("MSE test","Risque"),fill=c("#2878B5","#B64A51"),bty="n",horiz=TRUE);return(invisible(NULL))
 }
 ix<-if(id=="MC47")1:2 else seq_along(a$mesures)
 z<-lapply(ix,function(i){v<-a$mesures[[i]]$estimation;v[is.finite(v)]})
 if(!length(unlist(z))){plot.new();text(.5,.5,"Aucune estimation valide");return(invisible(NULL))}
 lim<-if(id=="MC50")c(0,1)else if(id=="MC49")c(-1,1)else range(c(unlist(z),0,t$cible[ix]),na.rm=TRUE)
 if(diff(lim)==0)lim<-lim+c(-1,1)
 boxplot(z,names=labs[ix],cex.axis=.8,col=c("#2878B5","#B64A51","#00886F","#8172B2","#D19C38")[seq_along(z)],
  ylab=if(id=="MC49")"Corrélation"else if(id=="MC50")"Incidence"else if(id=="MC47")"Log OR"else "Pente",ylim=lim)
 if(id=="MC50")abline(h=t$cible[1],lty=2,col="#365652")else abline(h=0,lty=2,col="#365652")
 points(seq_along(ix),t$cible[ix],pch=23,bg="white",col="#243E3D",cex=1.2)
}
plot_h_rates<-function(a){
 d<-a$table;id<-a$plan$id;labs<-ped_short_labels(id);par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 if(id=="MC48"){cols<-c("tpr","fdr","jaccard");ix<-3:4;lab<-c("Récupération","FDR","Jaccard")}
 else if(id=="MC50"){cols<-c("moyenne","validite");ix<-seq_len(nrow(d));lab<-c("Incidence","Valides")}
 else{cols<-c("couverture","taux_rejet","validite");ix<-seq_len(nrow(d));lab<-c("Couverture","Rejet","Valides")}
 z<-base::t(as.matrix(d[ix,cols,drop=FALSE]))*100
 if(!any(is.finite(z))){plot.new();text(.5,.5,"Aucun résultat valide");return(invisible(NULL))}
 b<-barplot(z,beside=TRUE,names.arg=labs[ix],cex.names=.8,ylim=c(0,128),yaxt="n",col=c("#2878B5","#B64A51","#00886F")[seq_along(cols)],border=NA,ylab="Pourcentage");axis(2,at=seq(0,100,20),las=1)
 if(!id%in%c("MC48","MC50"))barres_ic(b,z/100,n_valides(a)[ix])
 if(id=="MC50")abline(h=100*d$cible[1],lty=2)else if(id!="MC48")abline(h=95,lty=2)
 legend("top",lab,fill=c("#2878B5","#B64A51","#00886F")[seq_along(cols)],bty="n",horiz=TRUE,cex=.8)
}
