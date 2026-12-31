QUESTIONS_F<-list(
 MC36=list(t="Comparer les scores finaux, les changements ou ajuster le score initial ?",p="Dans un essai randomisé, comparez trois estimations de l’effet du traitement sur les mêmes données pré-post."),
 MC37=list(t="Que devient l’inférence quand on choisit le résultat le plus spectaculaire ?",p="Sélectionnez le plus grand |Z| parmi plusieurs variables, puis comparez un IC naïf, une correction simultanée et une réplication indépendante."),
 MC38=list(t="Une méta-analyse peut-elle ignorer les différences entre études ?",p="Comparez les modèles d’effet commun et d’effets aléatoires, en faisant varier l’hétérogénéité réelle et le nombre d’études."),
 MC39=list(t="Que faire lorsque la fin du suivi précède l’événement ?",p="Estimez la probabilité de survie à un horizon défini avec une méthode naïve et Kaplan–Meier sous censure indépendante."),
 MC40=list(t="Quand un a priori aide-t-il ou nuit-il à l’estimation ?",p="Comparez un IC fréquentiste z et un intervalle crédible bayésien avec des a priori plus ou moins concentrés autour de zéro."))
PRED_F<-list(
 MC36=c("Je préfère observer","L’ANCOVA peut améliorer la précision","Les trois méthodes ont toujours la même précision"),
 MC37=c("Je préfère observer","La sélection peut rendre l’IC naïf trop optimiste","Sélectionner ne change pas la couverture"),
 MC38=c("Je préfère observer","Ignorer l’hétérogénéité peut réduire la couverture","L’ajout d’effets aléatoires garantit un IC exact"),
 MC39=c("Je préfère observer","Traiter les censures comme événements sous-estime la survie","Une censure est équivalente à un événement"),
 MC40=c("Je préfère observer","Un a priori concentré peut produire du biais s’il est en conflit","Une crédibilité de 95 % implique une couverture conditionnelle exacte"))
f_sel<-function(key,label,choices,selected=choices[1])selectInput(key,label,choices,selected=selected,width="100%")
f_control<-function(id,...)conditionalPanel(paste0("input.experiment === '",id,"'"),...,
 div(class="prediction",selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",choices=setNames(c("",PRED_F[[id]][-1]),PRED_F[[id]]),width="100%")))
f_controls<-function()tagList(
 f_control("MC36",f_sel("f36_n","Effectif par groupe",N_F$MC36),f_sel("f36_rho","Corrélation pré-post",F_PARAMS$MC36$rho),f_sel("f36_delta","Effet vrai",F_PARAMS$MC36$delta),
  div(class="mini-plan",p("Deux groupes randomisés ; X normal standard initial, Y = δG + ρX + √(1−ρ²)ε. Même pente dans les deux groupes, erreurs normales indépendantes."))),
 f_control("MC37",f_sel("f37_n","Effectif de découverte / réplication",N_F$MC37),f_sel("f37_m","Nombre de variables candidates",F_PARAMS$MC37$m),f_sel("f37_delta","Effet vrai commun",F_PARAMS$MC37$delta),
  div(class="mini-plan",p("Statistiques Z indépendantes, écart-type de chaque mesure connu (=1). On retient la variable de plus grand |Z| ; une nouvelle estimation indépendante est calculée pour cette seule variable. Toutes les variables ont le même effet vrai."))),
 f_control("MC38",f_sel("f38_n","Nombre d’études dans la méta-analyse",N_F$MC38),f_sel("f38_tau","Écart-type inter-études τ",F_PARAMS$MC38$tau),f_sel("f38_mu","Effet moyen vrai",F_PARAMS$MC38$mu),
  div(class="mini-plan",p("Effets vrais normaux autour de μ, variance τ² ; erreurs standards intra-étude connues de 0,15 à 0,35. DL = DerSimonian–Laird ; HK modifié = facteur de variance ≥ 1."))),
 f_control("MC39",f_sel("f39_n","Effectif",N_F$MC39),f_sel("f39_censure","Taux instantané de censure",F_PARAMS$MC39$censure),f_sel("f39_horizon","Horizon t",F_PARAMS$MC39$horizon),
  div(class="mini-plan",p("Temps d’événement exponentiel, taux 0,5 ; temps de censure exponentiel indépendant (0 = aucune censure). Cible : S(t) = exp(−0,5t). IC Wilson naïf et IC log-log de Greenwood pour Kaplan–Meier."))),
 f_control("MC40",f_sel("f40_n","Effectif",N_F$MC40),f_sel("f40_theta","Moyenne vraie θ",F_PARAMS$MC40$theta),f_sel("f40_prior","Écart-type de l’a priori",F_PARAMS$MC40$prior),
  div(class="mini-plan",p("Données normales, σ = 1 connu ; a priori N(0, s₀²). Moyenne vraie fixée dans chaque condition. Comparaison des intervalles à 95 %."))),
 conditionalPanel("['MC36','MC37','MC38','MC39','MC40'].indexOf(input.experiment) !== -1",
 f_sel("B_F","Nombre de répétitions",c("200 — aperçu"="200","500 — exploration"="500","1 000 — plus précis"="1000"),"500")))
plan_f_input<-function(input){
 id<-input$experiment;prefix<-paste0("f",substring(id,3),"_");n<-input[[paste0(prefix,"n")]];req(n)
 a<-lapply(names(F_PARAMS[[id]]),function(k){v<-input[[paste0(prefix,k)]];req(v);if(is.numeric(F_PARAMS[[id]][[k]]))as.numeric(v)else v})
 names(a)<-names(F_PARAMS[[id]]);do.call(plan_f,c(list(id=id,n=as.numeric(n)),a))
}
f_param<-function(p)switch(p$id,MC36=paste("n par groupe =",p$n,"· ρ =",p$rho,"· δ =",p$delta),
 MC37=paste("n =",p$n,"· candidats =",p$m,"· δ =",p$delta),
 MC38=paste("études =",p$n,"· τ =",p$tau,"· μ =",p$mu),
 MC39=paste("n =",p$n,"· taux de censure =",p$censure,"· t =",p$horizon),
 MC40=paste("n =",p$n,"· θ =",p$theta,"· écart-type a priori =",p$prior))
LECTURE_F<-list(
 MC36=c("Les trois estimateurs visent la même différence moyenne de traitement δ dans cet essai randomisé. Le score de changement soustrait X à Y ; l’ANCOVA estime la pente commune de X au lieu de l’imposer à 1.",
 "Une mesure initiale faiblement liée au résultat peut ajouter du bruit au changement. Une forte corrélation pré-post peut améliorer l’efficacité du changement et de l’ANCOVA. Le modèle ANCOVA est correctement spécifié ici.",
 "Lorsque δ=0, le taux de rejet de zéro est une erreur de type I ; sinon il exprime la détection de l’effet. Comparez RMSE, couverture et largeur, pas seulement la proportion de rejets."),
 MC37=c("L’expérience sélectionne la variable dont la statistique |Z| est maximale. Même si tous les effets sont nuls, la valeur absolue retenue est souvent grande. La moyenne signée peut rester nulle tandis que la RMSE et le taux de rejet augmentent.",
 "Lorsque δ=0, l’IC naïf contient zéro seulement si les m IC individuels le contiennent : couverture exacte 0,95^m. La correction Bonferroni remplace 0,05 par 0,05/m ; elle élargit l’IC mais ne corrige pas la valeur estimée sélectionnée.",
 "La réplication estime uniquement la variable choisie, dans un nouvel échantillon indépendant de même effectif. Elle demande de nouvelles données. Sous effet vrai non nul, la sélection peut biaiser l’estimation de découverte ; la réplication conserve sa calibration."),
 MC38=c("Chaque répétition est une méta-analyse d’études dont les effets vrais varient autour de μ avec écart-type τ. Le modèle d’effet commun utilise 1/variance intra-étude ; lorsque τ>0, son erreur standard ignore une source de variabilité.",
 "DL estime τ² par moments avec troncature à zéro. La méthode Hartung–Knapp modifiée utilise les mêmes estimations DL mais une erreur standard multipliée par un facteur de variance au moins égal à 1, avec quantile t. Ce sont des approximations, pas des garanties exactes.",
 "L’oracle connaît τ, ce qui est inaccessible en pratique : ses résultats constituent un repère. La cible est l’effet moyen μ, non l’effet particulier d’une étude future. Comparez la couverture à 95 %, la largeur et les estimations moyennes de τ²."),
 MC39=c("La censure signifie que le temps réel d’événement n’est pas observé. Traiter toutes les observations censurées avant t comme des événements donne la survie du temps observé, exp(−(0,5+taux de censure)t), et non la survie de l’événement.",
 "Kaplan–Meier utilise les ensembles à risque au moment des événements. Ici les censures sont indépendantes. Les IC log-log de Greenwood sont approximatifs et indéfinis aux bornes 0 et 1. Si tout suivi s’est terminé avant t et que la survie estimée reste positive, le moteur ne prolonge pas la courbe au-delà du dernier suivi.",
 "Vérifiez la couverture parmi les IC disponibles, la couverture toutes études (un IC absent ne contient pas la cible), et les taux d’estimations et d’IC valides. La censure informative n’est pas étudiée ici."),
 MC40=c("Avec une variance connue, l’a priori normal centré sur zéro et les observations normales conduisent à un a posteriori normal. Sa moyenne est une moyenne pondérée de zéro et de la moyenne observée : un a priori concentré ramène davantage l’estimation vers zéro.",
 "Lorsque θ est proche de zéro, ce rétrécissement peut réduire la RMSE. En cas de conflit entre l’a priori et la vraie moyenne, l’estimation peut être biaisée et l’intervalle crédible manquer souvent θ.",
 "La couverture affichée est une fréquence sur des données répétées à θ FIXÉ. Elle ne doit pas être confondue avec la probabilité a posteriori de 95 % selon le modèle bayésien. Aucun test d’hypothèse n’est tiré de l’intervalle crédible."))
f_cols<-function(id)switch(id,
 MC36=c("moyenne","RMSE","couverture","taux_rejet","largeur_moyenne"),
 MC37=c("moyenne","biais","RMSE","couverture","taux_rejet","largeur_moyenne"),
 MC38=c("moyenne","couverture","taux_rejet","largeur_moyenne","tau2_moyenne"),
 MC39=c("moyenne","cible_modele","biais","couverture","couverture_toutes","validite_IC"),
 MC40=c("moyenne","biais","RMSE","couverture","largeur_moyenne"))
F_LABELS<-c(cible="Cible vraie",cible_modele="Cible du modèle",moyenne="Moyenne",biais="Biais",RMSE="RMSE",
 couverture="Couverture",couverture_toutes="Couverture toutes études",largeur_moyenne="Largeur moyenne",taux_rejet="Rejet de zéro",
 tau2_moyenne="τ² moyen (fixé/estimé)",validite="Estimations valides",validite_IC="IC valides")
F_PERCENT<-c("couverture","couverture_toutes","taux_rejet","validite","validite_IC")
resultats_f<-function(a){
 id<-a$plan$id;t<-a$table;camp<-a$campagne;ref<-a$ref
 cols<-unique(c("cible","moyenne",f_cols(id),"validite"));lab<-F_LABELS[cols]
 if(id=="MC40")lab[cols=="couverture"]<-"Couverture à θ fixé"
 th<-c(moyenne="moyenne_theorie",couverture="couverture_theorie",taux_rejet="rejet_theorie")
 fmt<-function(x,k)if(length(x)!=1||!is.finite(x))"—"else if(k%in%F_PERCENT)pct(x)else formatC(x,digits=3,format="f",decimal.mark=",")
 cellule<-function(i,k){
  v<-t[[k]][i];q<-if(k%in%names(th))ref[[th[[k]]]][i]else NA_real_
  z<-if(!is.null(camp))camp[[k]][i]else NA_real_
  tags$td(strong(fmt(v,k)),if(is.finite(q))tags$small(paste("Théorie :",fmt(q,k))),if(length(z)&&is.finite(z))tags$small(paste("Référence :",fmt(z,k))))
 }
 div(class="panel results-panel",
  div(class="result-heading",div(span(class="eyebrow",paste(id,"· Résultats de votre simulation")),h2(NOMS_F[[id]]),p(class="subtle",f_param(a$plan))),
   div(class="count",strong(format(a$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
  if(nzchar(a$prediction))div(class="callout",strong("Votre prédiction : "),a$prediction),
  plotOutput("plot_f_est",height="320px"),
  p(class="hint","Erreurs d’estimation par rapport à la cible vraie ; estimations valides seulement."),
  plotOutput("plot_f_rates",height="300px"),
  p(class="hint",if(id=="MC39")"Couvertures parmi les IC valides et toutes études. Un IC absent ne couvre pas."else "Couverture observée ; pour les tests fréquentistes, rejet de zéro. Les losanges représentent les valeurs théoriques disponibles."),
  div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Méthode"),lapply(lab,tags$th))),
   tags$tbody(lapply(seq_len(nrow(t)),function(i)tags$tr(tags$th(scope="row",t$methode[i]),lapply(cols,function(k)cellule(i,k))))))),
  p(class="hint",if(is.null(camp))"Simulation de référence non installée."else paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions par condition dans la simulation de référence.")),
  div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_F[[id]],tags$p)),
  div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
   downloadLink("download_detail_f","Télécharger les répétitions appariées (CSV)"),
   if(!is.null(camp))downloadLink("download_campagne_f","Télécharger toute la simulation de référence (CSV)")),
  tags$details(class="advanced",tags$summary("Informations de reproduction"),p(paste("Graine :",a$seed,"| Durée :",round(a$secondes,2),"s.")),
   p("Cellule vide : non défini ; les échecs ne sont pas remplacés par zéro. Les cibles, estimations, bornes et éventuels τ² figurent dans les fichiers CSV.")))
}
plot_f_est<-function(a){
 t<-a$table;id<-a$plan$id;par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 z<-lapply(seq_along(a$mesures),function(i){v<-a$mesures[[i]]$estimation;v[is.finite(v)]-t$cible[i]})
 if(!length(unlist(z))){plot.new();text(.5,.5,"Aucune estimation valide");return(invisible(NULL))}
 lim<-range(c(unlist(z),0));if(diff(lim)==0)lim<-lim+c(-1,1)
 boxplot(z,names=ped_short_labels(id),cex.axis=.8,col=c("#2878B5","#B64A51","#00886F","#8172B2")[seq_along(z)],ylab="Estimation moins cible",xlab="",outline=TRUE,ylim=lim)
 abline(h=0,lty=2,col="#365652")
}
plot_f_rates<-function(a){
 t<-a$table;id<-a$plan$id;ref<-a$ref
 cols<-if(id=="MC39")c("couverture","couverture_toutes")else if(id=="MC40")"couverture"else c("couverture","taux_rejet")
 th<-c(couverture="couverture_theorie",taux_rejet="rejet_theorie")
 if(length(cols)==1L){
  ic<-ic_binom(t[[cols]],n_valides(a))
  return(graph_taux(t[[cols]],ic[,1],ic[,2],ped_short_labels(id),c("#2878B5","#B64A51","#00886F","#8172B2"),ref=ref[[th[[cols]]]],
   cible=.95,ylab="Couverture (%)",nom_cible="Niveau nominal"))
 }
 v<-base::t(as.matrix(t[,cols,drop=FALSE]))*100
 par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 b<-barplot(v,beside=TRUE,names.arg=ped_short_labels(id),cex.names=.78,ylim=c(0,128),yaxt="n",col=c("#2878B5","#B64A51")[seq_along(cols)],border=NA,ylab="Pourcentage");axis(2,at=seq(0,100,20),las=1)
 barres_ic(b,v/100,n_valides(a))
 for(i in seq_along(cols))if(cols[i]%in%names(th)){
  x<-matrix(b,nrow=length(cols))[i,];y<-100*ref[[th[[cols[i]]]]];ok<-is.finite(y)
  points(x[ok],y[ok],pch=23,bg="white",col="#243E3D",cex=1.1)
 }
 abline(h=95,lty=2,col="#365652")
 if(length(cols)>1)legend("top",legend=if(id=="MC39")c("Parmi IC valides","Toutes études")else c("Couverture","Rejet"),fill=c("#2878B5","#B64A51"),bty="n",horiz=TRUE,cex=.85)
}
