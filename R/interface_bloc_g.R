QUESTIONS_G<-list(
 MC41=list(t="Les effets diffèrent-ils entre groupes ?",p="Un plan équilibré permet d'isoler les conséquences d'une pente aléatoire ignorée. Comparez trois procédures d'inférence."),
 MC42=list(t="Que devient une différence longitudinale si des participants abandonnent ?",p="Comparez les cas complets, un modèle mixte à covariance connue et une pondération par l'histoire observée."),
 MC43=list(t="La pondération peut-elle rendre comparables des groupes observationnels ?",p="Faites varier la confusion et le chevauchement. Comparez quatre estimations et leurs cibles."),
 MC44=list(t="Un instrument valide mais faible permet-il une inférence fiable ?",p="Comparez MCO, 2SLS et ensemble inversé Anderson–Rubin."),
 MC45=list(t="Un modèle prédictif est-il transportable ?",p="Comparez sa performance en A, en B, puis en B après recalibration sur un échantillon indépendant."))
PRED_G<-list(
 MC41=c("Je préfère observer","Ignorer les pentes variables peut sous-estimer l'incertitude","Les trois intervalles ont forcément la même couverture"),
 MC42=c("Je préfère observer","L'attrition peut biaiser les cas complets","L'attrition ne touche que la taille de l'échantillon"),
 MC43=c("Je préfère observer","Un faible chevauchement peut déstabiliser IPW","Toutes les pondérations ciblent toujours la même population"),
 MC44=c("Je préfère observer","Un instrument faible peut produire des ensembles non bornés","Un instrument valide garantit un IC Wald exact"),
 MC45=c("Je préfère observer","La calibration peut se dégrader sans perte importante d'AUC","Une AUC élevée garantit une bonne calibration"))
g_sel<-function(key,label,choices,selected=choices[1])selectInput(key,label,choices,selected=selected,width="100%")
g_control<-function(id,...)conditionalPanel(paste0("input.experiment === '",id,"'"),...,
 div(class="prediction",selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",choices=setNames(c("",PRED_G[[id]][-1]),PRED_G[[id]]),width="100%")))
g_controls<-function()tagList(
 g_control("MC41",g_sel("g41_n","Nombre de groupes",N_G$MC41),g_sel("g41_k","Participants par groupe",G_PARAMS$MC41$k),g_sel("g41_tau","Écart-type des pentes",G_PARAMS$MC41$tau),g_sel("g41_beta","Effet moyen vrai",G_PARAMS$MC41$beta),
  div(class="mini-plan",p("X = ±0,5, affectation équilibrée par groupe. Intercepts et erreurs de variance 1. Pentes normales de moyenne β et écart-type τ. Inférence équilibrée exacte par pentes de groupe, sans ajustement numérique lmer."))),
 g_control("MC42",g_sel("g42_n","Participants initiaux",N_G$MC42),g_sel("g42_mecanisme","Mécanisme d'attrition",G_PARAMS$MC42$mecanisme),g_sel("g42_keep","Proportion moyenne de suivi complet",G_PARAMS$MC42$keep),
  div(class="mini-plan",p("Deux temps, premier temps toujours observé. Moyenne du changement = 0,3, corrélation 0,6, covariance connue. Probabilités probit calibrées. Pondération par probabilité de réponse conditionnelle au premier temps, connue ici."))),
 g_control("MC43",g_sel("g43_n","Effectif",N_G$MC43),g_sel("g43_force","Force du lien X-traitement",G_PARAMS$MC43$force),g_sel("g43_hetero","Hétérogénéité de l'effet",G_PARAMS$MC43$hetero),
  div(class="mini-plan",p("X normal ; P(A=1|X) = logistique(force × X), connue. Y = 0,8X + A[0,3 + h(X²−1)] + ε. ATE = 0,3 ; ATO cible la population de chevauchement."))),
 g_control("MC44",g_sel("g44_n","Effectif",N_G$MC44),g_sel("g44_pi","Lien instrument-prédicteur",G_PARAMS$MC44$pi),g_sel("g44_beta","Effet causal vrai",G_PARAMS$MC44$beta),
  div(class="mini-plan",p("Z, U et erreurs normales indépendantes de variance 1. X = πZ+U+εx ; Y = βX+U+εy. L'instrument est valide ; U est omis. AR inverse le test t de Z dans Y−bX."))),
 g_control("MC45",g_sel("g45_n","Effectif d'entraînement A",N_G$MC45),g_sel("g45_scenario","Modification en population B",G_PARAMS$MC45$scenario),
  div(class="mini-plan",p("Y binaire, X normal. A : logit(p) = −0,5+1,2X. B : stable ; intercept fixé à 0,7 ; pente 0,5 ; ou moyenne de X = 1,25. Calibration B indépendante (200), tests A/B indépendants (500 chacun)."))),
 conditionalPanel("['MC41','MC42','MC43','MC44','MC45'].indexOf(input.experiment) !== -1",
 g_sel("B_G","Nombre de répétitions",c("100 — aperçu"="100","200 — exploration"="200","500 — plus précis"="500"),"200")))
plan_g_input<-function(input){
 id<-input$experiment;prefix<-paste0("g",substring(id,3),"_");n<-input[[paste0(prefix,"n")]];req(n)
 a<-lapply(names(G_PARAMS[[id]]),function(k){v<-input[[paste0(prefix,k)]];req(v);if(is.numeric(G_PARAMS[[id]][[k]]))as.numeric(v)else v})
 names(a)<-names(G_PARAMS[[id]]);do.call(plan_g,c(list(id=id,n=as.numeric(n)),a))
}
g_param<-function(p)switch(p$id,MC41=paste("J =",p$n,"· k =",p$k,"· τ =",p$tau,"· β =",p$beta),
 MC42=paste("n =",p$n,"·",p$mecanisme,"· suivi attendu =",p$keep),
 MC43=paste("n =",p$n,"· confusion =",p$force,"· h =",p$hetero),
 MC44=paste("n =",p$n,"· π =",p$pi,"· β =",p$beta),
 MC45=paste("entraînement =",p$n,"· B :",p$scenario))
LECTURE_G<-list(
 MC41=c("Dans ce plan équilibré, les trois estimations de l'effet moyen sont identiques. Les erreurs-types diffèrent. Les MCO supposent l'indépendance ; le modèle de travail à intercept seul ignore la variation des pentes.",
 "Le modèle à pente aléatoire utilise la dispersion de J pentes de groupe indépendantes et une loi t à J−1 degrés de liberté. Sa couverture est exacte dans ce plan normal équilibré. L'estimation de τ² par moments est tronquée à zéro ; il ne s'agit pas d'un ajustement mixte général par REML.",
 "Augmenter k réduit le bruit des pentes individuelles, mais le nombre J de groupes détermine la précision de leur moyenne lorsque τ est non nul."),
 MC42=c("La cible est le changement moyen de toute la population initiale (0,3), non celui des seuls participants restants. MCAR ne dépend d'aucun score ; MAR dépend du premier temps observé ; MNAR dépend du second temps potentiellement absent.",
 "Le modèle normal à covariance fixée est équivalent ici à un modèle à intercept aléatoire dont les composantes de variance sont connues. L'IPW connaît P(réponse|premier temps), même sous MNAR, mais ne connaît pas le second temps manquant.",
 "Sous MAR, ce modèle est correctement spécifié ; sous MNAR, les deux approches peuvent être biaisées malgré la connaissance de la probabilité conditionnelle à l'histoire. Les IC sont des approximations par fonctions d'influence. La taille effective des pondérations est une mesure de leur dispersion."),
 MC43=c("La différence brute peut mélanger effet du traitement et effet de X. La régression inclut correctement l'interaction avec X². Les modèles de propension sont connus, pas estimés ; les IC pondérés sont asymptotiques.",
 "IPW vise l'effet moyen dans la population initiale (ATE). Le chevauchement donne plus de poids aux sujets dont la propension est proche de 0,5. Cette cible ATO peut différer de l'ATE quand les effets varient.",
 "Un faible chevauchement peut produire de grands poids IPW et une petite taille effective. La comparaison du biais et de la couverture utilise la cible propre de chaque méthode, ATO inclus. La cible du modèle brut est une association, non un effet causal."),
 MC44=c("U confond X et Y ; même avec un grand échantillon, les MCO visent une pente qui diffère de l'effet causal β. L'instrument Z est indépendant de U mais peut être faiblement lié à X.",
 "2SLS divise la covariance Z–Y par la covariance Z–X. Un dénominateur proche de zéro entraîne des estimations extrêmes. La moyenne et la RMSE 2SLS ne sont volontairement pas rapportées : la distribution du rapport peut ne pas avoir de moments finis.",
 "Anderson–Rubin inverse le test t de Z dans Y−bX. Il produit un ensemble de confiance, qui peut être non borné ou disjoint. La couverture tient compte de tous les ensembles, pas uniquement des intervalles bornés. L'AR n'est pas un nouvel estimateur ponctuel."),
 MC45=c("Les trois évaluations utilisent des données hors entraînement. La recalibration ajuste intercept et pente sur une quatrième source indépendante en B ; le test B n'est jamais utilisé pour cet ajustement.",
 "L'AUC mesure le classement, le score de Brier l'erreur quadratique des probabilités, l'intercept et la pente de calibration sont estimés conjointement sur chaque test (cibles 0 et 1). Une recalibration monotone ne modifie pas le classement, donc pas l'AUC.",
 "Les changements de prévalence et de distribution des prédicteurs peuvent modifier le score de Brier de population ; comparez surtout B avant/après recalibration. Un changement de pente peut modifier la discrimination. Les ajustements non convergents ou métriques indéfinies ne sont pas remplacés par zéro."))
g_cols<-function(id)switch(id,
 MC41=c("cible","moyenne","RMSE","couverture","largeur_moyenne","taux_rejet","tau2_moyenne","validite"),
 MC42=c("cible","moyenne","biais","RMSE","couverture","retention","ess","validite"),
 MC43=c("cible","cible_modele","moyenne","biais","RMSE","couverture","ess","validite"),
 MC44=c("cible","cible_modele","mediane","erreur_abs_mediane","couverture","taux_rejet","nonborne","validite"),
 MC45=c("auc","brier","cal_int","cal_slope","validite"))
G_LABELS<-c(cible="Cible",cible_modele="Cible du modèle",moyenne="Moyenne",biais="Biais",RMSE="RMSE",
 mediane="Médiane",erreur_abs_mediane="Erreur abs. médiane",couverture="Couverture",couverture_toutes="Couverture toutes études",
 largeur_moyenne="Largeur moyenne",taux_rejet="Rejet de zéro",nonborne="Ensembles non bornés",ess="Taille effective (min. groupes ou globale)",
 retention="Suivi complet",tau2_moyenne="τ² moyen",auc="AUC",brier="Brier",cal_int="Intercept cal.",cal_slope="Pente cal.",validite="Résultats valides")
G_PERCENT<-c("couverture","couverture_toutes","taux_rejet","nonborne","retention","validite")
resultats_g<-function(a){
 id<-a$plan$id;t<-a$table;camp<-a$campagne;ref<-a$ref;cols<-g_cols(id);lab<-G_LABELS[cols]
 th<-c(moyenne="moyenne_theorie",couverture="couverture_theorie",taux_rejet="rejet_theorie")
 fmt<-function(x,k)if(length(x)!=1||!is.finite(x))"—"else if(k%in%G_PERCENT)pct(x)else formatC(x,digits=3,format="f",decimal.mark=",")
 cellule<-function(i,k){
  v<-t[[k]][i];q<-if(k%in%names(th))ref[[th[[k]]]][i]else NA_real_
  z<-if(!is.null(camp))camp[[k]][i]else NA_real_
  tags$td(strong(fmt(v,k)),if(is.finite(q))tags$small(paste("Théorie :",fmt(q,k))),if(length(z)&&is.finite(z))tags$small(paste("Référence :",fmt(z,k))))
 }
 div(class="panel results-panel",
  div(class="result-heading",div(span(class="eyebrow",paste(id,"· Résultats de votre simulation")),h2(NOMS_G[[id]]),p(class="subtle",g_param(a$plan))),
   div(class="count",strong(format(a$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
  if(nzchar(a$prediction))div(class="callout",strong("Votre prédiction : "),a$prediction),
  plotOutput("plot_g_est",height="320px"),
  p(class="hint",if(id=="MC45")"AUC et Brier moyens, tests indépendants."else if(id=="MC44")"Distribution centrale des erreurs MCO/2SLS, sans points extrêmes sur le graphique ; toutes les estimations finies restent dans les CSV. AR n'a pas d'estimation ponctuelle."else "Erreurs par rapport à la cible propre de la méthode ; observations valides."),
  plotOutput("plot_g_rates",height="300px"),
  p(class="hint",if(id=="MC45")"Calibration : intercept cible 0, pente cible 1."else if(id=="MC44")"Couverture des ensembles AR, y compris non bornés ; le taux non borné figure dans le tableau."else "Couverture parmi IC valides, rejet de zéro et validité des résultats."),
  div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Méthode"),lapply(lab,tags$th))),
   tags$tbody(lapply(seq_len(nrow(t)),function(i)tags$tr(tags$th(scope="row",t$methode[i]),lapply(cols,function(k)cellule(i,k))))))),
  p(class="hint",if(is.null(camp))"Simulation de référence non installée."else paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions par condition dans la simulation de référence.")),
  div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_G[[id]],tags$p)),
  div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
   downloadLink("download_detail_g","Télécharger les répétitions appariées (CSV)"),
   if(!is.null(camp))downloadLink("download_campagne_g","Télécharger toute la simulation de référence (CSV)")),
  tags$details(class="advanced",tags$summary("Informations de reproduction"),p(paste("Graine :",a$seed,"| Durée :",round(a$secondes,2),"s.")),
   p("Cellule vide : non défini ; les échecs ne sont pas remplacés par zéro. Pour AR, cover et rejet sont calculés par inversion, même en l'absence de bornes finies.")))
}
plot_g_est<-function(a){
 t<-a$table;id<-a$plan$id;par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 labs<-ped_short_labels(id)
 if(id=="MC45"){
  d<-t[,c("auc","brier")];if(!any(is.finite(as.matrix(d)))){plot.new();text(.5,.5,"Aucun résultat valide");return(invisible(NULL))}
  barplot(base::t(as.matrix(d)),beside=TRUE,names.arg=labs,ylim=c(0,1.15),col=c("#2878B5","#B64A51"),border=NA,ylab="Indicateur")
  legend("top",c("AUC","Brier"),fill=c("#2878B5","#B64A51"),bty="n",horiz=TRUE);return(invisible(NULL))
 }
 ix<-if(id=="MC44")1:2 else seq_along(a$mesures)
 z<-lapply(ix,function(i){v<-a$mesures[[i]]$estimation;v[is.finite(v)]-t$cible[i]})
 if(!length(unlist(z))){plot.new();text(.5,.5,"Aucune estimation valide");return(invisible(NULL))}
 lim<-if(id=="MC44")range(c(0,unlist(lapply(z,function(x)if(length(x))quantile(x,c(.025,.975))else NA_real_))),na.rm=TRUE)else range(c(unlist(z),0))
 if(diff(lim)==0)lim<-lim+c(-1,1)
 boxplot(z,names=labs[ix],cex.axis=.8,col=c("#2878B5","#B64A51","#00886F","#8172B2")[seq_along(z)],
  ylab="Estimation moins cible",outline=id!="MC44",ylim=lim)
 abline(h=0,lty=2,col="#365652")
}
plot_g_rates<-function(a){
 d<-a$table;id<-a$plan$id;labs<-ped_short_labels(id);par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 if(id=="MC45"){
  z<-base::t(as.matrix(d[,c("cal_int","cal_slope")]))
  if(!any(is.finite(z))){plot.new();text(.5,.5,"Calibration non définie");return(invisible(NULL))}
  lim<-range(c(0,1,z),na.rm=TRUE);barplot(z,beside=TRUE,names.arg=labs,ylim=lim+c(-.1,.2),col=c("#2878B5","#B64A51"),border=NA)
  abline(h=c(0,1),lty=2);legend("top",c("Intercept","Pente"),fill=c("#2878B5","#B64A51"),bty="n",horiz=TRUE);return(invisible(NULL))
 }
 cols<-c("couverture","taux_rejet","validite")
 z<-base::t(as.matrix(d[,cols]))*100
 b<-barplot(z,beside=TRUE,names.arg=labs,cex.names=.8,ylim=c(0,128),yaxt="n",col=c("#2878B5","#B64A51","#00886F"),border=NA,ylab="Pourcentage");axis(2,at=seq(0,100,20),las=1)
 barres_ic(b,z/100,n_valides(a))
 abline(h=95,lty=2);legend("top",c("Couverture","Rejet","Valides"),fill=c("#2878B5","#B64A51","#00886F"),bty="n",horiz=TRUE,cex=.8)
}
