QUESTIONS_C<-list(
 MC21=list(t="Même pente, conclusions différentes ?",p="Comparez les intervalles classiques aux intervalles utilisant HC3 lorsque la variance des erreurs dépend de X."),
 MC22=list(t="Une droite peut-elle donner une mauvaise réponse ?",p="Estimez la moyenne de Y à X = 2 avec une droite et un modèle quadratique, sur les mêmes échantillons."),
 MC23=list(t="Tous les points atypiques ont-ils la même influence ?",p="Comparez les moindres carrés à deux variantes de Huber lorsque certaines réponses ou certains prédicteurs sont contaminés."),
 MC24=list(t="Comment estimer un effet lorsque les événements sont rares ?",p="Comparez le log-rapport de cotes du modèle logistique saturé au log-rapport corrigé de 0,5 ; comptez les estimations impossibles."),
 MC25=list(t="Ajuster pour davantage de variables peut-il introduire un biais ?",p="Comparez la pente brute, la pente ajustée pour le collisionneur C et l’ajustement oracle pour U."))
PRED_C<-list(
 MC21=c("Je préfère observer","HC3 peut améliorer la couverture","Les deux intervalles restent toujours exacts"),
 MC22=c("Je préfère observer","La courbure peut biaiser la droite à X = 2","Augmenter n supprime toujours ce biais"),
 MC23=c("Je préfère observer","Huber résiste surtout aux grandes erreurs verticales","Huber résiste toujours au mauvais levier"),
 MC24=c("Je préfère observer","Des estimations ML peuvent être impossibles","Toutes les estimations ML sont finies"),
 MC25=c("Je préfère observer","Ajuster pour C peut créer une pente négative","Tout ajustement réduit le biais"))
c_control<-function(id,...)conditionalPanel(paste0("input.experiment === '",id,"'"),...,
 div(class="prediction",selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",choices=setNames(c("",PRED_C[[id]][-1]),PRED_C[[id]]),width="100%")))
c_sel<-function(id,label,values,selected=values[1])selectInput(id,label,values,selected=selected,width="100%")
c_controls<-function()tagList(
 c_control("MC21",c_sel("c21_n","Effectif",N_C$MC21,30),c_sel("c21_h","Hétéroscédasticité (h)",c("Aucune"="0","Modérée (2)"="2","Forte (8)"="8"),"0"),
  c_sel("c21_beta","Pente vraie",c(0,.3),0),
  div(class="mini-plan",p("X normal standard ; Y = βX + ε. Variance des erreurs = (1 + hX²)/(1 + h)."))),
 c_control("MC22",c_sel("c22_n","Effectif",N_C$MC22,30),c_sel("c22_gamma","Courbure (γ)",c(0,.3,.8),0),
  div(class="mini-plan",p("Y = 0,3X + γ(X² − 1) + ε ; X et ε normaux standard indépendants. Cible : moyenne conditionnelle de Y lorsque X = 2."))),
 c_control("MC23",c_sel("c23_n","Effectif",N_C$MC23,100),c_sel("c23_type","Type de contamination",c("Verticale","Levier"),"Verticale"),
  c_sel("c23_prop","Proportion de points contaminés",c("0 %"="0","10 %"=".1","20 %"=".2"),"0"),
  div(class="mini-plan",p("Pente du processus propre : 0,5. Contamination verticale : Y ± 10 ; mauvais levier : X = ±6, pente opposée. Aucun IC."))),
 c_control("MC24",c_sel("c24_n","Effectif par groupe",N_C$MC24,25),c_sel("c24_p0","Probabilité de l’événement (groupe 0)",c("2 %"=".02","10 %"=".1","30 %"=".3"),".02"),
  c_sel("c24_or","Rapport de cotes vrai (OR)",c(1,2),1),
  div(class="mini-plan",p("Deux groupes binomiaux indépendants. OR = 1 ou 2 ; cible : log(OR). IC de Wald approximatifs."))),
 c_control("MC25",c_sel("c25_n","Effectif",N_C$MC25,200),c_sel("c25_a","Force des deux liens vers C",c(0,.5,1),0),
  c_sel("c25_beta","Effet direct vrai",c(0,.3),0),
  div(class="mini-plan",p("X et U indépendants. C = aX + aU + εC ; Y = βX + 0,6U + εY. Les erreurs sont normales standard indépendantes."))),
 conditionalPanel("['MC21','MC22','MC23','MC24','MC25'].indexOf(input.experiment) !== -1",
  c_sel("B_C","Nombre de répétitions",c("200 — aperçu"="200","500 — exploration"="500","1 000 — plus précis"="1000"),"500")))
plan_c_input<-function(input){
 num<-function(id){v<-input[[id]];req(v);as.numeric(v)}
 switch(input$experiment,
 MC21=plan_c21(num("c21_n"),num("c21_h"),num("c21_beta")),
 MC22=plan_c22(num("c22_n"),num("c22_gamma")),
 MC23={req(input$c23_type);plan_c23(num("c23_n"),input$c23_type,num("c23_prop"))},
 MC24={o<-num("c24_or");choix(o,c(1,2),"rapport de cotes");plan_c24(num("c24_n"),num("c24_p0"),log(o))},
 MC25=plan_c25(num("c25_n"),num("c25_a"),num("c25_beta")))
}
c_param<-function(p)switch(p$id,
 MC21=paste("n =",p$n,"· h =",p$h,"· β =",p$beta),
 MC22=paste("n =",p$n,"· γ =",p$gamma,"· moyenne à X = 2"),
 MC23=paste("n =",p$n,"· contamination",p$contamination,"·",100*p$proportion,"%"),
 MC24=paste("n =",p$n,"par groupe · risque initial",100*p$p0,"% · OR =",exp(p$beta)),
 MC25=paste("n =",p$n,"· a =",p$a,"· β =",p$beta))
LECTURE_C<-list(
 MC21=c("Les deux lignes utilisent strictement les mêmes pentes MCO. Avec une moyenne conditionnelle correcte, l’hétéroscédasticité ne biaise pas la pente mais peut fausser son erreur standard classique.",
 "HC3 corrige la variance estimée en tenant compte du levier. Le quantile t utilisé reste une approximation sous hétéroscédasticité ; il ne garantit pas une couverture exacte. Comparez la couverture à 95 % et la largeur.",
 "Sous β = 0, le rejet de zéro est une erreur de type I ; sous β ≠ 0, il mesure la détection de l’effet."),
 MC22=c("La cible est la moyenne conditionnelle à X = 2, pas la prédiction d’un nouvel individu. Elle vaut 0,6 + 3γ. La droite projette la courbe sur une fonction linéaire dont la valeur de population en X = 2 est 0,6.",
 "Même un très grand échantillon ne rend pas le modèle linéaire correct. Une faible dispersion autour d’une mauvaise cible peut réduire la couverture. L’IC du modèle quadratique est exact sous le modèle normal posé.",
 "Examinez les erreurs par rapport à la vraie moyenne conditionnelle ; la cible de modèle de la droite n’est pas la cible scientifique si γ ≠ 0."),
 MC23=c("La cible est la pente 0,5 du mécanisme propre. Les points grossièrement aberrants en Y peuvent gonfler la variance MCO ; les mauvais leviers modifient aussi la relation.",
 "Huber utilise une échelle MAD fixe estimée sur les résidus initiaux, et réduit le poids des grandes erreurs. La troisième méthode ajoute des poids externes en X, adaptés à la distribution standardisée connue. Ce n’est pas une garantie générale de robustesse.",
 "Aucun IC ni test de significativité : comparez biais, RMSE et taux d’estimations valides. Une absence de convergence est comptée explicitement, non remplacée par zéro."),
 MC24=c("Le maximum de vraisemblance logistique 2×2 n'a pas d'estimation finie si l’une des quatre cellules vaut zéro. La validité et la couverture parmi toutes les études sont donc essentielles, en plus des statistiques parmi les seules estimations valides.",
 "Dans ce modèle saturé à deux groupes, l’estimation de Firth correspond à l’ajout de 0,5 à chacune des quatre cellules. Les IC sont des IC de Wald approximatifs sur l’échelle log(OR), et non les IC de vraisemblance pénalisée de Firth.",
 "Les valeurs théoriques reposent sur l’énumération exacte des deux lois binomiales. Les intervalles approximatifs peuvent rester mal calibrés malgré des estimations toujours finies."),
 MC25=c("Le collisionneur C est une conséquence commune de X et U. Le contrôler peut ouvrir une association entre X et U, puis biaiser le coefficient de X vers β − 0,6a²/(1+a²).",
 "La cible causale reste β pour les trois méthodes. Le coefficient de population du modèle ajusté pour C constitue une cible statistique différente. Un IC peut couvrir correctement ce coefficient, tout en manquant l’effet causal.",
 "L’oracle ajuste pour U, une variable connue seulement parce que nous avons construit les données. Si β = 0, le rejet du modèle ajusté pour C peut refléter un coefficient statistique non nul, et non un effet causal réel."))
resultats_c<-function(ans){
 p<-ans$plan;t<-ans$table;ref<-ans$ref;camp<-ans$campagne;noic<-p$id=="MC23"
 fmt<-function(x)if(length(x)==0||is.na(x))"—"else formatC(x,digits=3,format="f",decimal.mark=",")
 pc<-function(x)if(length(x)==0||is.na(x))"—"else pct(x)
 emp<-function(k,i)if(is.null(camp))NA_real_ else camp[[k]][i]
 cell<-function(v,th=NA_real_,e=NA_real_,f=fmt)tags$td(tags$strong(f(v)),
  if(!is.na(th))tags$small(paste("Théorie :",f(th))),if(!is.na(e))tags$small(paste("Référence :",f(e))))
 lignes<-lapply(seq_len(nrow(t)),function(i)tags$tr(
  tags$th(scope="row",paste0(i,". ",t$methode[i])),cell(t$cible[i]),
  if(p$id%in%c("MC22","MC25"))cell(t$cible_modele[i]),
  cell(t$moyenne[i],ref$moyenne_theorie[i],emp("moyenne",i)),cell(t$biais[i]),cell(t$RMSE[i],e=emp("RMSE",i)),
  if(!noic)tagList(cell(t$couverture[i],ref$couverture_theorie[i],emp("couverture",i),pc),
    if(p$id=="MC24")cell(t$couverture_toutes[i],e=emp("couverture_toutes",i),f=pc),
    if(p$id=="MC25")cell(t$couverture_modele[i],ref$couverture_modele_theorie[i],emp("couverture_modele",i),pc),
    cell(t$taux_rejet[i],ref$rejet_theorie[i],emp("taux_rejet",i),pc),cell(t$largeur_moyenne[i])),
  cell(t$validite[i],ref$validite_theorie[i],emp("validite",i),pc)))
 div(class="panel results-panel",
  div(class="result-heading",div(tags$span(class="eyebrow",paste0(p$id," · Résultats de votre simulation")),h2(NOMS_C[[p$id]]),tags$p(class="subtle",c_param(p))),
   div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
  if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction : "),ans$prediction),
  plotOutput("plot_c_est",height="320px"),
  tags$p(class="hint","Erreurs d’estimation par rapport à la cible scientifique. Seules les estimations finies sont représentées. La proportion valide apparaît dans le tableau."),
  if(!noic)tagList(plotOutput("plot_c_taux",height="300px"),tags$p(class="hint","Couverture de la cible scientifique et rejet de zéro parmi les IC valides. Comparez la couverture à 95 %. MC24 : examinez aussi la couverture sur toutes les études.")),
  div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Méthode"),tags$th("Cible scientifique"),
   if(p$id%in%c("MC22","MC25"))tags$th("Cible du modèle"),tags$th("Moyenne"),tags$th("Biais"),tags$th("RMSE"),
   if(!noic)tagList(tags$th("Couverture"),if(p$id=="MC24")tags$th("Couverture toutes études"),
    if(p$id=="MC25")tags$th("Couverture cible modèle"),tags$th("Rejet de zéro"),tags$th("Largeur IC")),tags$th("Estimations valides"))),tags$tbody(lignes))),
  tags$p(class="hint",if(is.null(camp))"Simulation de référence non installée."else paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions par condition dans la simulation de référence.")),
  div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_C[[p$id]],tags$p)),
  div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
   downloadLink("download_detail_c","Télécharger les répétitions appariées (CSV)"),
   if(!is.null(camp))downloadLink("download_campagne_c","Télécharger toute la simulation de référence (CSV)")),
  tags$details(class="advanced",tags$summary("Informations de reproduction"),tags$p(paste("Graine :",ans$seed,"| Durée :",round(ans$secondes,2),"s.")),
   tags$p("Les CSV indiquent les cibles, les nombres valides, les IC et la couverture parmi les études valides. Cellule vide : non défini, jamais zéro.")))
}
