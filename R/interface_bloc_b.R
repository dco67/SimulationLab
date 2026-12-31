QUESTIONS_B<-list(
 MC16=list(t="Deux prédicteurs redondants, une conclusion fragile ?",p="Estimez deux pentes, leur somme et leur différence sur les mêmes données. Faites varier la corrélation des prédicteurs."),
 MC17=list(t="Significatif dans un groupe mais pas dans l’autre : une interaction ?",p="Comparez les pentes de deux groupes et testez directement leur différence."),
 MC18=list(t="Un effet indirect apparent est-il nécessairement une médiation ?",p="Comparez le produit des chemins a et b avec et sans ajustement pour un facteur confondant Z observé."),
 MC19=list(t="Alpha et oméga mesurent-ils toujours la même fidélité ?",p="Comparez deux coefficients de fidélité à la proportion de variance du score somme réellement attribuable au facteur."),
 MC20=list(t="Que devient une méta-analyse si certaines études restent inédites ?",p="Les études positives significatives sont toujours publiées. Les autres ont une probabilité de publication réglable. Comparez la synthèse complète à celle des seules études publiées."))
PRED_B<-list(
 MC16=c("Je préfère observer","Les pentes individuelles deviennent imprécises","Toutes les estimations se dégradent de la même façon"),
 MC17=c("Je préfère observer","Deux significativités différentes prouvent une interaction","Il faut tester la différence des pentes"),
 MC18=c("Je préfère observer","Le facteur Z peut créer un effet indirect apparent","L'ajustement ne change rien"),
 MC19=c("Je préfère observer","Les coefficients peuvent diverger de la fidélité réelle","Les deux coefficients sont toujours exacts"),
 MC20=c("Je préfère observer","La sélection peut gonfler l’effet moyen publié","La méta-analyse est insensible à la sélection"))
b_control<-function(id,...){
 conditionalPanel(paste0("input.experiment === '",id,"'"),...,
  div(class="prediction",selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",choices=setNames(c("",PRED_B[[id]][-1]),PRED_B[[id]]),width="100%")))
}
b_sel<-function(id,label,values,selected=values[1])selectInput(id,label,values,selected=selected,width="100%")
b_controls<-function(){
 tagList(
 b_control("MC16",b_sel("b16_n","Effectif",N_B$MC16,50),b_sel("b16_rho","Corrélation entre X1 et X2",c(0,.5,.9,.99),.9),
  b_sel("b16_b","Pente vraie de chaque prédicteur",c(0,.3),.3),
  div(class="mini-plan",p("Deux prédicteurs normaux standardisés ; Y = β(X1 + X2) + ε, erreur indépendante de variance 1."))),
 b_control("MC17",b_sel("b17_n","Effectif par groupe",N_B$MC17,30),b_sel("b17_beta","Pente moyenne vraie",c(0,.3),.3),
  b_sel("b17_delta","Demi-différence des pentes (δ)",c(0,.3,.6),0),
  div(class="mini-plan",p("Pentes vraies A = β − δ et B = β + δ. Deux groupes indépendants, erreurs normales de variance 1."))),
 b_control("MC18",b_sel("b18_n","Effectif",N_B$MC18,200),b_sel("b18_a","Chemin X → M (a)",c(0,.4),.4),
  b_sel("b18_b","Chemin M → Y (b)",c(0,.4),0),b_sel("b18_gamma","Effet de Z sur M et Y",c(0,.5),.5),
  div(class="mini-plan",p("M = aX + γZ + εM ; Y = 0,2X + bM + γZ + εY. X, Z et les erreurs sont indépendants, normaux standard."))),
 b_control("MC19",b_sel("b19_n","Effectif",N_B$MC19,100),b_sel("b19_k","Nombre d’items",c(6,10),6),
  b_sel("b19_profil","Saturations factorielles",c("Égal","Hétérogène"),"Hétérogène"),
  b_sel("b19_local","Corrélation des erreurs des items 1 et 2",c(0,.3),0),
  div(class="mini-plan",p("Items continus normaux de variance 1 ; saturations 0,65 ou réparties de 0,35 à 0,85. Un facteur commun."))),
 b_control("MC20",b_sel("b20_K","Nombre d’études réalisées",c(10,50,100),50),b_sel("b20_n","Effectif par groupe et par étude",N_B$MC20,30),
  b_sel("b20_delta","Différence moyenne vraie",c(0,.2,.5),0),
  b_sel("b20_retention","Probabilité de publication des autres études",c("10 %"=".1","50 %"=".5","100 %"="1"),".1"),
  div(class="mini-plan",p("Toutes les études ont la même variance connue et le même effet vrai. Les effets positifs avec z > 1,96 sont toujours publiés."))),
 conditionalPanel("['MC16','MC17','MC18','MC19','MC20'].indexOf(input.experiment) !== -1",
  b_sel("B_B","Nombre de répétitions",c("200 — aperçu"="200","500 — exploration"="500","1 000 — plus précis"="1000"),"500")))
}
plan_b_input<-function(input){
 num<-function(id){v<-input[[id]];req(v);as.numeric(v)}
 switch(input$experiment,
 MC16=plan_b16(num("b16_n"),num("b16_rho"),num("b16_b")),
 MC17=plan_b17(num("b17_n"),num("b17_beta"),num("b17_delta")),
 MC18=plan_b18(num("b18_n"),num("b18_a"),num("b18_b"),num("b18_gamma")),
 MC19={req(input$b19_profil);plan_b19(num("b19_n"),num("b19_k"),input$b19_profil,num("b19_local"))},
 MC20=plan_b20(num("b20_n"),num("b20_K"),num("b20_delta"),num("b20_retention")))
}
b_param<-function(p)switch(p$id,
 MC16=paste("n =",p$n,"· corrélation =",p$rho,"· β =",p$b),
 MC17=paste("n =",p$n,"par groupe · β =",p$beta,"· δ =",p$delta),
 MC18=paste("n =",p$n,"· a =",p$a,"· b =",p$b,"· γ =",p$gamma),
 MC19=paste("n =",p$n,"·",p$k,"items ·",p$profil,"· corrélation résiduelle =",p$local),
 MC20=paste(p$K,"études · n =",p$n,"par groupe · effet =",p$delta,"· autres études publiées :",100*p$retention,"%"))
LECTURE_B<-list(
 MC16=c("La colinéarité ne biaise pas les pentes dans ce modèle correctement spécifié, mais augmente leur variance. Leur somme peut rester précise tandis que leur différence devient très imprécise. Le test F conjoint peut rejeter même si les tests individuels ne rejettent pas.",
  "Le VIF de population vaut 1/(1 − ρ²). Les quatre contrastes ont des cibles distinctes et des IC t exacts. La différence des pentes est nulle dans toutes les configurations proposées.",
  "À essayer : β = 0,3 ; passez de ρ = 0 à 0,99. Comparez les erreurs, les taux de rejet et le test F conjoint."),
 MC17=c("La significativité d'une pente dépend de son estimation et de sa précision. Une pente significative dans un groupe et non dans l'autre ne constitue pas un test de leur différence.",
  "Les pentes par groupe et leur différence sont estimées avec une variance résiduelle commune. Le modèle additif ignore l'interaction et vise ici la pente moyenne ; son IC ne bénéficie de la garantie exacte que si δ = 0.",
  "À essayer : β = 0,3, δ = 0, n = 30. Observez les discordances de significativité sans interaction. Augmentez ensuite δ."),
 MC18=c("Le produit a × b mesure l’effet indirect dans ce modèle structurel linéaire. Si Z influence M et Y, ignorer Z peut biaiser le chemin b. L’ajustement est correct ici parce que le modèle et Z sont connus par construction.",
  "Les IC de Sobel utilisent une approximation normale du produit. Ils peuvent mal se comporter près de zéro, surtout lorsque les deux chemins sont nuls. Le test conjoint des deux chemins est présenté séparément, et n'est pas un IC du produit.",
  "À essayer : a = 0,4, b = 0 ; comparez γ = 0 et 0,5. Puis essayez deux chemins nuls et un effectif réduit."),
 MC19=c("La cible est la proportion de la variance du score somme due au facteur commun. Alpha coïncide avec cette cible sous certaines hypothèses (ici saturations égales et erreurs indépendantes), pas en général.",
  "Oméga est estimé ici par un modèle à un facteur ajusté aux covariances hors diagonale par moindres carrés, avec saturations non négatives et variances uniques non négatives. Les erreurs corrélées violent son hypothèse d'indépendance locale. Les limites de population correspondent aux mêmes formules appliquées à la vraie matrice de covariance ; elles ne sont pas des moyennes exactes d'échantillonnage.",
  "Aucun IC ni test de significativité n’est construit ici. Examinez plutôt biais, RMSE, convergence et résidus. À essayer : saturations égales puis hétérogènes, avec et sans corrélation résiduelle."),
 MC20=c("Une méta-analyse ne corrige pas automatiquement le biais de sélection. Retenir préférentiellement les effets positifs significatifs peut gonfler l’estimation malgré un effet vrai nul.",
  "Le modèle utilise des estimations normales indépendantes de variance connue et identique ; la synthèse à effet commun est une moyenne pondérée à poids égaux. Les IC usuels ne corrigent pas la sélection. Les synthèses sans aucune publication sont indéfinies et comptées séparément.",
  "À essayer : effet vrai nul, 10 % de publication des autres études. Augmentez K, puis passez à 100 %. Davantage d'études publiées ne garantit pas la disparition du biais."))
resultats_b<-function(ans){
 p<-ans$plan;t<-ans$table;ref<-ans$ref;camp<-ans$campagne;fid<-p$id=="MC19"
 fmt<-function(x)if(length(x)==0||is.na(x))"—"else formatC(x,digits=3,format="f",decimal.mark=",")
 pc<-function(x)if(is.na(x))"—"else pct(x)
 emp<-function(k,i)if(is.null(camp))NA_real_ else camp[[k]][i]
 cell<-function(v,th=NA_real_,e=NA_real_,f=fmt)tags$td(tags$strong(f(v)),if(!is.na(th))tags$small(paste("Théorie :",f(th))),if(!is.na(e))tags$small(paste("Référence :",f(e))))
 lignes<-lapply(seq_len(nrow(t)),function(i)tags$tr(
  tags$th(scope="row",paste0(i,". ",t$methode[i])),cell(t$cible[i]),
  cell(t$moyenne[i],ref$moyenne_theorie[i],emp("moyenne",i)),
  cell(t$biais[i]),cell(t$RMSE[i],e=emp("RMSE",i)),
  if(fid)cell(ref$limite_population[i])else tagList(cell(t$couverture[i],ref$couverture_theorie[i],emp("couverture",i),pc),cell(t$taux_rejet[i],ref$rejet_theorie[i],emp("taux_rejet",i),pc)),
  tags$td(paste0(t$nb_valides[i],"/",ans$B))))
 aux<-ans$aux
 extra<-switch(p$id,
  MC16=paste("VIF moyen :",fmt(aux$VIF_moyen),"· VIF de population :",fmt(aux$VIF_population),"· rejet du test F conjoint :",pc(aux$rejet_F_joint)),
  MC17=paste("Significativités discordantes :",pc(aux$significativite_discordante),"· interaction significative :",pc(aux$rejet_interaction),"· discordance sans interaction significative :",pc(aux$discordance_sans_interaction)),
  MC18=paste("Test conjoint des deux chemins — sans ajustement :",pc(aux$rejet_conjoint_brut),"· avec ajustement :",pc(aux$rejet_conjoint_ajuste)),
  MC19=paste("Convergence :",pc(aux$proportion_convergence),"· ajustements convergés à la frontière (sur toutes les études) :",pc(aux$frontiere),"· résidu standardisé RMS hors diagonale :",fmt(aux$SRMR_hors_diagonale)),
  MC20=paste("Études publiées :",pc(aux$proportion_publiee),"· nombre moyen :",fmt(aux$nb_etudes_publiees),"· aucune étude publiée :",pc(aux$aucune_publication)))
 div(class="panel results-panel",
  div(class="result-heading",div(tags$span(class="eyebrow",paste0(p$id," · Résultats de votre simulation")),h2(NOMS_B[[p$id]]),tags$p(class="subtle",b_param(p))),
   div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
  if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction : "),ans$prediction),
  plotOutput("plot_b_est",height="320px"),
  tags$p(class="hint","Chaque boîte représente estimation moins cible de population. La ligne zéro signifie absence d’erreur ; les points extrêmes sont conservés."),
  if(!fid)tagList(plotOutput("plot_b_taux",height="300px"),tags$p(class="hint","Couverture de l’IC à 95 % et rejet de la valeur zéro, parmi les IC valides. Pour chaque méthode, le rejet doit être interprété par rapport à sa propre cible, au modèle et à la validité de l’IC.")),
  div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Méthode"),tags$th("Cible"),tags$th("Moyenne"),tags$th("Biais"),tags$th("RMSE"),if(fid)tags$th("Limite population")else tagList(tags$th("Couverture"),tags$th("Rejet")),tags$th("Valides"))),tags$tbody(lignes))),
  div(class="callout",extra),
  tags$p(class="hint",if(is.null(camp))"Simulation de référence non installée ; seuls les repères théoriques disponibles sont affichés."else paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions dans la campagne indépendante de référence.")),
  div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_B[[p$id]],tags$p)),
  div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
   downloadLink("download_detail_b","Télécharger les répétitions appariées (CSV)"),
   if(!is.null(camp))downloadLink("download_campagne_b","Télécharger toute la simulation de référence (CSV)")),
  tags$details(class="advanced",tags$summary("Informations de reproduction"),
   tags$p(paste("Graine :",ans$seed,"| Durée :",round(ans$secondes,2),"s.")),
   tags$p("Le CSV comprend la cible, les erreurs Monte-Carlo et les nombres de répétitions et d’intervalles valides. Une cellule vide signifie non défini ou non calculé, jamais zéro.")))
}
