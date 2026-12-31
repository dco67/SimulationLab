# Interface française commune ; l'étudiant n'a besoin que de son navigateur.
QUESTIONS_A<-list(
  MC11=list(t="Un grand échantillon garantit-il une bonne estimation ?",p="La population comprend 50 % de sujets dans chaque strate, de moyennes 90 et 110. Modifiez la composition de l’échantillon, puis son effectif."),
  MC12=list(t="100 individus indépendants ou 100 individus regroupés ?",p="Des personnes appartenant à une même grappe (classe, famille, établissement) peuvent se ressembler. Comparez l’analyse naïve et une analyse tenant compte des grappes."),
  MC13=list(t="Les données manquantes changent-elles nos conclusions ?",p="X est toujours observé et Y est parfois manquant. La moyenne vraie de Y est zéro. Comparez quatre stratégies selon le mécanisme de non-réponse."),
  MC14=list(t="Une amélioration peut-elle apparaître sans traitement ?",p="On sélectionne les participants dont le score initial est faible. Comparez leur changement avant-après avec le changement d’un groupe témoin tiré selon la même règle."),
  MC15=list(t="Que perd-on en découpant un prédicteur continu ?",p="Le seuil de dichotomisation est fixé à l’avance. Comparez la régression sur X continu et la comparaison de deux groupes construits à partir de X.")
)
PRED_A<-list(
  MC11=c("Je préfère observer","La moyenne brute restera biaisée","L’effectif éliminera le biais"),
  MC12=c("Je préfère observer","L’analyse naïve rejettera trop souvent","Les deux analyses seront comparables"),
  MC13=c("Je préfère observer","Les cas disponibles seront biaisés","Les cas disponibles resteront bien centrés"),
  MC14=c("Je préfère observer","Un changement apparaîtra même sans effet","Aucun changement n’apparaîtra"),
  MC15=c("Je préfère observer","La dichotomisation fera perdre de la puissance","Les deux méthodes auront une puissance proche"))
a_pred<-function(id)selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",
   choices=setNames(c("",PRED_A[[id]][-1]),PRED_A[[id]]),width="100%")
a_control<-function(id,...){
  conditionalPanel(paste0("input.experiment === '",id,"'"),
    ...,div(class="prediction",a_pred(id)))
}
a_controls<-function(){
  tagList(
    a_control("MC11",selectInput("a11_n","Effectif de l’échantillon",N_A$MC11,selected=100,width="100%"),
      selectInput("a11_q","Part de la strate à moyenne élevée dans l'échantillon",c("50 % — représentatif"=".5","65 %"=".65","80 %"=".8"),selected=".8",width="100%"),
      div(class="mini-plan",p("Cible : moyenne population 100 ; écart-type intra-strate 10. La composition de la population est connue."))),
    a_control("MC12",selectInput("a12_J","Nombre de grappes",N_A$MC12,selected=30,width="100%"),
      selectInput("a12_m","Participants par grappe",c(5,20),selected=20,width="100%"),
      selectInput("a12_rho","Corrélation intraclasse (ICC)",c("0 — indépendance"="0","0,1"=".1","0,3"=".3","0,6"=".6"),selected=".3",width="100%"),
      selectInput("a12_mu","Moyenne vraie",c("0 — H₀ vraie"="0","0,3 — H₁ vraie"=".3"),width="100%"),
      div(class="mini-plan",p("Grappes indépendantes de taille égale ; variance individuelle totale 1."))),
    a_control("MC13",selectInput("a13_n","Effectif initial",N_A$MC13,selected=200,width="100%"),
      selectInput("a13_mec","Mécanisme de valeurs manquantes",c("MCAR — indépendantes"="MCAR","MAR — dépendent de X observé"="MAR","MNAR — dépendent de Y manquant"="MNAR"),selected="MAR",width="100%"),
      selectInput("a13_r","Proportion manquante attendue",c("20 %"=".2","40 %"=".4"),selected=".4",width="100%"),
      div(class="mini-plan",p("Y = 0,6 X + 0,8 ε, avec X et ε normales standard indépendantes. Imputation multiple : 20 jeux complétés."))),
    a_control("MC14",selectInput("a14_n","Effectif par groupe",N_A$MC14,selected=100,width="100%"),
      selectInput("a14_R","Fidélité des mesures",c("0,4"=".4","0,7"=".7","0,9"=".9"),selected=".4",width="100%"),
      selectInput("a14_q","Sujets sélectionnés au prétest",c("10 % les plus faibles"=".1","25 % les plus faibles"=".25"),width="100%"),
      selectInput("a14_delta","Effet réel du traitement",c("0 — aucun traitement efficace"="0","0,3 — effet réel"=".3"),width="100%"),
      div(class="mini-plan",p("Mesures de variance 1, corrélation prétest–post-test égale à la fidélité. Les deux groupes suivent la même sélection."))),
    a_control("MC15",selectInput("a15_n","Effectif de l’étude",N_A$MC15,selected=200,width="100%"),
      selectInput("a15_beta","Pente réelle (variables standardisées)",c("0 — aucun effet"="0","0,2"=".2","0,5"=".5"),selected=".2",width="100%"),
      selectInput("a15_q","Seuil de dichotomisation fixé",c("Médiane — 50/50"=".5","80e centile — 80/20"=".8"),width="100%"),
      div(class="mini-plan",p("Deux méthodes appliquées aux mêmes observations. Le contraste de groupes est converti en pente sur l’échelle du X continu."))),
    conditionalPanel("['MC11','MC12','MC13','MC14','MC15'].indexOf(input.experiment) !== -1",
      selectInput("B_A","Nombre de répétitions",c("200 — aperçu"="200","500 — exploration"="500","1 000 — plus précis"="1000"),selected="500",width="100%")))
}
plan_a_input<-function(input){
  switch(input$experiment,
    MC11={req(input$a11_n,input$a11_q);plan_a11(as.numeric(input$a11_n),as.numeric(input$a11_q))},
    MC12={req(input$a12_J,input$a12_m,input$a12_rho,input$a12_mu);plan_a12(as.numeric(input$a12_J),as.numeric(input$a12_m),as.numeric(input$a12_rho),as.numeric(input$a12_mu))},
    MC13={req(input$a13_n,input$a13_mec,input$a13_r);plan_a13(as.numeric(input$a13_n),input$a13_mec,as.numeric(input$a13_r))},
    MC14={req(input$a14_n,input$a14_R,input$a14_q,input$a14_delta);plan_a14(as.numeric(input$a14_n),as.numeric(input$a14_R),as.numeric(input$a14_q),as.numeric(input$a14_delta))},
    MC15={req(input$a15_n,input$a15_beta,input$a15_q);plan_a15(as.numeric(input$a15_n),as.numeric(input$a15_beta),as.numeric(input$a15_q))})
}
a_param<-function(p) switch(p$id,
  MC11=paste0("n = ",p$n," · strate haute = ",round(100*p$q)," %"),
  MC12=paste0(p$J," grappes × ",p$m," sujets · ICC = ",p$rho," · moyenne vraie = ",p$mu," · effet de plan = ",round(1+(p$m-1)*p$rho,2)),
  MC13=paste0("n = ",p$n," · ",p$mecanisme," · ",100*p$manquant," % manquants attendus · ",p$M," imputations"),
  MC14=paste0("n = ",p$n," par groupe · fidélité = ",p$R," · sélection : ",100*p$q," % · effet vrai = ",p$delta),
  MC15=paste0("n = ",p$n," · pente vraie = ",p$beta," · seuil : ",p$q*100,"e centile"))
LECTURE_A<-list(
 MC11=c("Les deux méthodes visent la moyenne de la population, et non celle du groupe recruté. Le biais de composition reste présent lorsqu’on augmente n ; la précision peut donc augmenter autour d’une mauvaise valeur.",
        "La post-stratification utilise la proportion vraie de chaque strate et un IC z conditionnel avec sigma intra connu ; la brute utilise aussi un IC z avec variance du recrutement connue. Ces hypothèses de variance connue isolent le biais de sélection. Une strate absente rend la correction impossible.",
        "À essayer : fixez 80 % pour la strate élevée, puis passez de 30 à 10 000 observations. Revenez ensuite à 50 %."),
 MC12=c("La moyenne est identique pour les deux méthodes. En présence de dépendance, l’erreur standard naïve peut sous-estimer l’incertitude, générant trop de rejets sous H₀.",
        "Avec des grappes indépendantes de même taille, le test t des moyennes de grappes est exact sous le modèle normal. L’effet de plan vaut 1 + (m − 1) ICC. Ce n’est pas une règle universelle pour des tailles de grappe inégales ou informatives.",
        "À essayer : fixez l’effet réel à 0, augmentez l’ICC et la taille des grappes. Comparez ensuite le gain de puissance en augmentant le nombre de grappes."),
 MC13=c("MCAR : absence indépendante ; MAR : absence expliquée par X observé ; MNAR : absence liée à Y non observé, même à X fixé. Les trois peuvent donner la même proportion de valeurs manquantes mais pas le même biais.",
        "La moyenne imputée égale la moyenne des cas disponibles : traiter les imputations simples comme de vraies observations sous-estime l’incertitude. L’imputation multiple de régression normale utilise 20 tirages postérieurs et combine estimations et variances selon Rubin avec degrés de liberté ajustés. Elle suppose ici un modèle correct et MAR ; elle n'identifie pas automatiquement MNAR.",
        "À essayer : gardez le taux manquant à 40 %, comparez MCAR, MAR et MNAR, puis augmentez n. L’oracle montre l’analyse qui serait possible sans données manquantes."),
 MC14=c("Un score très faible combine souvent une valeur vraie faible et une erreur de mesure négative. À la mesure suivante, cette erreur n’est pas reproduite à l’identique ; le changement moyen peut être positif sans effet de traitement.",
        "Le groupe témoin subit la même sélection, le même modèle et la même régression vers la moyenne. La différence des changements estime donc le véritable effet dans ce modèle, contrairement à une simple comparaison avant-après. En pratique, un contrôle seul ne garantit pas la causalité sans un plan d'étude approprié.",
        "À essayer : fixez l’effet vrai à 0, sélectionnez 10 % et passez d’une fidélité de 0,9 à 0,4. Comparez les deux estimations."),
 MC15=c("Découper le prédicteur en deux groupes supprime les écarts entre sujets de chaque catégorie. Le test t de Welch compare les groupes ; la régression continue utilise toutes les valeurs de X.",
        "Pour comparer le même paramètre, la différence des moyennes est divisée par le contraste théorique des moyennes de X dans les deux groupes. Celui-ci est connu par construction sous normalité ; cette correction n’est pas automatiquement disponible dans une étude réelle. Les seuils sont fixés et ne sont pas sélectionnés pour optimiser p.",
        "À essayer : fixez la pente à 0,2 et comparez 50/50 à 80/20. Augmentez l’effectif ; la perte d’information peut se traduire par une baisse de puissance."))
resultats_a<-function(ans){
  p<-ans$plan;t<-ans$table;ref<-ans$ref;camp<-ans$campagne
  fmt<-function(x)if(is.na(x))"—"else formatC(x,format="f",digits=3,decimal.mark=",")
  cell<-function(val,th=NA_real_,emp=NA_real_,pc=FALSE){
    f<-if(pc)pct else fmt
    tags$td(tags$strong(f(val)),if(!is.na(th))tags$small(paste("Théorie :",f(th))),
      if(!is.na(emp))tags$small(paste("Référence :",f(emp))))
  }
  emp<-function(k,i)if(is.null(camp))NA_real_ else camp[[k]][i]
  lignes<-lapply(seq_len(nrow(t)),function(i)tags$tr(tags$th(scope="row",t$methode[i]),
    cell(t$moyenne[i],ref$moyenne_theorie[i],emp("moyenne",i)),
    cell(t$biais[i]),cell(t$RMSE[i],emp=emp("RMSE",i)),
    cell(t$couverture[i],ref$couverture_theorie[i],emp("couverture",i),TRUE),
    cell(t$taux_rejet[i],ref$rejet_theorie[i],emp("taux_rejet",i),TRUE),
    tags$td(paste0(t$nb_valides[i],"/",ans$B),if(t$nb_invalides[i]>0)tags$small(paste(t$nb_invalides[i],"non valides")))))
  div(class="panel results-panel",
    div(class="result-heading",div(tags$span(class="eyebrow",paste0(p$id," · Résultats de votre simulation")),
        h2(NOMS_A[[p$id]]),tags$p(class="subtle",a_param(p)),
        tags$p(paste("Valeur cible :",fmt(p$cible)))),
      div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("études"))),
    if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction : "),ans$prediction),
    plotOutput("plot_a_est",height="320px"),
    tags$p(class="hint","Distribution des estimations valides. La ligne horizontale pointillée représente la vraie valeur de population. Les points extrêmes sont conservés."),
    plotOutput("plot_a_taux",height="300px"),
    tags$p(class="hint","Les barres représentent la couverture des IC à 95 % et le taux de rejet ; les traits noirs, leur marge d’erreur Monte-Carlo à 95 %. Sous H₀ vraie, le taux de rejet mesure l’erreur de type I. Sinon, il mesure la puissance (sous réserve d’un test valide)."),
    div(class="table-wrap",tags$table(class="result-table",
      tags$thead(tags$tr(tags$th("Méthode"),tags$th("Moyenne"),tags$th("Biais"),tags$th("RMSE"),tags$th("Couverture"),tags$th("Rejet"),tags$th("Études valides"))),
      tags$tbody(lignes))),
    if(!is.null(camp))tags$p(class="hint",paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions dans la simulation de référence indépendante. Les valeurs ne sont pas des réponses à reproduire exactement.")) else
      tags$p(class="hint","La simulation de référence n’est pas encore installée. Les repères théoriques disponibles sont indiqués dans le tableau."),
    if(p$id=="MC13"){
      tags$p(paste0("Proportion de valeurs manquantes réalisée : ",pct(ans$aux$proportion_manquante),"."))
    } else if(p$id=="MC14"){
      tags$p(paste0("Changement moyen du groupe témoin : ",fmt(ans$aux$changement_temoin),"."))
    } else NULL,
    div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_A[[p$id]],tags$p)),
    div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
      downloadLink("download_detail_a","Télécharger les études appariées (CSV)"),
      if(!is.null(camp))downloadLink("download_campagne_a","Télécharger toute la simulation de référence (CSV)")),
    tags$details(class="advanced",tags$summary("Informations de reproduction"),
      tags$p(paste("Graine :",ans$seed,"| Durée :",round(ans$secondes,2),"s.")),
      tags$p("Les intervalles de chaque étude portent sur la cible de population. Les erreurs Monte-Carlo du bilan quantifient l'incertitude due au nombre d'études simulées. Elles sont incluses dans le CSV. Une différence entre simulation et théorie peut refléter cette incertitude.")))
}
