resultats_over<-function(ans){
  p<-ans$plan;r<-ans$table;ref<-ans$ref;sel<-ans$selections
  fmt<-function(x)formatC(x,format="f",digits=3,decimal.mark=",")
  cell<-function(x,mc,th)tags$td(tags$strong(fmt(x)),tags$small(paste("Théorie :",fmt(th))),
    tags$small(paste("Erreur MC :",fmt(mc))))
  lignes<-lapply(seq_len(nrow(r)),function(i)tags$tr(
    tags$th(scope="row",r$methode[i],tags$small(paste(ref$nb_pred[i],"prédicteurs"))),
    cell(r$train[i],r$train_MCSE[i],ref$train_theorie[i]),
    cell(r$cv[i],r$cv_MCSE[i],ref$cv_theorie[i]),
    cell(r$test[i],r$test_MCSE[i],ref$test_theorie[i]),
    cell(r$risque[i],r$risque_MCSE[i],ref$test_theorie[i])))
  div(class="panel results-panel",
    div(class="result-heading",
      div(tags$span(class="eyebrow","MC10 · Résultats de votre simulation"),
        h2("Un meilleur ajustement garantit-il une meilleure prédiction ?"),
        p(class="subtle",paste0("n entraînement = ",p$n," · n test = ",p$n_test,
          " · ",p$nb_pred," prédicteurs disponibles · R² population = ",fmt(p$signal)))),
      div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
    if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction pour le modèle complet : "),ans$prediction,". Confrontez-la aux résultats."),
    plotOutput("plot_over",height="350px"),
    p(class="hint","MSE : moyenne des erreurs de prédiction au carré ; plus petite = meilleure prédiction. Les barres représentent les moyennes simulées. Les losanges représentent les espérances théoriques sous le modèle normal. La ligne pointillée indique la variance irréductible du bruit."),
    div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(
      tags$th("Modèle"),tags$th("MSE entraînement"),tags$th("MSE validation croisée"),
      tags$th("MSE test indépendant"),tags$th("Risque test exact"))),tags$tbody(lignes))),
    p(class="hint",paste0("Validation croisée en ",p$K," plis : chaque modèle de pli est entraîné sur ",p$n*(p$K-1)/p$K,
      " observations, puis évalué sur celles laissées de côté. Le modèle final est réentraîné sur les ",p$n,
      " observations avant d’être évalué sur le test indépendant. Le risque exact est l’erreur moyenne conditionnelle du modèle final sur une infinité de nouveaux sujets ; le test indépendant l’estime.")),
    h3("Si l’on doit choisir un modèle"),
    p("Le choix est effectué soit avec l’erreur d’entraînement, soit avec l’erreur de validation croisée. Le jeu de test indépendant ne participe jamais au choix."),
    div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(
      tags$th("Règle de sélection"),tags$th("Modèle complet retenu"),tags$th("MSE sur test après sélection"))),
      tags$tbody(lapply(seq_len(nrow(sel)),function(i)tags$tr(
        tags$th(scope="row",sel$regle[i]),tags$td(pct(sel$proportion_complet[i])),
        tags$td(tags$strong(fmt(sel$MSE_test[i])),tags$small(paste("Erreur MC :",fmt(sel$MCSE_test[i]))))))))),
    h3("Dispersion des erreurs sur le test indépendant"),
    plotOutput("plot_over_dispersion",height="320px"),
    p(class="hint","Les deux distributions sont appariées sur les mêmes jeux de test. Les points extrêmes sont conservés."),
    div(class="reading",h3("Comprendre vos résultats"),
      p(paste0("Le modèle complet a une MSE test moyenne ",fmt(r$test[2])," contre ",fmt(r$test[1]),
        " pour le petit modèle. Différence complète − petit : ",fmt(ans$difference_test),
        " (erreur Monte-Carlo appariée : ",fmt(ans$difference_test_MCSE),").")),
      p(if(p$nb_pred==3)"Les deux modèles utilisent les mêmes 3 prédicteurs ; leurs résultats coïncident, et la règle de sélection choisit le petit modèle en cas d’égalité."
        else "L’ajout de prédicteurs permet toujours de réduire ou conserver l’erreur d’entraînement. Dans ce modèle, les prédicteurs supplémentaires sont du bruit : ils ne fournissent aucun signal réel, mais leurs coefficients estimés fluctuent et augmentent le risque de prédiction."),
      p("La validation croisée estime l’erreur hors entraînement, mais elle utilise ici des modèles ajustés sur seulement 80 % des données. Elle peut être plus pessimiste que le risque du modèle final réentraîné sur 100 %. Utiliser la validation croisée pour sélectionner un modèle puis rapporter son minimum comme une mesure indépendante serait optimiste ; le test indépendant évite cette confusion."),
      p("Le modèle à 3 prédicteurs est un repère construit avec les 3 variables pouvant porter le signal (dans une étude réelle, on ne connaît pas d’avance tous les prédicteurs utiles). Le résultat ne signifie pas qu’un modèle plus grand est systématiquement moins bon : un prédicteur réellement informatif peut améliorer la prédiction."),
      tags$strong("À essayer ensuite"),
      tags$ul(tags$li("Choisissez 50 observations et 30 prédicteurs. Comparez la MSE d’entraînement et celle du test."),
        tags$li("Fixez les mêmes prédicteurs et passez à 300 observations. Le surajustement diminue-t-il ?"),
        tags$li("Choisissez R² = 0. Peut-on obtenir un bon ajustement sans aucun signal réel ?"))),
    div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
      downloadLink("download_over_selection","Télécharger la sélection (CSV)"),
      downloadLink("download_over_detail","Télécharger toutes les études appariées (CSV)")),
    tags$details(class="advanced",tags$summary("Informations de reproduction"),
      p(paste("Graine :",ans$seed,"| Durée du calcul :",round(ans$secondes,2),"s.")),
      p("Prédicteurs indépendants N(0,1), coefficient √(R²/3) pour les trois premiers et zéro pour les autres, bruit indépendant N(0,1−R²). Chaque étude recrée les données d’entraînement et de test, puis répartit aléatoirement les sujets d’entraînement en cinq plis identiques pour les deux modèles.")))
}
