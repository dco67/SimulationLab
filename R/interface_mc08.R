resultats_conf<-function(ans){
  p<-ans$plan;r<-ans$table;ref<-ans$ref
  fmt<-function(x)formatC(x,format="f",digits=3,decimal.mark=",")
  lignes<-lapply(seq_len(nrow(r)),function(i)tags$tr(
    tags$th(scope="row",r$methode[i]),
    tags$td(tags$strong(fmt(r$pente_moyenne[i])),tags$small(paste("Population :",fmt(ref$pente_population[i]))),
      tags$small(paste("Erreur MC :",fmt(r$pente_MCSE[i])))),
    tags$td(fmt(r$ecart_effet_direct[i])),
    tags$td(tags$strong(fmt(r$correlation_moyenne[i])),tags$small(paste("Population :",fmt(ref$correlation_population[i])))),
    tags$td(tags$strong(pct(r$taux_rejet[i])),tags$small(paste0("IC MC [",pct(r$IC_inf[i])," ; ",pct(r$IC_sup[i]),"]")))))
  div(class="panel results-panel",
    div(class="result-heading",
      div(tags$span(class="eyebrow","MC08 · Résultats de votre simulation"),
        h2("Une association peut masquer l’effet direct"),
        p(class="subtle",paste0("n = ",p$n," · a = ",p$a," · β = ",p$beta," · γ = ",p$gamma))),
      div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
    if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction après ajustement : "),paste0(ped_pred_lib(ans$prediction),". Confrontez-la aux observations.")),
    div(class="mini-plan",tags$strong("Repères de population"),
      p(paste0("Effet direct X → Y : β = ",fmt(p$beta),". Association brute : ρ(X,Y) = ",fmt(ref$pente_population[1]),". Corrélation partielle : ",fmt(ref$correlation_population[2]),".")),
      p(paste0("Contribution du chemin de confusion à la pente brute : a × γ = ",fmt(p$a*p$gamma),"."))),
    plotOutput("plot_conf_pentes",height="340px"),
    p(class="hint","Boîtes : distribution des pentes estimées dans les études. Losanges : valeurs de population de chaque pente. Ligne pointillée : effet direct β. Les deux méthodes utilisent les mêmes échantillons."),
    div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(
      tags$th("Analyse"),tags$th("Pente moyenne"),tags$th("Écart à β"),tags$th("Corrélation moyenne"),tags$th("Rejets à 5 %"))),tags$tbody(lignes))),
    p(class="hint","Sans ajustement : corrélation de Pearson et pente de Y sur X. Avec ajustement : corrélation partielle et pente de X dans Y ~ X + Z. Une corrélation partielle n’est pas en général le coefficient de régression multiple."),
    h3("Les mêmes observations, deux associations"),
    p("Premier échantillon de cette simulation, sans sélection fondée sur le résultat. Le deuxième graphique retire statistiquement la composante linéaire due à Z des deux variables."),
    div(class="conf-scatter",
      div(h4("Association brute"),plotOutput("plot_conf_brut",height="300px")),
      div(h4("Association partielle"),plotOutput("plot_conf_partiel",height="300px"))),
    p(class="hint","La pente du graphique des résidus est celle de X dans la régression multiple. Les corrélations indiquées sont respectivement brute et partielle."),
    div(class="reading",h3("Comprendre vos résultats"),
      p(paste0("Dans les études simulées, ",pct(ans$signes_opposes)," des pentes ont des signes opposés. Dans ",pct(ans$brut_significatif_ajuste_non)," des études, le lien brut est significatif mais le coefficient ajusté ne l’est pas.")),
      if(p$beta==0&&p$a*p$gamma!=0)p("L’effet direct est nul, mais une association marginale existe réellement : X et Y ont une cause commune. Rejeter l’hypothèse de corrélation brute nulle n’est pas, au sens statistique, un faux positif pour cette hypothèse marginale. L’erreur serait d’en déduire un effet causal direct.")
        else if(ref$pente_population[1]*p$beta<0)p("Dans ce modèle, l’effet direct et l’association brute ont des signes opposés, même dans la population. Ce n’est pas une simple fluctuation d’échantillonnage.")
        else p("La pente brute et la pente ajustée répondent à deux questions différentes. Leur écart peut refléter le chemin passant par Z, mais aussi les fluctuations d’échantillonnage."),
      p("Ici Z est une variable antérieure, observée sans erreur et le modèle est correctement spécifié. Dans une étude réelle, l’ajustement ne prouve pas la causalité : choisir les variables à contrôler nécessite des hypothèses scientifiques. Contrôler un médiateur ou un collisionneur peut modifier ou introduire un biais."),
      tags$strong("À essayer ensuite"),
      tags$ul(tags$li("Fixez β = 0, γ = 0,6 et a = 0,8. Comparez les pentes et les taux de rejet."),
        tags$li("Fixez β = −0,3 en gardant les autres paramètres. Comparez les signes dans la population."),
        tags$li("Augmentez n de 30 à 300 : la précision rend-elle l’association brute plus proche de l’effet direct ?"))),
    div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
      downloadLink("download_conf_detail","Télécharger les estimations appariées (CSV)"),
      downloadLink("download_conf_premier","Télécharger le premier échantillon (CSV)")),
    tags$details(class="advanced",tags$summary("Informations de reproduction"),
      p(paste("Graine :",ans$seed,"| Durée du calcul :",round(ans$secondes,2),"s.")),
      p("Z, U et E suivent des lois normales standard indépendantes. X = a Z + √(1 − a²) U ; Y = β X + γ Z + σe E. σe est choisi pour que la variance de Y soit 1. Le premier échantillon contient les données individuelles ; les autres utilisent exactement la distribution de Wishart de leur matrice de covariance centrée.")))
}
