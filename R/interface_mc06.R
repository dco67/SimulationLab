resultats_power<-function(ans){
  p<-ans$plan;r<-ans$table;ref<-ans$ref
  nul<-p$d==0
  int_n<-function(n)if(is.na(n))"Non atteignable" else paste0(n," par groupe (",2*n," au total)")
  div(class="panel results-panel",
    div(class="result-heading",
      div(tags$span(class="eyebrow","MC06 · Résultats de votre simulation"),
        h2(if(nul)"À quelle fréquence obtient-on un faux positif ?" else "Quelle est la probabilité de détecter cet effet ?"),
        p(class="subtle",paste0(p$n," participants par groupe · N total = ",p$n_total," · d = ",p$d," · seuil = ",pct(p$alpha,0)))),
      div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
    if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction : "),ans$prediction,". Confrontez-la à la simulation."),
    div(class="table-wrap",tags$table(class="result-table",
      tags$thead(tags$tr(tags$th(if(nul)"Erreur de type I" else "Puissance"),tags$th("Valeur"))),tags$tbody(
        tags$tr(tags$th(scope="row","Taux simulé"),tags$td(tags$strong(pct(r$taux)),tags$small(paste(r$rejets,"rejets sur",ans$B)),tags$small(paste0("IC Monte-Carlo à 95 % : [",pct(r$IC_inf)," ; ",pct(r$IC_sup),"]")))),
        tags$tr(tags$th(scope="row","Taux théorique exact"),tags$td(tags$strong(pct(ref$taux_exact)))),
        tags$tr(tags$th(scope="row",if(nul)"Décisions correctement non significatives (théorie)" else "Risque théorique de manquer l’effet (β)"),tags$td(pct(1-ref$taux_exact)))
      ))),
    h3(if(nul)"Taux d’erreur de type I selon l’effectif" else "Courbe de puissance théorique"),
    plotOutput("plot_power",height="340px"),
    p(class="hint",if(nul)"Ligne verte : seuil de significativité. Point bleu : taux simulé. Trait vertical : incertitude Monte-Carlo à 95 %. Sous H₀, augmenter n ne modifie pas le risque théorique de faux positif."
       else "Ligne verte : puissance théorique. Point bleu : taux simulé à l’effectif choisi. Trait vertical : incertitude Monte-Carlo à 95 %. Ligne pointillée : puissance cible ; losange : effectif minimal pour cette cible."),
    if(!nul)div(class="reading",
      h3("Planifier une étude"),
      p("Effectifs minimaux entiers par groupe, calculés avant la collecte pour l’effet et le seuil choisis."),
      div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Puissance souhaitée"),tags$th("Effectif minimal"))),
        tags$tbody(tags$tr(tags$th(scope="row","80 %"),tags$td(tags$strong(int_n(ref$n_min_80)))),
          tags$tr(tags$th(scope="row","90 %"),tags$td(tags$strong(int_n(ref$n_min_90))))))),
      if(!is.na(ref$n_min_cible))p(paste0("Pour viser ",pct(p$cible,0),", prévoyez ",int_n(ref$n_min_cible),". À cet effectif, puissance exacte = ",pct(power_exact(ref$n_min_cible,p$d,p$alpha)),"."))else p("La cible dépasse la puissance atteignable avec 1000 participants par groupe."),
      p(class="hint","Ces valeurs supposent des groupes équilibrés, des observations indépendantes, un écart-type commun et une distribution normale. Elles n’incluent pas les abandons, les données manquantes ni les autres contraintes de l’étude.")
    ),
    div(class="reading",h3("Comprendre vos résultats"),
      if(nul)p("L’effet vrai est nul. Rejeter H₀ est une erreur de type I, pas une détection d’un véritable effet. Aucun effectif ne permet de viser une puissance de 80 % contre un effet qui est exactement nul.")
      else p("La puissance est la probabilité de rejeter H₀ si l’effet choisi existe vraiment. Elle dépend de l’effectif, de l’effet réel et du seuil. Un résultat non significatif ne prouve pas une absence d’effet."),
      p("Les effectifs sont des résultats de planification a priori. Le d de Cohen désigne ici un effet vrai spécifié, en unités d’écart-type commun, et non un effet estimé après avoir observé les données."),
      tags$strong("À essayer ensuite"),
      tags$ul(tags$li("Choisissez d = 0,2 puis d = 0,5, à seuil identique. Comment évolue l’effectif minimal ?"),
        tags$li("Passez de 80 % à 90 % de puissance cible. Combien de participants supplémentaires faut-il ?"),
        tags$li("Diminuez le seuil de 5 % à 1 %. Comparez les effectifs requis et le risque d’erreur de type II."))),
    div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
      downloadLink("download_courbe_power","Télécharger la courbe théorique (CSV)")),
    tags$details(class="advanced",tags$summary("Informations de reproduction"),
      p(paste("Graine :",ans$seed,"| Durée du calcul :",round(ans$secondes,2),"s.")),
      p("La simulation génère le contraste des moyennes et la variance combinée, indépendants sous les hypothèses normales. Cela produit exactement la même distribution de la statistique t que la génération des deux échantillons complets. Le repère est calculé à partir de la loi t non centrale, pas d’une autre simulation.")))
}
