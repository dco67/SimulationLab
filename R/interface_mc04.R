# MC04 : interface dédiée, sans dépendance à une campagne de référence externe.
resultats_ic <- function(ans) {
  p<-ans$plan;r<-ans$table;ref<-ans$ref
  fmt<-function(x)formatC(x,format="f",digits=3,decimal.mark=",")
  lignes<-lapply(seq_len(nrow(r)),function(i)tags$tr(
    tags$th(scope="row",r$methode[i]),
    tags$td(tags$strong(pct(r$couverture[i])),
      tags$small(paste(r$nb_couverts[i],"/",ans$B)),
      tags$small(paste0("IC Monte-Carlo [",pct(r$MC_IC_inf[i])," ; ",pct(r$MC_IC_sup[i]),"]"))),
    tags$td(if(is.na(ref$couverture_exacte[i]))"—" else pct(ref$couverture_exacte[i])),
    tags$td(fmt(r$largeur_moyenne[i])),
    tags$td(paste(r$nb_sous[i]," / ",r$nb_dessus[i]))))
  div(class="panel results-panel",
    div(class="result-heading",
      div(tags$span(class="eyebrow","MC04 · Résultats de votre simulation"),
        h2("Les intervalles contiennent-ils la vraie moyenne ?"),
        p(class="subtle",paste0(p$distribution," · n = ",p$n,
          " · moyenne vraie = 0 · écart-type vrai = 1 · confiance nominale = ",pct(p$confiance,0)))),
      div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
    if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction (méthode t) : "),ans$prediction,". Comparez-la à vos résultats."),
    plotOutput("plot_couverture",height="330px"),
    p(class="hint","Points : couverture simulée. Ligne pointillée : niveau de confiance annoncé. Traits noirs : intervalles Monte-Carlo à 95 %. Losanges : couverture analytique exacte, uniquement sous normalité."),
    div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(
      tags$th("Méthode"),tags$th("Couverture simulée"),tags$th("Couverture exacte"),tags$th("Largeur moyenne"),tags$th("Intervalles manqués (sous / au-dessus de 0)"))),tags$tbody(lignes))),
    p(class="hint","s est l’écart-type estimé dans l’échantillon. sigma connu est l’écart-type réel de la population, utilisé ici uniquement à titre de comparaison. Le tiret indique qu’aucune formule exacte n’est fournie pour cette distribution."),
    h3("Une expérience à la fois"),
    p("Voici les 40 premiers intervalles parmi les répétitions déjà calculées. Les trois méthodes réutilisent les mêmes 40 échantillons : vous pouvez les comparer sans relancer la simulation."),
    selectInput("methode_ic","Méthode à visualiser",choices=setNames(METHODES_IC,METHODES_IC),selected=METHODES_IC[1],width="100%"),
    plotOutput("plot_intervalles",height="380px"),
    uiOutput("compte_intervalles"),
    p(class="hint","Vert : intervalle contenant la moyenne vraie. Rouge : intervalle qui la manque. Les points représentent les moyennes des échantillons ; la ligne verticale correspond à la moyenne vraie (0)."),
    div(class="reading",h3("Comprendre vos résultats"),
      p(paste0("Un intervalle de confiance à ",pct(p$confiance,0)," désigne une procédure qui, si ses hypothèses sont satisfaites, couvre le paramètre avec cette fréquence à long terme. Le paramètre est fixe : chaque nouvel échantillon produit un nouvel intervalle.")),
      p("Avec une population normale, la méthode t tient compte de l’estimation de l’écart-type. Remplacer t par z tout en estimant cet écart-type produit des intervalles plus étroits, avec une couverture plus faible. La méthode z avec sigma connu suppose une information généralement indisponible dans la pratique."),
      p("L’intervalle Monte-Carlo autour du taux de couverture mesure l’incertitude de la simulation elle-même ; ce n’est pas l’intervalle de confiance de la moyenne."),
      tags$strong("À essayer ensuite"),
      tags$ul(tags$li("Gardez une distribution normale et passez de n = 10 à n = 100. Quel est l’effet sur la largeur et la couverture ?"),
        tags$li("Choisissez une distribution lognormale avec n = 10. La couverture observée correspond-elle au niveau annoncé ?"),
        tags$li("Passez de 90 % à 99 % sans changer l’effectif. Quel compromis observez-vous entre précision et couverture ?"))),
    div(class="result-actions",
      downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
      downloadLink("download_intervalles","Télécharger tous les intervalles (CSV)")),
    tags$details(class="advanced",tags$summary("Informations de reproduction"),
      p(paste("Graine :",ans$seed,"| Durée du calcul :",round(ans$secondes,2),"s.")),
      p("Le CSV conserve les paramètres, la graine et les résultats. Ici, les repères sous normalité sont des probabilités calculées analytiquement et non les résultats d’une simulation de référence.")))
}
