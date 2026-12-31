resultats_boot <- function(ans){
  p<-ans$plan;r<-ans$table;ref<-ans$ref;z<-ans$premier
  fmt<-function(x)ifelse(is.na(x),"—",formatC(x,format="f",digits=3,decimal.mark=","))
  lignes<-lapply(seq_len(nrow(r)),function(i)tags$tr(
    tags$th(scope="row",r$methode[i]),
    tags$td(tags$strong(pct(r$couverture[i])),tags$small(paste(r$nb_couverts[i],"/",r$nb_valides[i],"valides")),
      if(r$nb_valides[i]>0)tags$small(paste0("IC Monte-Carlo [",pct(r$MC_IC_inf[i])," ; ",pct(r$MC_IC_sup[i]),"]"))),
    tags$td(fmt(r$largeur_moyenne[i])),
    tags$td(paste(r$nb_sous[i],"/",r$nb_dessus[i])),
    tags$td(r$nb_invalides[i])))
  div(class="panel results-panel",
    div(class="result-heading",
      div(tags$span(class="eyebrow","MC05 · Résultats de votre simulation"),
        h2("Le bootstrap améliore-t-il la couverture ?"),
        p(class="subtle",paste0(p$distribution," · n = ",p$n," · confiance = 95 % · ",p$Rboot," rééchantillonnages par échantillon"))),
      div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("échantillons initiaux"))),
    if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction pour le percentile : "),ans$prediction," que t. Confrontez-la aux résultats."),
    plotOutput("plot_boot_couverture",height="330px"),
    p(class="hint","Points : couverture simulée parmi les intervalles valides. Ligne pointillée : cible 95 %. Traits noirs : incertitude Monte-Carlo à 95 %. Le losange indique la couverture exacte de t uniquement sous normalité."),
    div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(
      tags$th("Méthode"),tags$th("Couverture"),tags$th("Largeur moyenne"),
      tags$th("Manqués (sous / au-dessus de 0)"),tags$th("Non calculables"))),tags$tbody(lignes))),
    p(class="hint",paste0("Bootstrap-t : ",ans$pivots_ecartes," pivots non calculables sur ",ans$B*p$Rboot,
      " tirages. Un intervalle bootstrap-t est déclaré non calculable si moins de 95 % de ses pivots sont valides ou si ses bornes ne sont pas finies. Les autres méthodes utilisent les tirages constants.")),
    if(any(r$nb_invalides>0))div(class="callout",role="status","Certains intervalles ne sont pas calculables. La couverture calculée sur les intervalles valides ne doit pas être confondue avec une couverture pour tous les échantillons."),
    h3("Que se passe-t-il dans un seul échantillon ?"),
    p(paste0("Premier échantillon : ",p$n," observations ; moyenne observée = ",fmt(z$moyenne),
      ". On tire avec remise ",p$n," observations parmi celles-ci, ",p$Rboot," fois.")),
    plotOutput("plot_boot_hist",height="330px"),
    p(class="hint","Le graphique représente les moyennes des rééchantillonnages du premier échantillon, et non celles des nouvelles populations simulées. Les deux lignes bleues délimitent l’intervalle percentile, la ligne grise marque la moyenne observée et la ligne rouge la moyenne vraie (0)."),
    div(class="table-wrap",tags$table(class="result-table",
      tags$thead(tags$tr(tags$th("Intervalle pour ce premier échantillon"),tags$th("Borne inférieure"),tags$th("Borne supérieure"),tags$th("Contient 0 ?"))),
      tags$tbody(lapply(seq_along(METHODES_BOOT),function(i){
        a<-z$limites[i,];tags$tr(tags$th(scope="row",METHODES_BOOT[i]),tags$td(fmt(a[1])),tags$td(fmt(a[2])),
          tags$td(if(anyNA(a))"Non calculable" else if(a[1]<=0&&a[2]>=0)"Oui" else "Non"))
      })))),
    div(class="reading",h3("Comprendre vos résultats"),
      p("t classique : utilise la loi t et l’erreur standard estimée. Percentile : prend les quantiles 2,5 % et 97,5 % des moyennes bootstrap. Basic : reflète ces quantiles autour de la moyenne de départ. Bootstrap-t : estime par rééchantillonnage la distribution du pivot studentisé."),
      p("Le bootstrap ne crée aucune information supplémentaire sur la population : un petit échantillon asymétrique peut manquer d’observations rares mais importantes. Une méthode plus sophistiquée n’est donc pas une garantie de bonne couverture."),
      p("Augmenter le nombre de rééchantillonnages réduit l’instabilité des quantiles bootstrap, mais ne rend pas l’échantillon initial plus représentatif. Augmenter le nombre d’échantillons initiaux améliore la précision de l’évaluation Monte-Carlo."),
      tags$strong("À essayer ensuite"),
      tags$ul(tags$li("Commencez avec une distribution normale, n = 30. Comparez les quatre méthodes."),
        tags$li("Choisissez la lognormale, n = 10 puis n = 100. Comparez couverture et largeur."),
        tags$li("Comparez 199 et 999 rééchantillonnages en conservant la même graine, la même distribution, le même effectif et le même nombre d’échantillons initiaux : les échantillons de départ seront identiques."))),
    div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
        downloadLink("download_boot_premier","Télécharger les moyennes bootstrap du premier échantillon (CSV)")),
    tags$details(class="advanced",tags$summary("Informations de reproduction"),
      p(paste("Graine :",ans$seed,"| Durée du calcul :",round(ans$secondes,2),"s.")),
      p("La comparaison des quatre méthodes est appariée : un même échantillon initial et les mêmes tirages bootstrap sont utilisés. Le niveau nominal n’est pas une référence empirique. Les quantiles bootstrap utilisent la convention R de type 7.")))
}
