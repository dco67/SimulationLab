resultats_stop<-function(ans){
  p<-ans$plan;r<-ans$table;ref<-ans$ref;nul<-p$d==0
  fmt<-function(x)formatC(x,format="f",digits=1,decimal.mark=",")
  lignes<-lapply(seq_len(nrow(r)),function(i)tags$tr(
    tags$th(scope="row",r$methode[i]),
    tags$td(tags$strong(pct(r$taux[i])),tags$small(paste(r$rejets[i],"/",ans$B)),
      tags$small(paste0("IC MC [",pct(r$IC_inf[i])," ; ",pct(r$IC_sup[i]),"]"))),
    tags$td(if(is.na(ref$taux_exact[i]))"—" else pct(ref$taux_exact[i])),
    tags$td(fmt(r$n_moyen_par_groupe[i])),
    tags$td(pct(r$arrets_precoces[i]/ans$B))))
  div(class="panel results-panel",
    div(class="result-heading",
      div(tags$span(class="eyebrow","MC07 · Résultats de votre simulation"),
        h2(if(nul)"Combien de faux positifs produit l’arrêt opportuniste ?" else "Quelle stratégie détecte l’effet, et à quel coût ?"),
        p(class="subtle",paste0("d = ",p$d," · maximum ",p$nmax," par groupe · ",p$K," analyses · seuil global = 5 %"))),
      div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
    if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction (arrêt naïf) : "),paste0(ped_pred_lib(ans$prediction),". Confrontez-la aux observations.")),
    plotOutput("plot_stop",height="330px"),
    p(class="hint",if(nul)"Les points représentent le risque observé d’au moins un faux positif dans une étude. La ligne pointillée est la cible de 5 %. Les losanges sont les repères exacts disponibles ; les traits noirs sont les IC Monte-Carlo à 95 %."
       else "Les points représentent la puissance de chaque stratégie, c’est-à-dire la probabilité de détecter l’effet réel au plus tard à l’effectif maximal. Les losanges sont les repères exacts disponibles ; les traits noirs sont les IC Monte-Carlo à 95 %."),
    div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(
      tags$th("Stratégie"),tags$th(if(nul)"Erreur de type I" else "Puissance"),
      tags$th("Taux exact"),tags$th("Effectif moyen par groupe"),tags$th("Arrêts précoces"))),tags$tbody(lignes))),
    p(class="hint",paste0("Bonferroni : seuil par analyse = ",pct(p$alpha/p$K,2),
      ". Toutes les études qui ne franchissent pas leur seuil atteignent l’effectif maximal. L’effectif moyen comprend les études sans rejet.")),
    h3("Quand les résultats deviennent-ils significatifs ?"),
    plotOutput("plot_stop_courbe",height="340px"),
    p(class="hint","Pour chaque stratégie et à chaque analyse, la courbe représente la proportion de toutes les études ayant déjà rejeté H₀. Les données des analyses successives se recouvrent ; les tests ne sont pas indépendants."),
    h3("Une trajectoire de p-values"),
    p(if(ans$exemple_selectionne)paste0("Exemple choisi volontairement parmi les ",ans$nb_reversions,
      " études où l’arrêt naïf rejette H₀, mais où l’analyse finale ne rejette plus H₀. Ce n’est pas un cas choisi au hasard.")
      else "Aucune trajectoire de ce type dans ce tirage ; voici la première étude simulée."),
    plotOutput("plot_stop_exemple",height="310px"),
    p(class="hint","La courbe est contrefactuelle après un arrêt précoce : elle représente ce qui se serait produit si la collecte avait continué. Axe vertical logarithmique ; seules les p-values inférieures à 10⁻¹⁶ sont affichées à cette limite."),
    div(class="reading",h3("Comprendre vos résultats"),
      p(paste0(ans$nb_reversions," sur ",ans$B," études (",pct(ans$nb_reversions/ans$B),
        ") ont un rejet avec l’arrêt naïf, mais pas lors de l’analyse finale. L’augmentation du taux de rejet vaut ",pp(ans$difference_naive_finale)," (erreur Monte-Carlo appariée : ",pp(ans$difference_MCSE),").")),
      if(nul)p("L’effet vrai est nul. Répéter les analyses au seuil usuel jusqu’à obtenir un résultat significatif augmente le risque global de faux positif. La correction de Bonferroni contrôle ce risque à 5 % au plus, même lorsque les analyses sont corrélées.")
      else p("Un arrêt naïf peut faire apparaître une puissance supérieure, mais la comparaison est trompeuse si son risque d’erreur de type I n’est pas maîtrisé. Comparez la même configuration avec d = 0."),
      p("Il est possible de planifier des analyses intermédiaires valides : le nombre d’analyses, les seuils et les règles d’arrêt doivent être spécifiés à l’avance. Bonferroni est un exemple simple, souvent conservateur, et non la prescription optimale pour toutes les études."),
      tags$strong("À essayer ensuite"),
      tags$ul(tags$li("Fixez d = 0 et comparez 1, 5 puis 10 analyses, sans modifier l’effectif total maximal."),
        tags$li("Choisissez d = 0,5. Comparez la probabilité de détecter l’effet et l’effectif moyen."),
        tags$li("Expliquez pourquoi la puissance ne peut pas être évaluée séparément de l’erreur de type I."))),
    div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
      downloadLink("download_stop_courbe","Télécharger les rejets cumulés (CSV)"),
      downloadLink("download_stop_exemple","Télécharger la trajectoire illustrée (CSV)")),
    tags$details(class="advanced",tags$summary("Informations de reproduction"),
      p(paste("Graine :",ans$seed,"| Durée du calcul :",round(ans$secondes,2),"s.")),
      p("Les blocs de nouvelles observations sont générés sous le modèle normal à l’aide de leurs statistiques suffisantes. Les moments cumulés sont conservés d’une analyse à l’autre. On évalue ainsi les trois règles sur exactement les mêmes trajectoires.")))
}
