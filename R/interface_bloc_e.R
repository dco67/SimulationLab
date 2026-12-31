QUESTIONS_E<-list(
 MC31=list(t="Combien de dimensions les données suggèrent-elles ?",p="Comparez Kaiser, l’analyse parallèle et MAP à la structure factorielle connue, lorsque l’effectif et les saturations changent."),
 MC32=list(t="Que perd-on en catégorisant des scores continus ?",p="Comparez la corrélation de Pearson des catégories et l’estimation polychorique à la corrélation latente vraie."),
 MC33=list(t="Les groupes sont-ils vraiment différents sur le construit latent ?",p="Comparez l’estimation de la différence latente en imposant des intercepts identiques ou en utilisant des ancres invariantes connues."),
 MC34=list(t="Des profils peuvent-ils apparaître dans une population continue ?",p="Comparez les choix AIC et BIC entre un et deux profils lorsque la population est unimodale, ou réellement constituée de deux profils."),
 MC35=list(t="Les coefficients structurels sont-ils stables ?",p="Comparez la régression sur composites, le modèle structurel à mesure fixée par moments corrigés et la régression oracle sur les facteurs vrais."))
PRED_E<-list(
 MC31=c("Je préfère observer","Les critères peuvent retenir des nombres différents","Kaiser retrouve toujours le nombre vrai"),
 MC32=c("Je préfère observer","La catégorisation peut atténuer Pearson","Pearson est toujours centré sur la corrélation latente"),
 MC33=c("Je préfère observer","La violation scalaire peut créer un écart latent apparent","L’invariance métrique suffit à comparer les moyennes"),
 MC34=c("Je préfère observer","Une covariance ignorée peut favoriser de faux profils","Deux profils sélectionnés prouvent deux classes réelles"),
 MC35=c("Je préfère observer","La correction peut réduire le biais mais augmenter l’instabilité","La correction garantit des coefficients stables"))
e_sel<-function(key,label,choices,selected=choices[1])selectInput(key,label,choices,selected=selected,width="100%")
e_control<-function(id,...)conditionalPanel(paste0("input.experiment === '",id,"'"),...,
 div(class="prediction",selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",choices=setNames(c("",PRED_E[[id]][-1]),PRED_E[[id]]),width="100%")))
e_controls<-function()tagList(
 e_control("MC31",e_sel("e31_n","Effectif",N_E$MC31),e_sel("e31_k","Facteurs vrais",E_PARAMS$MC31$k),e_sel("e31_lambda","Saturations",E_PARAMS$MC31$lambda),
  div(class="mini-plan",p("12 indicateurs standards ; facteurs orthogonaux, structure simple. Les critères utilisent les corrélations et les valeurs propres de l’ACP. Analyse parallèle : 300 matrices nulles, indépendantes des études ; MAP : 0 à 6 composantes."))),
 e_control("MC32",e_sel("e32_n","Effectif",N_E$MC32),e_sel("e32_categories","Nombre de catégories",E_PARAMS$MC32$categories),
  e_sel("e32_profil","Fréquences marginales",E_PARAMS$MC32$profil),e_sel("e32_rho","Corrélation latente vraie",E_PARAMS$MC32$rho),
  div(class="mini-plan",p("Deux variables normales latentes, catégorisées par seuils identiques. Polychorique en deux étapes : seuils empiriques, maximisation numérique bornée à ±0,98. Aucune estimation d’IC."))),
 e_control("MC33",e_sel("e33_n","Effectif par groupe",N_E$MC33),e_sel("e33_violation","Décalage des 3 intercepts non ancres",E_PARAMS$MC33$violation),
  e_sel("e33_delta","Différence latente vraie",E_PARAMS$MC33$delta),
  div(class="mini-plan",p("6 indicateurs continus ; modèle congeneric normal à charges et covariance connues et identiques. Trois intercepts invariants connus, trois potentiellement non invariants. GLS sur les différences des moyennes."))),
 e_control("MC34",e_sel("e34_n","Effectif",N_E$MC34),e_sel("e34_population","Population vraie",E_PARAMS$MC34$population),
  div(class="mini-plan",p("Trois mesures continues. Choix entre 1 et 2 profils gaussiens, variances diagonales communes ; EM à trois départs. Corrélations de 0,7 dans la population normale corrélée. Maximum 2 profils."))),
 e_control("MC35",e_sel("e35_n","Effectif",N_E$MC35),e_sel("e35_lambda","Saturation de chaque indicateur",E_PARAMS$MC35$lambda),
  e_sel("e35_complexite","Nombre de facteurs prédicteurs",E_PARAMS$MC35$complexite),
  div(class="mini-plan",p("3 indicateurs par facteur ; coefficient vrai β1 = 0,3 ; autres coefficients = 0,2 ; corrélations entre prédicteurs = 0,3. Charges et variances d’erreur fixées, correction des moments, sans estimation CFA libre."))),
 conditionalPanel("['MC31','MC32','MC33','MC34','MC35'].indexOf(input.experiment) !== -1",
 e_sel("B_E","Nombre de répétitions",c("100 — aperçu"="100","200 — exploration"="200","500 — plus précis"="500"),"200")))
plan_e_input<-function(input){
 id<-input$experiment;prefix<-paste0("e",substring(id,3),"_");n<-input[[paste0(prefix,"n")]];req(n)
 a<-lapply(names(E_PARAMS[[id]]),function(k){v<-input[[paste0(prefix,k)]];req(v);if(is.numeric(E_PARAMS[[id]][[k]]))as.numeric(v)else v})
 names(a)<-names(E_PARAMS[[id]]);do.call(plan_e,c(list(id=id,n=as.numeric(n)),a))
}
e_param<-function(p)switch(p$id,MC31=paste("n =",p$n,"· facteurs =",p$k,"· λ =",p$lambda),
 MC32=paste("n =",p$n,"·",p$categories,"catégories ·",p$profil,"· ρ =",p$rho),
 MC33=paste("n par groupe =",p$n,"· décalage =",p$violation,"· δ latent =",p$delta),
 MC34=paste("n =",p$n,"·",p$population),
 MC35=paste("n =",p$n,"· λ =",p$lambda,"· prédicteurs latents =",p$complexite))
LECTURE_E<-list(
 MC31=c("Le nombre de facteurs générateurs est connu, mais les critères examinent les composantes de la matrice de corrélation : Kaiser retient les valeurs propres supérieures à 1, l’analyse parallèle compare séquentiellement aux 95es centiles des valeurs propres nulles, et MAP cherche le minimum des corrélations résiduelles partielles au carré (0 à 6).",
 "L’analyse parallèle est ici une variante ACP, non une analyse factorielle commune. Les seuils sont calculés une fois par effectif avec 300 matrices normales de 12 variables, une graine fixe indépendante des répétitions. Une faible saturation peut favoriser la sous-rétention ; la règle de Kaiser peut sur-retenir.",
 "Examinez la proportion de rétentions correctes, trop faibles et trop élevées. Elles sont relatives au nombre vrai du modèle générateur, pas une garantie pour toutes les structures possibles."),
 MC32=c("Pearson utilise les codes numériques des catégories observées. La corrélation polychorique vise la dépendance de deux variables normales continues sous-jacentes ; les deux paramètres ne sont pas identiques.",
 "Les seuils polychorique sont estimés à partir des marges observées (catégories vides retirées). La probabilité de chaque cellule est approximée par quadrature de Gauss–Legendre à 32 points ; la corrélation est choisie par maximisation numérique bornée. Une marge constante produit une estimation absente, et la proportion à proximité de la borne ±0,98 est affichée.",
 "Comparez le biais et la RMSE par rapport à la corrélation latente, et la validité. La méthode suppose une normalité latente correcte ; elle ne garantit pas une bonne estimation avec des tableaux clairsemés ou un modèle latent mal spécifié."),
 MC33=c("L’invariance scalaire exige des intercepts (en plus des saturations) invariants pour comparer les moyennes latentes. Ici trois intercepts sont déplacés dans le groupe 2, alors que les saturations et la covariance sont invariantes.",
 "Le modèle à six items attribue les différences d’intercepts à la différence latente. L’estimation partielle utilise uniquement trois ancres dont l’invariance est connue grâce à la simulation ; elle peut perdre en précision tout en évitant le biais.",
 "Les charges et la covariance sont fixées aux valeurs vraies ; les différences de moyennes normalement distribuées sont simulées directement et estimées par GLS. Ce n’est pas une procédure de détection d’ancres ni une CFA multigroupe intégralement réestimée. Les IC z sont exacts pour la cible de chaque modèle à mesure fixée."),
 MC34=c("Dans la population normale corrélée, il n’existe qu’une population continue. Le modèle LPA suppose pourtant que les variables sont indépendantes à l’intérieur des profils (covariance diagonale). Une seconde classe peut approximer une covariance continue ignorée.",
 "On compare K=1 et K=2 avec variances diagonales communes aux classes, moyennes libres et proportions libres. EM utilise trois départs déterministes ; les solutions convergées sont comparées. Si aucun ajustement à deux profils ne converge, AIC et BIC sont indéfinis dans cette étude ; le taux de validité est affiché.",
 "AIC et BIC pénalisent le nombre de paramètres différemment. Ni un BIC plus faible ni une bonne séparation ne démontrent l’existence de sous-populations réelles. La conclusion est limitée aux modèles candidats et à la structure choisie."),
 MC35=c("On génère un modèle latent structurel normal, de un ou trois prédicteurs, puis les moyennes de trois indicateurs par facteur. Les scores composites sont ramenés à l’échelle latente avec les saturations connues.",
 "Le modèle à mesure fixée soustrait la variance d’erreur connue à la covariance des composites, puis estime le coefficient structurel par moments. Une covariance corrigée non définie positive rend cette solution inadmissible ; aucune correction n’est tronquée. L’oracle utilise les facteurs vrais.",
 "Ce n’est pas un ajustement SEM libre par maximum de vraisemblance : les paramètres de mesure sont connus. L’expérience isole le compromis biais–variance et l’effet de la complexité. Comparez RMSE, biais et taux valide, pas seulement les moyennes des estimations valides."))
e_cols<-function(id)switch(id,
 MC31=c("correct","sous","sur","correct_toutes"),MC32=c("moyenne","biais","RMSE","borne"),
 MC33=c("moyenne","biais","RMSE","couverture","largeur_moyenne"),MC34=c("correct","sur","sous","correct_toutes","convergence"),
 MC35=c("moyenne","biais","RMSE"))
E_LABELS<-c(cible="Cible vraie",moyenne="Moyenne",biais="Biais",RMSE="RMSE",couverture="Couverture 95 %",largeur_moyenne="Largeur moyenne",
 correct="Correct parmi valides",sous="Sous-rétention",sur="Sur-rétention",correct_toutes="Correct toutes études",borne="Près de la borne",convergence="Convergence",validite="Estimations valides")
E_PERCENT<-c("couverture","correct","sous","sur","correct_toutes","borne","convergence","validite")
resultats_e<-function(a){
 id<-a$plan$id;t<-a$table;camp<-a$campagne;ref<-a$ref
 cols<-unique(c("cible","moyenne",e_cols(id),"validite"));lab<-E_LABELS[cols]
 th<-c(moyenne="moyenne_theorie",couverture="couverture_theorie")
 fmt<-function(x,k)if(length(x)!=1||!is.finite(x))"—"else if(k%in%E_PERCENT)pct(x)else formatC(x,digits=3,format="f",decimal.mark=",")
 cellule<-function(i,k){
  v<-t[[k]][i];q<-if(k%in%names(th))ref[[th[[k]]]][i]else NA_real_
  z<-if(!is.null(camp))camp[[k]][i]else NA_real_
  tags$td(strong(fmt(v,k)),if(is.finite(q))tags$small(paste("Théorie :",fmt(q,k))),if(length(z)&&is.finite(z))tags$small(paste("Référence :",fmt(z,k))))
 }
 div(class="panel results-panel",
  div(class="result-heading",div(span(class="eyebrow",paste(id,"· Résultats de votre simulation")),h2(NOMS_E[[id]]),p(class="subtle",e_param(a$plan))),
   div(class="count",strong(format(a$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
  if(nzchar(a$prediction))div(class="callout",strong("Votre prédiction : "),a$prediction),
  plotOutput("plot_e",height="340px"),
  p(class="hint",if(id%in%c("MC31","MC34"))"Pourcentages parmi les estimations valides ; les échecs sont indiqués séparément dans le tableau."else "Erreurs par rapport à la cible vraie (estimations valides seulement). La proportion d’estimations valides figure dans le tableau."),
  div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Méthode"),lapply(lab,tags$th))),
   tags$tbody(lapply(seq_len(nrow(t)),function(i)tags$tr(tags$th(scope="row",t$methode[i]),lapply(cols,function(k)cellule(i,k))))))),
  p(class="hint",if(is.null(camp))"Simulation de référence non installée."else paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions par condition dans la simulation de référence.")),
  div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_E[[id]],tags$p)),
  div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
   downloadLink("download_detail_e","Télécharger les répétitions appariées (CSV)"),
   if(!is.null(camp))downloadLink("download_campagne_e","Télécharger toute la simulation de référence (CSV)")),
  tags$details(class="advanced",tags$summary("Informations de reproduction"),p(paste("Graine :",a$seed,"| Durée :",round(a$secondes,2),"s.")),
   p("Cellule vide : non défini ; les échecs ne sont pas remplacés par zéro. Les estimands et les proportions valides figurent dans les CSV.")))
}
plot_e_result<-function(a){
 t<-a$table;id<-a$plan$id;par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 if(id%in%c("MC31","MC34")){
  v<-base::t(as.matrix(t[,c("sous","correct","sur")]))*100
  if(all(!is.finite(v))){plot.new();text(.5,.5,"Aucune estimation valide");return(invisible(NULL))}
  barplot(v,beside=FALSE,names.arg=ped_short_labels(id),cex.names=.8,ylim=c(0,128),yaxt="n",col=c("#2878B5","#00886F","#B64A51"),border=NA,ylab="Pourcentage (estimations valides)");axis(2,at=seq(0,100,20),las=1)
  legend("top",legend=c("Sous","Correct","Sur"),fill=c("#2878B5","#00886F","#B64A51"),bty="n",horiz=TRUE,cex=.85)
 }else{
  z<-lapply(seq_along(a$mesures),function(i){v<-a$mesures[[i]]$estimation;v[is.finite(v)]-t$cible[i]})
  if(!length(unlist(z))){plot.new();text(.5,.5,"Aucune estimation valide");return(invisible(NULL))}
  lim<-range(c(unlist(z),0));if(diff(lim)==0)lim<-lim+c(-1,1)
  boxplot(z,names=ped_short_labels(id),cex.axis=.8,col=c("#2878B5","#B64A51","#00886F")[seq_along(z)],ylab="Estimation moins cible",xlab="",outline=TRUE,ylim=lim)
  abline(h=0,lty=2,col="#365652")
 }
}
