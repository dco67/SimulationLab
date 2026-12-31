QUESTIONS_D<-list(
 MC26=list(t="Ne pas rejeter la différence, est-ce démontrer l’équivalence ?",p="Comparez la non-significativité du test t au test d’équivalence TOST, avec une marge fixée avant l’étude."),
 MC27=list(t="Pourquoi conserver l’appariement ?",p="Examinez les mêmes couples de mesures avec un test apparié et un test ignorant les couples."),
 MC28=list(t="Comparer des moyennes ou comparer des personnes ?",p="Comparez la différence de moyennes et la probabilité qu’une observation du groupe Y dépasse une observation du groupe X. Les deux cibles sont distinctes."),
 MC29=list(t="Prédire une personne ou estimer une moyenne ?",p="Comparez deux intervalles construits à partir d’une même droite, pour la moyenne conditionnelle et pour un nouvel individu."),
 MC30=list(t="Un intervalle à 95 % couvre-t-il vraiment une proportion ?",p="Comparez trois intervalles binomiaux pour les mêmes nombres de succès, particulièrement lorsque l’événement est rare."))
PRED_D<-list(MC26=c("Je préfère observer","Un grand échantillon peut établir l’équivalence","Un résultat non significatif prouve l’équivalence"),
 MC27=c("Je préfère observer","La corrélation des couples modifie la précision","L’appariement ne change rien"),
 MC28=c("Je préfère observer","Les deux cibles peuvent différer","L’égalité des moyennes implique une supériorité de 50 %"),
 MC29=c("Je préfère observer","L’intervalle de prédiction reste plus large","L’IC de la moyenne couvre aussi 95 % des individus"),
 MC30=c("Je préfère observer","Wald peut mal couvrir les proportions rares","Les trois intervalles ont toujours la même couverture"))
d_sel<-function(key,label,choices,selected=choices[1])selectInput(key,label,choices,selected=selected,width="100%")
d_control<-function(id,...){conditionalPanel(paste0("input.experiment === '",id,"'"),...,
 div(class="prediction",selectInput(paste0("pred_",id),"Avant de simuler, votre prédiction :",choices=setNames(c("",PRED_D[[id]][-1]),PRED_D[[id]]),width="100%")))}
d_controls<-function()tagList(
 d_control("MC26",d_sel("d26_n","Effectif par groupe",N_D$MC26),d_sel("d26_delta","Différence vraie",D_PARAMS$MC26$delta),d_sel("d26_marge","Marge d’équivalence ±",D_PARAMS$MC26$marge),
  div(class="mini-plan",p("Deux groupes normaux indépendants, σ = 1. Test t bilatéral à 5 % ; TOST à 5 % (IC à 90 %)."))),
 d_control("MC27",d_sel("d27_n","Nombre de couples",N_D$MC27),d_sel("d27_rho","Corrélation dans un couple",D_PARAMS$MC27$rho,0),d_sel("d27_delta","Différence vraie",D_PARAMS$MC27$delta),
  div(class="mini-plan",p("Couples normaux, chacun des deux scores a une variance de 1. Les couples sont indépendants."))),
 d_control("MC28",d_sel("d28_n","Effectif par groupe",N_D$MC28),d_sel("d28_forme","Distribution du groupe Y",D_PARAMS$MC28$forme),d_sel("d28_delta","Différence vraie des moyennes",D_PARAMS$MC28$delta),
  div(class="mini-plan",p("X normal standard ; Y normal ou exponentiel centré et décalé de δ ; les deux variances valent 1. La probabilité de supériorité est P(Y > X)."))),
 d_control("MC29",d_sel("d29_n","Effectif",N_D$MC29),d_sel("d29_x0","Valeur de X pour la prédiction",D_PARAMS$MC29$x0),
  div(class="mini-plan",p("X et ε normaux standard indépendants ; Y = 0,5X + ε. Un nouvel Y indépendant est tiré à la valeur choisie de X dans chaque étude."))),
 d_control("MC30",d_sel("d30_n","Nombre d’essais",N_D$MC30),d_sel("d30_p","Proportion vraie",c("2 %"=".02","10 %"=".1","50 %"=".5"),".02"),
  div(class="mini-plan",p("Essais de Bernoulli indépendants. Trois IC bilatéraux à 95 %. Wald n’est pas tronqué."))),
 conditionalPanel("['MC26','MC27','MC28','MC29','MC30'].indexOf(input.experiment) !== -1",
 d_sel("B_D","Nombre de répétitions",c("200 — aperçu"="200","500 — exploration"="500","1 000 — plus précis"="1000"),"500")))
plan_d_input<-function(input){
 id<-input$experiment;prefix<-paste0("d",substring(id,3),"_")
 n<-input[[paste0(prefix,"n")]];req(n)
 a<-lapply(names(D_PARAMS[[id]]),function(k){
  v<-input[[paste0(prefix,k)]];req(v);if(is.numeric(D_PARAMS[[id]][[k]]))as.numeric(v)else v
 });names(a)<-names(D_PARAMS[[id]])
 do.call(plan_d,c(list(id=id,n=as.numeric(n)),a))
}
d_param<-function(p)switch(p$id,MC26=paste("n par groupe =",p$n,"· δ =",p$delta,"· marge ±",p$marge),
 MC27=paste("couples =",p$n,"· ρ =",p$rho,"· δ =",p$delta),
 MC28=paste("n par groupe =",p$n,"· Y",p$forme,"· δ =",p$delta),
 MC29=paste("n =",p$n,"· X =",p$x0),
 MC30=paste("n =",p$n,"· proportion vraie",100*p$p,"%"))
LECTURE_D<-list(
 MC26=c("L’absence de rejet de zéro (IC 95 % contenant zéro) ne démontre pas l’équivalence. Le TOST exige que l’IC à 90 % soit entièrement compris entre les deux marges définies a priori.",
 "Dans la zone d’équivalence |δ| < marge, le taux TOST est une puissance. À la frontière ou au-delà, c’est une erreur ; à la frontière, il ne doit pas dépasser 5 %. Le taux de non-significativité n’est pas un taux de preuve d’équivalence.",
 "Les décisions peuvent coïncider ou diverger ; une différence statistiquement significative peut être suffisamment petite pour satisfaire l’équivalence."),
 MC27=c("Les deux méthodes estiment la même différence de moyennes. La variance de la différence au sein d’un couple vaut 2(1−ρ). Une corrélation positive réduit cette variance ; une corrélation négative l’augmente.",
 "L’IC du test apparié est exact dans ce modèle normal. L’IC du t indépendant ne tient pas compte de la covariance. Comparez couverture, largeur et rejet. Quand δ = 0, les rejets sont des erreurs de type I."),
 MC28=c("La différence de moyennes vaut δ. La probabilité de supériorité vaut P(Y > X) ; 0,5 signifie autant de chances dans chaque sens. Même des moyennes égales n’impliquent pas nécessairement une probabilité de 0,5.",
 "Welch et l'intervalle de supériorité basé sur les placements répondent à deux questions, avec des unités différentes : ne comparez pas directement leurs RMSE. Les deux IC sont approximatifs ; celui des placements est tronqué à [0,1] et peut être indéfini si sa variance estimée est nulle.",
 "La probabilité de supériorité n’est pas la probabilité d’un effet causal individuel. Elle compare deux tirages indépendants."),
 MC29=c("L’IC de la moyenne vise E(Y|X). L’intervalle de prédiction ajoute la variance des erreurs individuelles : le même modèle prédit la même valeur centrale, mais avec une incertitude plus grande.",
 "Le niveau de 95 % s’applique à la couverture de la moyenne pour le premier intervalle et à la couverture d’une nouvelle observation pour le second. Les deux couvertures sont affichées pour chaque méthode afin de montrer les conséquences d’un mauvais usage.",
 "Quand n augmente, l’IC de la moyenne se resserre ; l’incertitude individuelle ne disparaît pas."),
 MC30=c("Wald utilise la proportion observée et son erreur standard estimée ; il peut donner un intervalle de largeur nulle lorsque tous les essais échouent, ou des bornes hors [0,1].",
 "Wilson inverse le test de score. Clopper–Pearson inverse les tests binomiaux exacts à queues égales : sa couverture est au moins nominale mais souvent conservatrice. Comparez couverture et largeur, sans confondre les deux.",
 "La théorie est calculée par énumération exacte des n+1 résultats possibles et pondération binomiale. Le terme exact ne signifie pas couverture égale à 95 % pour chaque p."))
d_cols<-function(id)switch(id,MC26=c("taux_decision","couverture","largeur_moyenne"),MC27=c("couverture","taux_decision","largeur_moyenne"),
 MC28=c("cible","moyenne","couverture","validite"),MC29=c("couverture","couverture_future","largeur_moyenne"),
 MC30=c("couverture","largeur_moyenne"))
D_LABELS<-c(cible="Cible",moyenne="Estimation moyenne",couverture="Couverture de la cible",largeur_moyenne="Largeur moyenne",
 taux_decision="Taux de décision",couverture_future="Couverture d’un nouvel Y",validite="IC valides")
D_PERCENT<-c("couverture","taux_decision","couverture_future","validite")
resultats_d<-function(a){
 id<-a$plan$id;t<-a$table;camp<-a$campagne;ref<-a$ref
 cols<-unique(c("cible","moyenne",d_cols(id),"validite"))
 lab<-D_LABELS[cols];if(id=="MC26")lab[cols=="couverture"]<-"Couverture (95 % / 90 %)"
 if(id=="MC26")lab[cols=="taux_decision"]<-"Non-significatif / TOST"
 if(id=="MC27")lab[cols=="taux_decision"]<-"Rejet de zéro"
 th<-c(moyenne="moyenne_theorie",couverture="couverture_theorie",taux_decision="decision_theorie",couverture_future="future_theorie")
 fmt<-function(x,k)if(length(x)!=1||!is.finite(x))"—"else if(k%in%D_PERCENT)pct(x)else formatC(x,digits=3,format="f",decimal.mark=",")
 cellule<-function(i,k){
  v<-t[[k]][i];q<-if(k%in%names(th))ref[[th[[k]]]][i]else NA_real_
  z<-if(!is.null(camp))camp[[k]][i]else NA_real_
  tags$td(strong(fmt(v,k)),if(is.finite(q))tags$small(paste("Théorie :",fmt(q,k))),if(length(z)&&is.finite(z))tags$small(paste("Référence :",fmt(z,k))))
 }
 div(class="panel results-panel",
  div(class="result-heading",div(span(class="eyebrow",paste(id,"· Résultats de votre simulation")),h2(NOMS_D[[id]]),p(class="subtle",d_param(a$plan))),
   div(class="count",strong(format(a$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
  if(nzchar(a$prediction))div(class="callout",strong("Votre prédiction : "),a$prediction),
  plotOutput("plot_d",height="340px"),
  p(class="hint",if(id=="MC26")"Taux de non-significativité et d’équivalence : deux décisions différentes. Pas de ligne nominale commune."else if(id=="MC29")"Les couvertures de la moyenne et d’un nouvel individu ne répondent pas à la même question."else "La couverture est calculée parmi les IC valides. Les losanges indiquent les valeurs théoriques disponibles."),
  div(class="table-wrap",tags$table(class="result-table",tags$thead(tags$tr(tags$th("Méthode"),lapply(lab,tags$th))),
   tags$tbody(lapply(seq_len(nrow(t)),function(i)tags$tr(tags$th(scope="row",t$methode[i]),lapply(cols,function(k)cellule(i,k))))))),
  p(class="hint",if(is.null(camp))"Simulation de référence non installée."else paste(format(camp$repetitions[1],big.mark=" ",scientific=FALSE),"répétitions par condition dans la simulation de référence.")),
  div(class="reading",h3("Comprendre vos résultats"),lapply(LECTURE_D[[id]],tags$p)),
  div(class="result-actions",downloadLink("download","Télécharger le bilan (CSV)",class="download-button"),
   downloadLink("download_detail_d","Télécharger les répétitions appariées (CSV)"),
   if(!is.null(camp))downloadLink("download_campagne_d","Télécharger toute la simulation de référence (CSV)")),
  tags$details(class="advanced",tags$summary("Informations de reproduction"),p(paste("Graine :",a$seed,"| Durée :",round(a$secondes,2),"s.")),
   p("La cible, les bornes, la décision éventuelle et le futur Y éventuel figurent dans le CSV détaillé. Une valeur absente n’est jamais remplacée par zéro.")))
}
plot_d_result<-function(a){
 t<-a$table;id<-a$plan$id;ref<-a$ref
 cols<-switch(id,MC26="taux_decision",MC27=c("couverture","taux_decision"),MC28="couverture",MC29=c("couverture","couverture_future"),MC30="couverture")
 th<-c(couverture="couverture_theorie",taux_decision="decision_theorie",couverture_future="future_theorie")
 if(length(cols)==1L){
  ic<-ic_binom(t[[cols]],n_valides(a))
  return(graph_taux(t[[cols]],ic[,1],ic[,2],ped_short_labels(id),c("#2878B5","#B64A51","#00886F"),ref=ref[[th[[cols]]]],
   cible=if(id=="MC26")NULL else .95,ylab=if(id=="MC26")"Décision (%)" else "Couverture (%)",nom_cible="Niveau nominal"))
 }
 v<-base::t(as.matrix(t[,cols,drop=FALSE]))*100
 par(mar=c(5.4,4.5,1,.7),las=1,bg="white",col.axis="#415454")
 b<-barplot(v,beside=TRUE,names.arg=ped_short_labels(id),cex.names=.8,ylim=c(0,128),yaxt="n",col=c("#2878B5","#B64A51")[seq_along(cols)],border=NA,ylab="Pourcentage");axis(2,at=seq(0,100,20),las=1)
 barres_ic(b,v/100,n_valides(a))
 for(i in seq_along(cols)){
  x<-matrix(b,nrow=length(cols))[i,];y<-100*ref[[th[[cols[i]]]]];ok<-is.finite(y)
  points(x[ok],y[ok],pch=23,bg="white",col="#243E3D",cex=1.1)
 }
 if(id!="MC26")abline(h=95,lty=2,col="#365652")
 if(length(cols)>1)legend("top",legend=if(id=="MC29")c("Moyenne","Nouvel Y")else c("Couverture","Rejet"),fill=c("#2878B5","#B64A51"),bty="n",horiz=TRUE,cex=.85)
}
