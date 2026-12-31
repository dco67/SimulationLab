# Couche de présentation autonome. Ne lance ni ne modifie aucun calcul statistique.
source("R/pedagogie_contenu.R",local=TRUE,encoding="UTF-8")
source("R/pedagogie_contenu_c.R",local=TRUE,encoding="UTF-8")
source("R/pedagogie_contenu_d.R",local=TRUE,encoding="UTF-8")
source("R/pedagogie_contenu_e.R",local=TRUE,encoding="UTF-8")
source("R/pedagogie_contenu_f.R",local=TRUE,encoding="UTF-8")
source("R/pedagogie_contenu_g.R",local=TRUE,encoding="UTF-8")
source("R/pedagogie_contenu_h.R",local=TRUE,encoding="UTF-8")
PED_IDS <- names(PED)
PED_PRED <- setNames(c("prediction_t","prediction_t","prediction_m","prediction_ic",
 "prediction_boot","prediction_power","prediction_stop","prediction_conf","prediction_fid","prediction_over",
 paste0("pred_",sprintf("MC%02d",11:50))),PED_IDS)
# Seuls les indicateurs déjà calculés par les moteurs sont affichés.
PED_METRIQUES <- list(
 MC01=c(taux="Rejet (%)"),MC02=c(taux="Rejet (%)"),
 MC03=c(FWER="FWER (%)",FDR="FDR (%)",puissance="Puissance (%)"),
 MC04=c(couverture="Couverture (%)",largeur_moyenne="Largeur moyenne"),
 MC05=c(couverture="Couverture (%)",largeur_moyenne="Largeur moyenne",nb_invalides="IC invalides"),
 MC06=c(taux="Rejet (%)"),MC07=c(taux="Rejet (%)",n_moyen_par_groupe="n moyen par groupe"),
 MC08=c(pente_moyenne="Pente moyenne",taux_rejet="Rejet (%)"),
 MC09=c(moyenne="Corrélation moyenne",RMSE_latent="RMSE (cible latente)",hors_bornes="Hors bornes (%)"),
 MC10=c(train="MSE entraînement",cv="MSE validation croisée",test="MSE test indépendant"),
 MC11=c(moyenne="Moyenne",biais="Biais",RMSE="RMSE",couverture="Couverture (%)"),
 MC12=c(taux_rejet="Rejet (%)",couverture="Couverture (%)",largeur_moyenne="Largeur moyenne"),
 MC13=c(biais="Biais",RMSE="RMSE",couverture="Couverture (%)"),
 MC14=c(moyenne="Changement estimé",RMSE="RMSE",taux_rejet="Rejet (%)"),
 MC15=c(RMSE="RMSE",taux_rejet="Rejet (%)",couverture="Couverture (%)"),
 MC16=c(moyenne="Moyenne",RMSE="RMSE",taux_rejet="Rejet (%)"),
 MC17=c(moyenne="Moyenne",RMSE="RMSE",taux_rejet="Rejet (%)"),
 MC18=c(moyenne="Effet indirect moyen",biais="Biais",couverture="Couverture (%)"),
 MC19=c(cible="Fidélité vraie",moyenne="Moyenne",biais="Biais",RMSE="RMSE"),
 MC20=c(moyenne="Moyenne",couverture="Couverture (%)",taux_rejet="Rejet (%)",nb_invalides="Synthèses invalides"))
PED_METRIQUES <- c(PED_METRIQUES,list(
 MC21=c(couverture="Couverture (%)",taux_rejet="Rejet (%)",largeur_moyenne="Largeur moyenne"),
 MC22=c(biais="Biais",RMSE="RMSE",couverture="Couverture (%)"),
 MC23=c(biais="Biais",RMSE="RMSE",validite="Valides (%)"),
 MC24=c(moyenne="Moyenne",validite="Valides (%)",couverture="Couverture parmi IC (%)",couverture_toutes="Couverture toutes études (%)"),
 MC25=c(moyenne="Moyenne",couverture="Couverture causale (%)",couverture_modele="Couverture modèle (%)",taux_rejet="Rejet (%)")))
PED_METRIQUES <- c(PED_METRIQUES,list(
 MC26=c(taux_decision="Décision (%)",couverture="Couverture (%)",largeur_moyenne="Largeur moyenne"),
 MC27=c(couverture="Couverture (%)",taux_decision="Rejet (%)",largeur_moyenne="Largeur moyenne"),
 MC28=c(cible="Cible",moyenne="Moyenne",couverture="Couverture (%)",validite="IC valides (%)"),
 MC29=c(couverture="Couverture moyenne (%)",couverture_future="Couverture individuelle (%)",largeur_moyenne="Largeur moyenne"),
 MC30=c(couverture="Couverture (%)",largeur_moyenne="Largeur moyenne")))
PED_METRIQUES <- c(PED_METRIQUES,list(
 MC31=c(correct="Correct (%)",sous="Sous (%)",sur="Sur (%)"),
 MC32=c(moyenne="Corrélation moyenne",biais="Biais",RMSE="RMSE",validite="Valides (%)"),
 MC33=c(moyenne="Différence latente moyenne",biais="Biais",couverture="Couverture (%)"),
 MC34=c(correct="Correct (%)",sur="Sur (%)",correct_toutes="Correct toutes études (%)",validite="Valides (%)"),
 MC35=c(moyenne="Coefficient moyen",RMSE="RMSE",validite="Valides (%)"),
 MC36=c(RMSE="RMSE",couverture="Couverture (%)",largeur_moyenne="Largeur moyenne"),
 MC37=c(RMSE="RMSE",taux_rejet="Rejet (%)",couverture="Couverture (%)"),
 MC38=c(couverture="Couverture (%)",largeur_moyenne="Largeur moyenne",tau2_moyenne="Tau² moyen"),
 MC39=c(cible="Survie vraie",moyenne="Survie moyenne",couverture_toutes="Couverture toutes (%)",validite_IC="IC valides (%)"),
 MC40=c(biais="Biais",RMSE="RMSE",couverture="Couverture (%)")))
PED_METRIQUES<-c(PED_METRIQUES,list(
 MC41=c(RMSE="RMSE",couverture="Couverture (%)",largeur_moyenne="Largeur moyenne"),
 MC42=c(biais="Biais",couverture="Couverture (%)",retention="Suivi complet (%)",ess="Taille effective"),
 MC43=c(cible="Cible",biais="Biais",RMSE="RMSE",ess="Taille effective",couverture="Couverture (%)"),
 MC44=c(mediane="Médiane",erreur_abs_mediane="Erreur abs. médiane",couverture="Couverture (%)",nonborne="Non bornés (%)"),
 MC45=c(auc="AUC",brier="Brier",cal_int="Intercept calibration",cal_slope="Pente calibration")))
PED_METRIQUES<-c(PED_METRIQUES,list(
 MC46=c(taux_rejet="Rejet (%)",couverture="Couverture (%)",resid_r1="Autocorrélation résiduelle"),
 MC47=c(cible="Cible",moyenne="Moyenne",OR_cible="OR cible",couverture="Couverture (%)"),
 MC48=c(mse_test="MSE test",risque="Risque exact",coef_RMSE="RMSE coefficients",tpr="Récupération (%)",fdr="Faux sélectionnés (%)",jaccard="Jaccard"),
 MC49=c(cible="Cible",moyenne="Moyenne",couverture="Couverture (%)",taux_rejet="Rejet (%)"),
 MC50=c(cible="Incidence cible",moyenne="Moyenne",biais="Biais",RMSE="RMSE",validite="Valides (%)")))
PED_PERCENT <- c("tpr","fdr","validite_stabilite","retention","nonborne","validite_IC","correct","sous","sur","correct_toutes","borne","convergence","taux_decision","couverture_future","validite","couverture_toutes","couverture_modele","taux","FWER","FDR","puissance","couverture","taux_rejet","hors_bornes")
ped_fmt<-function(x,k=""){
 if(length(x)!=1L||!is.finite(x))return("Non défini")
 if(k%in%PED_PERCENT)return(paste0(formatC(100*x,digits=2,format="f",decimal.mark=",")," %"))
 if(k=="nb_invalides")return(as.character(as.integer(x)))
 formatC(x,digits=3,format="f",decimal.mark=",")
}
# Presets complets, dérivés de la base commune de chaque parcours.
ped_preset<-function(id,i){
 stopifnot(id%in%PED_IDS,length(i)==1L,i%in%1:3)
 modifyList(PED[[id]]$base,PED[[id]]$etapes[[i]]$modifs)
}
ped_equal<-function(x,y){
 if(length(x)!=1L||length(y)!=1L||is.na(x)||is.na(y))return(FALSE)
 if(identical(as.character(x),as.character(y)))return(TRUE)
 a<-suppressWarnings(as.numeric(x));b<-suppressWarnings(as.numeric(y))
 is.finite(a)&&is.finite(b)&&abs(a-b)<1e-12
}
ped_match<-function(id,input){
 if(!id%in%PED_IDS)return(integer(0))
 which(vapply(1:3,function(i){
  p<-ped_preset(id,i)
  all(vapply(names(p),function(k)ped_equal(input[[k]],p[[k]]),logical(1)))
 },logical(1)))
}
ped_short_labels<-function(id) switch(id,
 MC11=c("Moyenne\nbrute","Post-\nstratification"),
 MC12=c("Individus\nindépendants","Moyennes\npar grappe"),
 MC13=c("Données\ncomplètes","Cas\ndisponibles","Imputation\nmoyenne","Imputation\nmultiple"),
 MC14=c("Avant-après\nsans témoin","Différence des\nchangements"),
 MC15=c("Régression\ncontinue","Dicho-\ntomisation"),
 MC16=c("Pente X1","Pente X2","Somme des\npentes","Différence\ndes pentes"),
 MC17=c("Pente\ncommune","Pente A","Pente B","Interaction\nB − A"),
 MC18=c("Indirect\nnon ajusté","Indirect\najusté"),
 MC19=c("Alpha","Oméga"),
 MC20=c("Toutes les\nétudes","Études\npubliées"),
 MC21=c("MCO classique","MCO HC3"),MC22=c("Linéaire","Quadratique"),
 MC23=c("MCO","Huber","Huber pondéré"),
 MC24=c("ML","Correction 0,5"),MC25=c("Brut","Ajusté C","Oracle U"),
 MC26=c("Non significatif","TOST"),MC27=c("Apparié","Indépendant"),MC28=c("Welch","Supériorité"),
 MC29=c("IC moyenne","Prédiction"),MC30=c("Wald","Wilson","Clopper–Pearson"),
 MC31=c("Kaiser","Parallèle","MAP"),MC32=c("Pearson","Polychorique"),MC33=c("Scalaire","Ancres"),
 MC34=c("AIC","BIC"),MC35=c("Composites","SEM à mesure fixée","Oracle"),
 MC36=c("Final","Changement","ANCOVA"),MC37=c("Naïf","Bonferroni","Réplication"),
 MC38=c("Effet commun","DL","DL + HK modifié","Oracle"),MC39=c("Naïf","Kaplan–Meier"),
 MC40=c("Classique","Bayésien"),MC41=c("MCO","Intercept","Pente aléatoire"),
 MC42=c("Complets","Mixte GLS","IPW"),MC43=c("Brut","Régression","IPW","Chevauchement"),
 MC44=c("MCO","2SLS","AR"),MC45=c("Test A","Test B","B recalibré"),
 MC46=c("Niveaux","Différences","Préblanchi"),MC47=c("Log OR marginal","Log OR cond.","Diff. risques"),
 MC48=c("MCO","Ridge","LASSO","Elastic Net"),MC49=c("Logs absolus","Proportions","ALR","CLR","ILR"),
 MC50=c("Fraction brute","1 − KM","Aalen–Johansen"),NULL)
# Nous stockons des tableaux de synthèse seulement, pas les données détaillées.
ped_snapshot<-function(ans){
 id<-ans$plan$id;cols<-names(PED_METRIQUES[[id]]);t<-ans$table
 stopifnot(id%in%PED_IDS,all(c("methode",cols)%in%names(t)))
 list(table=t[,c("methode",cols),drop=FALSE],B=ans$B,seed=ans$seed,prediction=ped_pred_lib(ans$prediction))
}
# Marge d'erreur Monte-Carlo à 95 % d'un indicateur du bilan (NA si non calculable).
ped_marge<-function(ans,k,i=1L){
 t<-ans$table;x<-t[[k]][i]
 if(length(x)!=1L||!is.finite(x))return(NA_real_)
 col<-intersect(c(paste0(k,"_MCSE"),paste0("MCSE_",k),if(k=="taux")"MCSE",if(k=="taux_rejet")"MCSE_rejet",
   if(k%in%c("biais","moyenne"))"MCSE_moyenne"),names(t))
 if(length(col)){m<-t[[col[1]]][i];return(if(is.finite(m)&&m>0)1.96*m else NA_real_)}
 if(k%in%PED_PERCENT){
  n<-if("nb_valides"%in%names(t)&&is.finite(t$nb_valides[i])&&t$nb_valides[i]>0)t$nb_valides[i]else ans$B
  if(x<=0||x>=1||!is.finite(n))return(NA_real_)
  return(1.96*sqrt(x*(1-x)/n))
 }
 NA_real_
}
ped_num<-function(ans,k,i=1L){
 if(!k%in%names(ans$table))return("Non défini")
 v<-ped_fmt(ans$table[[k]][i],k);m<-ped_marge(ans,k,i)
 if(!is.finite(m))return(v)
 if(k%in%PED_PERCENT)paste0(v," (± ",formatC(100*m,digits=1,format="f",decimal.mark=",")," pt)")
 else paste0(v," (± ",formatC(m,digits=3,format="f",decimal.mark=","),")")
}
# Libellé lisible d'une prédiction enregistrée.
PED_PRED_LIB<-c(Student="Student rejettera plus souvent",Welch="Welch rejettera plus souvent",Proches="Les taux seront proches",
 "≤ 5 %"="Au plus 5 %","5–50 %"="Entre 5 % et 50 %","> 50 %"="Supérieur à 50 %")
ped_pred_lib<-function(x){if(is.null(x)||!nzchar(x))return("");if(x%in%names(PED_PRED_LIB))unname(PED_PRED_LIB[x])else x}
# Lecture immédiate ancrée dans les données de la dernière simulation.
ped_observation<-function(a){
 p<-a$plan;num<-function(k,i=1L)ped_num(a,k,i)
 f<-function(x)ped_fmt(x)
 pc<-function(x){if(length(x)==1L&&is.finite(x))paste0(formatC(100*x,format="f",digits=2,decimal.mark=",")," %")else "Non défini"}
 rejet<-function(i=1L)num("taux_rejet",i)
 switch(p$id,
 MC01=paste0("Student : ",num("taux")," de rejets ; Welch : ",num("taux",2),". ",if(p$delta==0)"Dans cette configuration, les deux moyennes sont égales : ces rejets sont des erreurs de type I. Comparez-les au seuil de 5 %."else "Les moyennes diffèrent : les taux mesurent la détection de cet effet."),
 MC02=paste0("Avec la distribution ",p$distribution,", Student rejette dans ",num("taux")," des études, Welch dans ",num("taux",2),". ",if(p$delta==0)"Les deux moyennes sont égales : comparez à 5 %."else "L’effet réel est non nul : un rejet correspond à sa détection, sous réserve de la validité du test."),
 MC03=paste0("Sans correction, au moins une hypothèse nulle vraie est rejetée dans ",num("FWER")," des familles. Avec Holm, ",num("FWER",3),". Le FDR de BH est ",num("FDR",4),". ",if(p$m1==0)"Il n’y a aucun effet réel : la puissance n’est pas définie."else paste0("Avec les effets réels présents, la puissance moyenne de BH est ",num("puissance",4),".")),
 MC04=paste0("La méthode t couvre la moyenne vraie dans ",num("couverture")," des études, avec une largeur moyenne de ",num("largeur_moyenne"),". La confiance annoncée est ",pc(p$confiance),"."),
 MC05=paste0("La couverture de t est ",num("couverture"),", du percentile ",num("couverture",2)," et de Bootstrap-t ",num("couverture",4),". Examinez aussi leur largeur : une couverture plus élevée peut être obtenue avec un intervalle plus large."),
 MC06=paste0("Le test rejette ",num("taux")," des études ; la référence exacte vaut ",pc(a$ref$taux_exact[1]),". ",if(p$d==0)"Sous effet nul, il s’agit de l’erreur de type I."else paste0("Comparez à la puissance recherchée de ",pc(p$cible),".")),
 MC07=paste0("Analyse finale : ",num("taux")," ; arrêt naïf : ",num("taux",2)," ; arrêt Bonferroni : ",num("taux",3),". ",if(p$d==0)"L’effet vrai est nul : chaque rejet est ici un faux positif."else "L’effet vrai est non nul : comparez les capacités de détection et les effectifs moyens."),
 MC08=paste0("Pente brute moyenne : ",num("pente_moyenne")," ; pente ajustée : ",num("pente_moyenne",2),". L’effet direct vrai du modèle est ",f(p$beta),". Les deux estimations ne visent pas nécessairement le même paramètre."),
 MC09=paste0("Corrélation des scores vrais : ",num("moyenne")," ; observée : ",num("moyenne",2)," ; corrigée : ",num("moyenne",3),". La corrélation latente vaut ",f(p$rho),". Regardez aussi la RMSE de la cible latente et les corrections hors bornes."),
 MC10=paste0("Sur le test indépendant, la MSE moyenne est ",num("test")," pour le modèle à 3 prédicteurs et ",num("test",2)," pour le modèle complet. Sur l’entraînement, les MSE sont ",num("train")," et ",num("train",2),". Comparez ces deux classements."),
 MC11=paste0("La cible est ",f(p$cible),". Moyenne brute : ",num("moyenne")," ; post-stratification : ",num("moyenne",2),". Les biais sont ",num("biais")," et ",num("biais",2),"."),
 MC12=paste0("Rejets avec indépendance supposée : ",rejet()," ; avec moyennes par grappe : ",rejet(2),". ",if(p$mu==0)"La moyenne vraie est nulle : ce sont des faux positifs."else "La moyenne vraie est non nulle : le taux de rejet ne suffit pas à établir la validité des IC."),
 MC13=paste0("Biais des cas disponibles : ",num("biais",2)," ; de l’imputation multiple : ",num("biais",4),". La couverture des IC de l’imputation simple vaut ",num("couverture",3),", celle de l’imputation multiple ",num("couverture",4),"."),
 MC14=paste0("Le changement moyen sans témoin est ",num("moyenne")," ; la différence des changements est ",num("moyenne",2),". L’effet réel fixé vaut ",f(p$delta),"."),
 MC15=paste0("RMSE de la régression continue : ",num("RMSE")," ; de la dichotomisation : ",num("RMSE",2),". Taux de rejet respectifs : ",rejet()," et ",rejet(2),". ",if(p$beta==0)"Ici, les rejets sont des faux positifs."else "La pente vraie non nulle est la cible commune."),
 MC16=paste0("RMSE de X1 : ",num("RMSE")," ; de X2 : ",num("RMSE",2)," ; de leur somme : ",num("RMSE",3)," ; de leur différence : ",num("RMSE",4),". Le test F conjoint rejette dans ",pc(a$aux$rejet_F_joint)," des études. ",if(p$b==0)"Les pentes et la somme sont nulles."else "Les pentes et leur somme sont non nulles : leurs rejets dépendent de la puissance."," La différence vraie est nulle ; ses rejets mesurent l’erreur de type I."),
 MC17=paste0("Les estimations moyennes des pentes A et B sont ",num("moyenne",2)," et ",num("moyenne",3),". Le test direct de l’interaction rejette dans ",pc(a$aux$rejet_interaction)," des études. La discordance de significativité sans interaction significative survient dans ",pc(a$aux$discordance_sans_interaction),". La différence vraie vaut ",f(2*p$delta),"."),
 MC18=paste0("Effet indirect vrai : ",f(p$a*p$b),". Estimation sans ajustement : ",num("moyenne")," ; avec Z : ",num("moyenne",2),". Les couvertures observées des IC de Sobel sont ",num("couverture")," et ",num("couverture",2),"."),
 MC19=paste0("Fidélité vraie : ",num("cible"),". Alpha moyen : ",num("moyenne")," ; oméga moyen : ",num("moyenne",2),". Biais respectifs : ",num("biais")," et ",num("biais",2),". Convergence de l’ajustement d’oméga : ",pc(a$aux$proportion_convergence),"."),
 MC20=paste0("Synthèse de toutes les études : ",num("moyenne")," ; synthèse publiée : ",num("moyenne",2),". L’effet réel vaut ",f(p$delta),". ",pc(a$aux$aucune_publication)," des familles n’ont aucune publication et ne produisent pas de synthèse publiée valide."),
 MC21=paste0("Couverture classique : ",num("couverture")," ; HC3 : ",num("couverture",2),". Les pentes moyennes sont identiques : ",num("moyenne"),". Comparez la largeur des intervalles et leurs rejets."),
 MC22=paste0("Cible à X = 2 : ",num("cible"),". Biais de la droite : ",num("biais")," ; du modèle quadratique : ",num("biais",2),". Couvertures respectives : ",num("couverture")," et ",num("couverture",2),"."),
 MC23=paste0("RMSE des moindres carrés : ",num("RMSE")," ; Huber : ",num("RMSE",2)," ; Huber pondéré : ",num("RMSE",3),". La cible est la pente propre 0,5. Les proportions de résultats valides figurent au tableau."),
 MC24=paste0("Estimations finies ML : ",num("validite")," ; correction 0,5 : ",num("validite",2),". Couverture sur toutes les études : ",num("couverture_toutes")," et ",num("couverture_toutes",2),". Les IC absents ne couvrent pas la cible."),
 MC26=paste0("Résultat non significatif : ",num("taux_decision")," ; équivalence TOST : ",num("taux_decision",2),". La marge vaut ±",f(p$marge)," ; la différence vraie vaut ",f(p$delta),"."),
 MC27=paste0("Couverture du t apparié : ",num("couverture")," ; du t indépendant : ",num("couverture",2),". Les largeurs respectives sont ",num("largeur_moyenne")," et ",num("largeur_moyenne",2),"."),
 MC28=paste0("Différence moyenne vraie : ",num("cible")," ; supériorité vraie : ",num("cible",2),". Les estimations moyennes valent ",num("moyenne")," et ",num("moyenne",2),". Les cibles et les unités diffèrent."),
 MC29=paste0("Pour un nouvel individu, couverture de l’IC de la moyenne : ",num("couverture_future")," ; de la prédiction : ",num("couverture_future",2),". Les largeurs sont ",num("largeur_moyenne")," et ",num("largeur_moyenne",2),"."),
 MC31=paste0("Rétention correcte avec Kaiser : ",num("correct")," ; analyse parallèle : ",num("correct",2)," ; MAP : ",num("correct",3),". Le nombre de facteurs vrai ici est ",p$k,"."),
 MC32=paste0("Corrélation latente vraie : ",num("cible"),". Pearson moyen : ",num("moyenne")," ; polychorique : ",num("moyenne",2),". Comparez RMSE et estimations valides."),
 MC33=paste0("Différence latente vraie : ",num("cible"),". Estimation scalaire moyenne : ",num("moyenne")," ; avec les ancres : ",num("moyenne",2),". Couvertures : ",num("couverture")," et ",num("couverture",2),"."),
 MC34=paste0("Nombre de profils générateur : ",num("cible"),". Sur-rétention AIC : ",num("sur")," ; BIC : ",num("sur",2),". Ajustements valides : ",num("validite"),". Le taux correct toutes études inclut les échecs."),
 MC36=paste0("L’effet vrai vaut ",num("cible"),". RMSE du score final : ",num("RMSE")," ; changement : ",num("RMSE",2)," ; ANCOVA : ",num("RMSE",3),". Comparez aussi les largeurs."),
 MC37=paste0("Couverture naïve : ",num("couverture")," ; Bonferroni : ",num("couverture",2)," ; réplication indépendante : ",num("couverture",3),". La correction ne change pas l’estimation sélectionnée."),
 MC38=paste0("Couverture effet commun : ",num("couverture")," ; DL : ",num("couverture",2)," ; HK modifié : ",num("couverture",3)," ; oracle : ",num("couverture",4),". Comparez les largeurs."),
 MC39=paste0("Survie vraie : ",num("cible"),". Survie moyenne naïve : ",num("moyenne")," ; Kaplan–Meier : ",num("moyenne",2),". IC valides Kaplan–Meier : ",num("validite_IC",2),"."),
 MC41=paste0("Couverture MCO : ",num("couverture")," ; intercept : ",num("couverture",2)," ; pentes aléatoires : ",num("couverture",3),". Toutes les estimations ponctuelles coïncident."),
 MC42=paste0("Biais des cas complets : ",num("biais")," ; modèle mixte : ",num("biais",2)," ; pondération : ",num("biais",3),". Suivi complet : ",num("retention"),"."),
 MC43=paste0("ATE : ",num("cible",3)," ; ATO : ",num("cible",4),". RMSE IPW : ",num("RMSE",3)," ; chevauchement : ",num("RMSE",4),". Comparez les cibles et tailles effectives."),
 MC44=paste0("Couverture 2SLS : ",num("couverture",2)," ; Anderson–Rubin : ",num("couverture",3),". Ensembles AR non bornés : ",num("nonborne",3),"."),
 MC45=paste0("AUC A : ",num("auc")," ; B : ",num("auc",2)," ; B recalibré : ",num("auc",3),". Brier B : ",num("brier",2)," ; après recalibration : ",num("brier",3),"."),
 MC46=paste0("Faux positifs en niveaux : ",num("taux_rejet")," ; différences : ",num("taux_rejet",2)," ; préblanchiment : ",num("taux_rejet",3),". La pente vraie est nulle."),
 MC47=paste0("OR marginal cible : ",num("OR_cible")," ; conditionnel : ",num("OR_cible",2),". Les cibles peuvent différer même sans confusion."),
 MC48=paste0("Risque exact MCO : ",num("risque")," ; Ridge : ",num("risque",2)," ; LASSO : ",num("risque",3)," ; Elastic Net : ",num("risque",4),". Comparez aussi la stabilité et la récupération."),
 MC49=paste0("Corrélation moyenne des logs : ",num("moyenne")," ; proportions : ",num("moyenne",2)," ; ILR : ",num("moyenne",5),". Les représentations ont des cibles distinctes."),
 MC50=paste0("Incidence vraie : ",num("cible")," ; fraction brute moyenne : ",num("moyenne")," ; risque net KM : ",num("moyenne",2)," ; Aalen–Johansen : ",num("moyenne",3),". Comparez les biais et la validité."),
 MC40=paste0("Biais classique : ",num("biais")," ; bayésien : ",num("biais",2),". Couverture classique : ",num("couverture")," ; bayésienne : ",num("couverture",2),"."),
 MC35=paste0("Coefficient structurel vrai : ",num("cible"),". RMSE composite : ",num("RMSE")," ; moments corrigés : ",num("RMSE",2)," ; oracle : ",num("RMSE",3),". Solutions corrigées valides : ",num("validite",2),"."),
 MC30=paste0("Couvertures de Wald : ",num("couverture")," ; Wilson : ",num("couverture",2)," ; Clopper–Pearson : ",num("couverture",3),". Comparez chacune au niveau attendu de 95 %."),
 MC25=paste0("Effet causal vrai : ",num("cible"),". Pente brute moyenne : ",num("moyenne")," ; ajustée C : ",num("moyenne",2),". La couverture de la cible causale pour C est ",num("couverture",2),", celle de sa cible de modèle ",num("couverture_modele",2),"."),
 "")
}
ped_glossaire <- c(
 "Étude et répétition"="L’effectif n désigne le nombre de personnes (ou observations) dans une étude ; B désigne le nombre d’études artificielles répétées. Dans MC03, B représente des familles de tests ; dans MC20, des ensembles d’études. Augmenter B précise les résultats Monte-Carlo, pas les estimations d’une étude particulière.",
 "Cible et moyenne"="La cible est la valeur de population que l’estimateur cherche à retrouver. La moyenne du tableau est la moyenne des estimations obtenues sur les B répétitions. Selon l’expérience, différentes méthodes peuvent avoir différentes cibles.",
 "Biais, dispersion et RMSE"="Biais = moyenne des estimations − cible. Écart-type : dispersion des estimations. RMSE = racine de la moyenne des erreurs au carré ; elle combine biais et dispersion dans l’unité de la cible. Une moyenne proche de la cible n’implique pas des estimations précises.",
 "IC et couverture"="L’intervalle de confiance est construit dans une étude. Sa couverture est la fréquence à laquelle la procédure contient la valeur vraie dans les études répétées valides. La ligne de 95 % indique le niveau nominal si les IC sont à 95 %. Une couverture de 95 % n’est pas une probabilité a posteriori de la cible pour un intervalle déjà observé.",
 "Rejet, risque de type I et puissance"="Rejeter signifie que le test refuse sa valeur nulle. Si cette valeur est vraie, le taux de rejet mesure l’erreur de type I ; si elle est fausse, il mesure la détection de l’effet (puissance sous le modèle). Dans MC11 la valeur testée est 100 ; dans la plupart des autres expériences elle est zéro. Pour MC16 et MC17, chaque contraste a sa propre cible et la nature du rejet peut donc varier d’une ligne à l’autre.",
 "Théorie, référence et marge Monte-Carlo"="La théorie, lorsqu’elle existe, donne une valeur analytique dans le modèle posé. La référence est une simulation indépendante de grande taille avec les mêmes paramètres ; ce n’est pas une vérité exacte. Votre propre simulation comporte une marge d’erreur Monte-Carlo, indiquée par « ± » : un écart plus petit que cette marge peut s’expliquer par le seul hasard de la simulation, et diminue quand B augmente.",
 "Diagrammes et valeurs non définies"="Une boîte résume les estimations des répétitions, avec médiane, quartiles et valeurs extrêmes. Lisez l’axe vertical pour savoir s’il représente une estimation, une erreur par rapport à la cible ou un autre indicateur. Une valeur non définie n’est pas zéro ; la couverture et le rejet utilisent les résultats valides.")
ped_guide_ui<-function(id,hist){
 g<-PED[[id]];done<-vapply(1:3,function(i)!is.null(hist[[as.character(i)]]),logical(1))
 div(class="panel ped-guide",
  div(class="ped-head",div(h2("Parcours guidé"),p(class="hint",paste(sum(done),"sur 3 configurations enregistrées"))),
      actionButton("ped_help","Notions et aide",class="ped-light")),
  p(class="ped-situation",g$situation),
  div(class="ped-goal",strong("Objectif : "),g$objectif),
  p(class="hint","Appliquez une configuration, faites une prédiction dans le panneau des paramètres (elle est obligatoire pour les étapes du parcours), puis lancez la simulation. Les résultats sont enregistrés seulement si tous les réglages de l’étape correspondent."),
  p(class="hint",paste0("Le parcours utilise ",format(as.numeric(g$base[[intersect(names(g$base),c("B","B_A","B_B","B_C","B_D","B_E","B_F","B_G","B_H","B_boot","B_over"))[1]]]),big.mark=" ",scientific=FALSE),
   " répétitions par configuration. Une répétition est une étude (ou une famille de tests ou d’études), pas un participant.")),
  div(class="ped-steps",lapply(1:3,function(i){
   e<-g$etapes[[i]]
   div(class=paste("ped-step",if(done[i])"ped-done"else ""),
    div(class="ped-step-title",span(class="ped-step-index",paste0(i,".")),strong(e$titre)),
    p(e$consigne),
    actionButton(paste0("ped_apply",i),if(done[i])"Rejouer les paramètres"else "Appliquer les paramètres",class="ped-light"),
    span(class="ped-state",if(done[i])"Résultat enregistré"else "À simuler"))
  })),
  p(class="hint","Une étape appliquée ne déclenche aucun calcul. Vous pouvez modifier librement les paramètres ; les essais hors parcours ne remplacent pas les résultats enregistrés."),
  if(any(done))actionButton("ped_clear","Effacer les résultats de ce parcours",class="ped-clear"))
}
ped_comparison_ui<-function(id,hist){
 if(!length(hist))return(NULL)
 g<-PED[[id]];cols<-PED_METRIQUES[[id]]
 first<-hist[[1L]];methods<-as.character(first$table$methode)
 # Les méthodes restent visibles ; les colonnes correspondent à de vraies simulations de la session.
 div(class="panel ped-compare",h2("Comparer vos trois simulations"),
  p(class="hint","Les cellules contiennent vos résultats, et non ceux des simulations de référence. Une étape rejouée remplace seulement son résultat antérieur. « — » signifie étape non réalisée."),
  div(class="table-wrap",tags$table(class="result-table ped-table",
   tags$thead(tags$tr(tags$th("Méthode / indicateur"),
    lapply(1:3,function(i){
     s<-hist[[as.character(i)]]
     tags$th(paste0(i,". ",g$etapes[[i]]$titre),if(!is.null(s))tags$small(paste("B =",s$B,"· graine",s$seed)),
      if(!is.null(s)&&nzchar(s$prediction))tags$small(class="ped-pred-small",paste("Votre prédiction :",s$prediction)))
    }))),
   tags$tbody(lapply(methods,function(m){
    tagList(tags$tr(class="ped-method",tags$th(colspan=4,m)),
     lapply(names(cols),function(k)tags$tr(tags$th(unname(cols[k])),
       lapply(1:3,function(i){
        s<-hist[[as.character(i)]]
        tags$td(if(is.null(s))"—"else ped_fmt(s$table[[k]][match(m,s$table$methode)],k))
       }))))
   })))),
  p(class="hint",g$lecture),
  p(class="hint ped-persistence","Les comparaisons sont conservées dans cette session uniquement. Téléchargez-les avant de fermer le navigateur."),
  div(class="ped-download-row",downloadButton("ped_download","Télécharger mes comparaisons (CSV)",class="ped-comparison-download")))
}
ped_comparison_export<-function(id,hist){
 if(!length(hist))return(NULL)
 do.call(rbind,lapply(sort(names(hist)),function(j){
  x<-hist[[j]];i<-as.integer(j);cfg<-ped_preset(id,i)
  meta<-data.frame(experience=id,etape=i,configuration=PED[[id]]$etapes[[i]]$titre,
   repetitions=x$B,graine=x$seed,stringsAsFactors=FALSE)
  for(k in names(cfg))meta[[k]]<-cfg[[k]]
  cbind(meta[rep(1,nrow(x$table)),,drop=FALSE],x$table)
 }))
}
ped_questions_ui<-function(id){
 g<-PED[[id]]
 div(class="panel ped-quiz",h2("Vérifier votre compréhension"),
  p("Confrontez vos réponses à ce que vous avez observé. Il n’est pas nécessaire de mémoriser des pourcentages exacts."),
  lapply(seq_along(g$questions),function(i){
   q<-g$questions[[i]]
   selectInput(paste0("ped_q",i,"_",id),paste0(i,". ",q$question),
    choices=c("Choisir une réponse"="",setNames(as.character(seq_along(q$choix)),q$choix)),selected="",width="100%")
  }),actionButton("ped_check","Voir les réponses commentées",class="ped-light"))
}
ped_feedback<-function(id,answers){
 g<-PED[[id]];stopifnot(length(answers)==length(g$questions))
 lapply(seq_along(g$questions),function(i){
  q<-g$questions[[i]];a<-answers[[i]];ok<-as.character(q$correct)==as.character(a)
  div(class=paste("ped-answer",if(ok)"ped-correct"else "ped-review"),h4(paste0(i,". ",q$question)),
   p(strong(if(ok)"Réponse juste. "else "À revoir. "),q$choix[q$correct]),p(q$explication))
 })
}
# Raccordement Shiny : tous les réglages sont des contrôles existants.
pedagogie_server<-function(input,output,session,dernier){
 hist<-reactiveVal(list())
 details_open<-reactiveVal(FALSE)
 mode_guide<-function()identical(input$ped_mode,"guide")
 # Les graphiques sont repliés par défaut en mode guidé et ouverts en mode libre.
 output$ped_details_visible<-renderText(if(details_open())"oui"else "non")
 outputOptions(output,"ped_details_visible",suspendWhenHidden=FALSE)
 output$ped_has_result<-renderText({a<-dernier();if(!is.null(a)&&identical(a$plan$id,input$experiment))"oui"else "non"})
 outputOptions(output,"ped_has_result",suspendWhenHidden=FALSE)
 observeEvent(list(input$experiment,input$ped_mode),{
  details_open(identical(input$ped_mode,"libre"))
 },ignoreInit=FALSE)
 observeEvent(input$ped_show_details,{
  req(dernier(),dernier()$plan$id==input$experiment)
  details_open(TRUE)
 },ignoreInit=TRUE)
 observeEvent(input$ped_hide_details,{
  details_open(FALSE)
 },ignoreInit=TRUE)
 observeEvent(input$ped_hide_top,{
  details_open(FALSE)
 },ignoreInit=TRUE)
 observeEvent(input$ped_hide_bottom,{
  details_open(FALSE)
 },ignoreInit=TRUE)
 id_actuel<-function(){req(input$experiment%in%PED_IDS);input$experiment}
 h_id<-function(id){h<-hist()[[id]];if(is.null(h))list()else h}
 output$ped_guide<-renderUI({req(mode_guide());id<-id_actuel();ped_guide_ui(id,h_id(id))})
 appliquer_preset<-function(id,ii){
  cfg<-ped_preset(id,ii)
  for(k in names(cfg)){
   if(k=="n_power")updateNumericInput(session,k,value=cfg[[k]])else
    updateSelectInput(session,k,selected=as.character(cfg[[k]]))
  }
  updateSelectInput(session,PED_PRED[[id]],selected="")
 }
 for(i in 1:3)local({
  ii<-i
  observeEvent(input[[paste0("ped_apply",ii)]],{
   req(mode_guide());id<-id_actuel();appliquer_preset(id,ii)
   showNotification(paste0("Configuration ",ii," appliquée. Faites votre prédiction, puis lancez la simulation."),type="message",duration=5)
  },ignoreInit=TRUE)
 })
 # En parcours guidé, une expérience sans résultat enregistré démarre à l'étape 1,
 # pour que les réglages affichés correspondent au parcours (et non aux réglages libres).
 observeEvent(list(input$experiment,input$ped_mode),{
  req(mode_guide(),input$experiment%in%PED_IDS);id<-input$experiment
  if(!length(h_id(id))&&!identical(ped_match(id,input),1L))appliquer_preset(id,1L)
 },ignoreInit=FALSE)
 observeEvent(input$ped_help,{
  id<-id_actuel();g<-PED[[id]]
  showModal(modalDialog(title=paste("Notions utiles —",id),
   h4("Pour cette expérience"),tags$ul(lapply(g$notions,tags$li)),
   h4("Comment lire le laboratoire"),
   lapply(names(ped_glossaire),function(k)tags$details(class="ped-definition",tags$summary(k),p(ped_glossaire[[k]]))),
   footer=modalButton("Fermer"),easyClose=TRUE,size="l"))
 },ignoreInit=TRUE)
 # En mode libre le même bouton d'aide reste accessible.
 observeEvent(input$ped_help_free,{
  id<-id_actuel();g<-PED[[id]]
  showModal(modalDialog(title=paste("Notions utiles —",id),
   tags$ul(lapply(g$notions,tags$li)),h4("Comment lire le laboratoire"),
   lapply(names(ped_glossaire),function(k)tags$details(class="ped-definition",tags$summary(k),p(ped_glossaire[[k]]))),
   footer=modalButton("Fermer"),easyClose=TRUE,size="l"))
 },ignoreInit=TRUE)
 observeEvent(dernier(),{
  a<-dernier();req(a,mode_guide());id<-a$plan$id
  # On n'attribue jamais un résultat d'une autre expérience, ni un essai hors parcours.
  req(identical(id,input$experiment))
  i<-ped_match(id,input)
  if(length(i)==1L){
   h<-hist();if(is.null(h[[id]]))h[[id]]<-list()
   h[[id]][[as.character(i)]]<-ped_snapshot(a);hist(h)
  }
 },ignoreInit=TRUE)
 observeEvent(input$ped_clear,{
  req(mode_guide());id<-id_actuel();h<-hist();h[[id]]<-NULL;hist(h)
 },ignoreInit=TRUE)
 output$ped_compare<-renderUI({req(mode_guide());id<-id_actuel();ped_comparison_ui(id,h_id(id))})
 output$ped_download<-downloadHandler(
  filename=function(){id<-id_actuel();paste0("SimulationLab_",id,"_parcours.csv")},
  content=function(file){req(mode_guide());id<-id_actuel();x<-ped_comparison_export(id,h_id(id));req(x);write.csv(x,file,row.names=FALSE,na="",fileEncoding="UTF-8")})
 output$ped_read<-renderUI({
  a<-dernier();req(a,a$plan$id==input$experiment)
  div(class="panel ped-reading",div(class="ped-head",h2("Lire votre résultat"),span(class="hint",paste("B =",a$B))),
   if(nzchar(ped_pred_lib(a$prediction)))p(class="ped-prediction",strong("Votre prédiction : "),paste0(ped_pred_lib(a$prediction),". Confrontez-la au résultat ci-dessous.")),
   p(class="ped-observation",fr_tags(ped_observation(a))),
   p(class="hint ped-marge","Entre parenthèses (±) : marge d’erreur Monte-Carlo à 95 %. Un écart plus petit que cette marge, par exemple entre deux méthodes ou par rapport à une valeur cible, peut s’expliquer par le seul hasard de la simulation."),
   # Le repère est rédigé pour les configurations du parcours : il n’est affiché que pour elles.
   if(length(a$etape)==1L)p(strong(paste0("Repère du parcours (étape ",a$etape,") : ")),PED[[a$plan$id]]$lecture),
   div(class="ped-detail-controls",
    conditionalPanel("output.ped_details_visible !== 'oui'",
      actionButton("ped_show_details","Afficher les graphiques et tableaux détaillés",class="ped-light",
        onclick="SimulationLabNav.go(true);",`aria-controls`="ped-resultats-detail",`aria-expanded`="false")),
    conditionalPanel("output.ped_details_visible === 'oui'",
      actionButton("ped_hide_details","Masquer les graphiques et tableaux détaillés",class="ped-light",
        onclick="SimulationLabNav.go(false);",`aria-controls`="ped-resultats-detail",`aria-expanded`="true"))))
 })
 output$ped_questions<-renderUI({req(mode_guide());ped_questions_ui(id_actuel())})
 observeEvent(input$ped_check,{
  req(mode_guide());id<-id_actuel();g<-PED[[id]]
  v<-lapply(seq_along(g$questions),function(i)input[[paste0("ped_q",i,"_",id)]])
  if(!all(vapply(v,function(x)length(x)==1L&&x%in%c("1","2","3"),logical(1)))){
   showNotification("Choisissez une réponse pour chacune des deux questions.",type="warning",duration=4);return(invisible(NULL))
  }
  showModal(modalDialog(title=paste("Réponses commentées —",id),ped_feedback(id,v),
   footer=modalButton("Fermer"),easyClose=TRUE,size="l"))
 },ignoreInit=TRUE)
 # Interface de test : l'état est uniquement celui de la session.
 list(hist=hist,details_open=details_open)
}
