# SimulationLab interactif — version 6.1.0 (pédagogie)
library(shiny)
# Affichage en français : les valeurs numériques des listes de choix gardent le point
# (valeurs internes), mais leurs étiquettes affichent la virgule décimale.
virgule_txt <- function(x) gsub("(\\d)\\.(\\d)", "\\1,\\2", sub("^(-?)\\.(\\d)", "\\10,\\2", x))
virgule_choix <- function(choices) {
  if (is.list(choices) || is.null(choices) || !is.atomic(choices)) return(choices)
  v <- as.character(choices); nm <- names(choices)
  num <- grepl("^-?[0-9]*\\.?[0-9]+$", v)
  if (is.null(nm)) { if (!any(num)) return(choices); nm <- v }
  nm <- ifelse(grepl("^-?[0-9]*\\.?[0-9]+$", nm), virgule_txt(nm), nm)
  setNames(v, nm)
}
selectInput <- function(inputId, label, choices, ...) shiny::selectInput(inputId, label, virgule_choix(choices), ...)
# Les graphiques affichent la virgule décimale (axes et étiquettes), sans toucher aux autres sorties.
renderPlot <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  shiny::renderPlot(bquote({ .op <- options(OutDec = ","); on.exit(options(.op), add = TRUE); .(expr) }),
                    ..., env = env, quoted = TRUE)
}
# Remplace le point décimal par la virgule dans les textes affichés (jamais dans les attributs).
fr_tags <- function(x) {
  if (inherits(x, "html") || inherits(x, "html_dependency")) return(x)
  if (is.character(x)) return(virgule_txt(x))
  if (inherits(x, "shiny.tag")) { x$children <- lapply(x$children, fr_tags); return(x) }
  if (is.list(x) && !inherits(x, "shiny.tag.function")) { a <- attributes(x); x <- lapply(x, fr_tags); attributes(x) <- a; return(x) }
  x
}
source("R/moteur.R", local=TRUE, encoding="UTF-8")
REFS <- lire_references()
source("R/references_production.R",local=TRUE,encoding="UTF-8")
PRODUCTION <- lire_production()
source("R/interface_mc04.R",local=TRUE,encoding="UTF-8")
source("R/interface_mc05.R",local=TRUE,encoding="UTF-8")
source("R/interface_mc06.R",local=TRUE,encoding="UTF-8")
source("R/interface_mc07.R",local=TRUE,encoding="UTF-8")
source("R/interface_mc08.R",local=TRUE,encoding="UTF-8")
source("R/interface_mc09.R",local=TRUE,encoding="UTF-8")
source("R/interface_mc10.R",local=TRUE,encoding="UTF-8")
source("R/bloc_a.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_a.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_a.R",local=TRUE,encoding="UTF-8")
REF_A <- lire_refs_a()
source("R/bloc_b.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_b.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_b.R",local=TRUE,encoding="UTF-8")
REF_B <- lire_refs_b()
source("R/bloc_c.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_c.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_c.R",local=TRUE,encoding="UTF-8")
REF_C <- lire_refs_c()
source("R/bloc_d.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_d.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_d.R",local=TRUE,encoding="UTF-8")
REF_D <- lire_refs_d()
source("R/bloc_e.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_e.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_e.R",local=TRUE,encoding="UTF-8")
REF_E <- lire_refs_e()
source("R/bloc_f.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_f.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_f.R",local=TRUE,encoding="UTF-8")
REF_F <- lire_refs_f()
source("R/bloc_g.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_g.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_g.R",local=TRUE,encoding="UTF-8")
REF_G <- lire_refs_g()
source("R/bloc_h.R",local=TRUE,encoding="UTF-8")
source("R/references_bloc_h.R",local=TRUE,encoding="UTF-8")
source("R/interface_bloc_h.R",local=TRUE,encoding="UTF-8")
REF_H <- lire_refs_h()
source("R/pedagogie.R",local=TRUE,encoding="UTF-8")
source("R/graphiques.R",local=TRUE,encoding="UTF-8")
pct <- function(x,digits=2) ifelse(is.na(x),"Non définie",paste0(formatC(x*100,format="f",digits=digits,decimal.mark=",")," %"))
pp <- function(x) ifelse(is.na(x),"—",paste0(formatC(x*100,format="f",digits=2,decimal.mark=",")," pt"))
choix_sc <- setNames(names(DES_SCENARIOS),paste0(names(DES_SCENARIOS)," — ",DES_SCENARIOS))

# Sélection à l'ouverture : aucun effet sur les paramètres ou les calculs.
experience_url <- function(query=NULL) {
  if (!is.character(query) || length(query)!=1L || is.na(query) || !nzchar(query)) return("MC01")
  args <- tryCatch(suppressWarnings(shiny::parseQueryString(query)),error=function(e) list())
  if (sum(names(args)=="experience")!=1L) return("MC01")
  id <- args[["experience"]]
  autorises <- c(names(NOMS),names(NOMS_A),names(NOMS_B),names(NOMS_C),names(NOMS_D),names(NOMS_E),names(NOMS_F),names(NOMS_G),names(NOMS_H))
  if (is.character(id) && length(id)==1L && !is.na(id) && id %in% autorises) id else "MC01"
}
construire_ui <- function(experience_initiale="MC01") fluidPage(
  title="SimulationLab — DCStats",
  tags$head(tags$meta(name="viewport",content="width=device-width, initial-scale=1"),tags$link(rel="stylesheet",href="style-3.0.2.css"),tags$script(src="pedagogie-3.0.2.js",defer="defer")),
  tags$header(
  class = "topbar",
  div(
    class = "topbar-inner",
    div(
      class = "brand",
      tags$span("SimulationLab"),
      tags$small("DCStats")
    ),
    div(
      class = "topbar-links",
      style = "display:flex;gap:22px;align-items:center;flex-wrap:wrap",
      tags$a(
        href = "https://dcstats.org/SimulationLab/",
        target = "_blank",
        rel = "noopener",
        class = "topbar-guide",
        "Guide de l’étudiant ↗"
      ),
      tags$a(
        href = "https://dcstats.org/SimulationLab/catalogue.html",
        target = "_blank",
        rel = "noopener",
        "Collection de référence ↗"
      )
    )
  )
),
  div(class="sl-shell",
    div(class="intro",h1("Expérimenter pour comprendre"),
        p("Suivez un parcours guidé pour comprendre un phénomène statistique, ou choisissez librement vos paramètres. Prédisez, simulez, comparez et interprétez.")),
    div(class="sl-layout",
      tags$aside(class="panel controls",
        h2("Votre expérience"),
        selectInput("experiment","Choisir une expérience",choices=list("Série I — propriétés des méthodes"=setNames(names(NOMS),paste(names(NOMS),NOMS,sep=" — ")), "Série II — les données et leurs pièges"=setNames(names(NOMS_A),paste(names(NOMS_A),NOMS_A,sep=" — ")), "Série II — modèles et conclusions"=setNames(names(NOMS_B),paste(names(NOMS_B),NOMS_B,sep=" — ")), "Série III — modèles à l’épreuve"=setNames(names(NOMS_C),paste(names(NOMS_C),NOMS_C,sep=" — ")), "Série III — décisions et cibles"=setNames(names(NOMS_D),paste(names(NOMS_D),NOMS_D,sep=" — ")), "Série IV — psychométrie et analyse multivariée"=setNames(names(NOMS_E),paste(names(NOMS_E),NOMS_E,sep=" — ")), "Série V — plans, synthèses et inférence"=setNames(names(NOMS_F),paste(names(NOMS_F),NOMS_F,sep=" — ")), "Série VI — modèles complexes et généralisation"=setNames(names(NOMS_G),paste(names(NOMS_G),NOMS_G,sep=" — ")), "Série VII — pièges avancés"=setNames(names(NOMS_H),paste(names(NOMS_H),NOMS_H,sep=" — "))),selected=experience_initiale,width="100%"),
        radioButtons("ped_mode","Mode d’exploration",choices=c("Parcours guidé"="guide","Exploration libre"="libre"),selected="guide",width="100%"),
        conditionalPanel("input.ped_mode === 'libre'",actionButton("ped_help_free","Notions et aide",class="ped-light")),
        conditionalPanel("input.experiment === 'MC01' || input.experiment === 'MC02'",
          selectInput("scenario","Configuration des deux groupes",choix_sc,selected="S5",width="100%"),
          conditionalPanel("input.experiment === 'MC02'",
            selectInput("distribution","Distribution des observations",DISTRIBUTIONS,selected="Lognormale",width="100%"),
            selectInput("nbase","Effectif du groupe 1",c("10"="10","30"="30","100"="100"),selected="10",width="100%")),
          selectInput("delta","Différence réelle des moyennes",c("Aucune — H₀ vraie"="0","0,5 unité — H₁ vraie"="0.5"),selected="0",width="100%"),
          uiOutput("description_t"),
          div(class="prediction",selectInput("prediction_t","Avant de simuler, votre prédiction :",c("Je préfère observer"="","Student rejettera plus souvent"="Student","Welch rejettera plus souvent"="Welch","Les taux seront proches"="Proches"),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC03'",
          selectInput("m","Nombre de tests dans une famille",c(5,10,20,50,100),selected=20,width="100%"),
          selectInput("rho","Corrélation entre les statistiques Z",c("0 — indépendance"="0","0,5"="0.5","0,9"="0.9"),selected="0",width="100%"),
          selectInput("regime","Situation réelle",c("Aucun effet réel (H₀ globale)"="global","20 % d'effets réels"="mixte"),selected="global",width="100%"),
          uiOutput("description_m"),
          div(class="prediction",selectInput("prediction_m","Sans correction, le risque d'au moins un faux positif sera :",c("Je préfère observer"="","Au plus 5 %"="≤ 5 %","Entre 5 % et 50 %"="5–50 %","Supérieur à 50 %"="> 50 %"),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC04'",
          selectInput("distribution_ic","Distribution des observations",DISTRIBUTIONS,selected="Normale",width="100%"),
          selectInput("n_ic","Effectif de chaque échantillon",EFFECTIFS_IC,selected=10,width="100%"),
          selectInput("niveau_ic","Niveau de confiance annoncé",c("90 %"="0.9","95 %"="0.95","99 %"="0.99"),selected="0.95",width="100%"),
          div(class="mini-plan",tags$strong("Population simulée"),p("Moyenne vraie : 0 ; écart-type vrai : 1. Chaque méthode utilise le même échantillon.")),
          div(class="prediction",selectInput("prediction_ic","Avant de simuler : la couverture de la méthode t sera…",choices=setNames(PREDICTIONS_IC,c("Je préfère observer",PREDICTIONS_IC[-1])),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC05'",
          selectInput("distribution_boot","Distribution des observations",DISTRIBUTIONS,selected="Lognormale",width="100%"),
          selectInput("n_boot","Effectif de chaque échantillon",EFFECTIFS_IC,selected=10,width="100%"),
          selectInput("R_boot","Rééchantillonnages bootstrap par échantillon",R_CHOIX_BOOT,selected=499,width="100%"),
          selectInput("B_boot","Nombre d’échantillons initiaux",NB_CHOIX_BOOT,selected=300,width="100%"),
          div(class="mini-plan",tags$strong("Population simulée"),p("Moyenne vraie : 0 ; écart-type vrai : 1. Confiance nominale : 95 %. Les méthodes bootstrap partagent les mêmes tirages.")),
          div(class="prediction",selectInput("prediction_boot","Prédiction : la couverture percentile sera…",choices=setNames(PREDICTIONS_BOOT,c("Je préfère observer","Meilleure que t","Comparable à t","Moins bonne que t")),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC06'",
          selectInput("d_power","Effet vrai (d de Cohen)",c("0 — aucun effet"="0","0,2"="0.2","0,5"="0.5","0,8"="0.8"),selected="0.5",width="100%"),
          numericInput("n_power","Effectif par groupe",value=30,min=2,max=1000,step=1,width="100%"),
          selectInput("alpha_power","Seuil de significativité",c("1 %"="0.01","5 %"="0.05","10 %"="0.1"),selected="0.05",width="100%"),
          selectInput("cible_power","Puissance recherchée",c("80 %"="0.8","90 %"="0.9"),selected="0.8",width="100%"),
          div(class="mini-plan",tags$strong("Modèle"),p("Deux groupes indépendants de même taille, observations normales, écart-type commun égal à 1. Test t bilatéral de Student.")),
          div(class="prediction",selectInput("prediction_power","Votre prédiction du taux de rejet :",choices=setNames(PREDICTIONS_POWER,c("Je préfère observer",PREDICTIONS_POWER[-1])),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC07'",
          selectInput("d_stop","Effet vrai (d de Cohen)",c("0 — aucun effet"="0","0,2"="0.2","0,5"="0.5","0,8"="0.8"),selected="0",width="100%"),
          selectInput("nmax_stop","Effectif maximal par groupe",NMAX_STOP,selected=100,width="100%"),
          selectInput("K_stop","Nombre d’analyses possibles (régulièrement espacées)",K_STOP,selected=5,width="100%"),
          uiOutput("description_stop"),
          div(class="prediction",selectInput("prediction_stop","Le taux de rejet de l’arrêt naïf sera…",choices=setNames(PREDICTIONS_STOP,c("Je préfère observer",PREDICTIONS_STOP[-1])),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC08'",
          selectInput("n_conf","Effectif de chaque étude",N_CONF,selected=100,width="100%"),
          selectInput("a_conf","Lien de Z avec X (a)",c("0 — aucun lien"="0","0,4"="0.4","0,8"="0.8"),selected="0.8",width="100%"),
          selectInput("beta_conf","Effet direct de X sur Y (β)",c("−0,3"="-0.3","0 — aucun effet direct"="0","0,3"="0.3"),selected="0",width="100%"),
          selectInput("gamma_conf","Effet direct de Z sur Y (γ)",c("0 — aucun effet"="0","0,6"="0.6"),selected="0.6",width="100%"),
          div(class="mini-plan",tags$strong("Modèle"),p("Z peut être une cause commune de X et Y. Variables normales, de variance 1, effet direct vrai connu par construction.")),
          div(class="prediction",selectInput("prediction_conf","Après ajustement, comparée à la pente brute, la pente de X sera…",choices=setNames(PREDICTIONS_CONF,c("Je préfère observer",PREDICTIONS_CONF[-1])),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC09'",
          selectInput("n_fid","Effectif de chaque étude",N_FID,selected=100,width="100%"),
          selectInput("rho_fid","Corrélation latente vraie",c("0"="0","0,3"="0.3","0,6"="0.6","0,9"="0.9"),selected="0.6",width="100%"),
          selectInput("Rx_fid","Fidélité de X (variance de score vrai / variance totale)",c("0,4"="0.4","0,7"="0.7","1 — parfaite"="1"),selected="0.4",width="100%"),
          selectInput("Ry_fid","Fidélité de Y",c("0,4"="0.4","0,7"="0.7","1 — parfaite"="1"),selected="0.7",width="100%"),
          div(class="mini-plan",tags$strong("Modèle"),p("Deux scores latents normaux et des erreurs indépendantes. Les fidélités choisies sont connues exactement.")),
          div(class="prediction",selectInput("prediction_fid","Comparée à la corrélation latente, la corrélation observée sera…",choices=setNames(PREDICTIONS_FID,c("Je préfère observer",PREDICTIONS_FID[-1])),width="100%"))
        ),
        conditionalPanel("input.experiment === 'MC10'",
          selectInput("n_over","Effectif d’entraînement",N_OVER,selected=50,width="100%"),
          selectInput("p_over","Prédicteurs dans le modèle complet",P_OVER,selected=30,width="100%"),
          selectInput("signal_over","R² réel de la population",c("0 — aucun signal"="0","0,3"="0.3","0,6"="0.6"),selected="0.3",width="100%"),
          selectInput("B_over","Nombre de répétitions",NB_CHOIX_OVER,selected=100,width="100%"),
          div(class="mini-plan",tags$strong("Plan"),p("Trois prédicteurs peuvent porter le signal ; les prédicteurs supplémentaires ne portent que du bruit. Validation croisée à 5 plis, test indépendant de 200 observations.")),
          div(class="prediction",selectInput("prediction_over","Comparé au modèle à 3 prédicteurs, le modèle complet sera…",choices=setNames(PREDICTIONS_OVER,c("Je préfère observer",PREDICTIONS_OVER[-1])),width="100%"))
        ),
        a_controls(),
        b_controls(),
        c_controls(),
        d_controls(),
        e_controls(),
        f_controls(),
        g_controls(),
        h_controls(),
        conditionalPanel("input.experiment !== 'MC05' && input.experiment !== 'MC10' && ['MC11','MC12','MC13','MC14','MC15','MC16','MC17','MC18','MC19','MC20','MC21','MC22','MC23','MC24','MC25','MC26','MC27','MC28','MC29','MC30','MC31','MC32','MC33','MC34','MC35','MC36','MC37','MC38','MC39','MC40','MC41','MC42','MC43','MC44','MC45','MC46','MC47','MC48','MC49','MC50'].indexOf(input.experiment) === -1",
          selectInput("B","Nombre de répétitions",choices=c("200 — aperçu rapide"="200","1 000 — exploration"="1000","2 000 — standard"="2000","5 000 — plus précis"="5000"),selected="2000",width="100%")),
        tags$details(class="advanced",tags$summary("Options de reproduction"),
          textInput("seed","Graine (facultative)","",placeholder="Automatique",width="100%"),
          p(class="hint","Laissez vide pour une nouvelle simulation. Utilisez la graine d'un résultat antérieur pour rejouer exactement la même expérience dans le même environnement.")),
        actionButton("run","Lancer la simulation",class="run-btn",width="100%"),
        p(class="hint","Les calculs s’effectuent sur le serveur. Aucun logiciel statistique n’est requis sur votre ordinateur.")
      ),
      tags$section(class="workspace",
        div(class="panel question",uiOutput("question")),
        uiOutput("ped_guide"),
        uiOutput("status"),
        uiOutput("ped_read"),
        div(style="display:none",textOutput("ped_details_visible"),textOutput("ped_has_result")),
        conditionalPanel("output.ped_details_visible === 'oui'",
          div(id="ped-resultats-detail",
            conditionalPanel("output.ped_has_result === 'oui'",
              div(class="ped-detail-nav",
                actionButton("ped_hide_top","Replier et revenir à la synthèse",class="ped-light",
                  onclick="SimulationLabNav.go(false);",`aria-controls`="ped-resultats-detail"))),
            uiOutput("results"),
            uiOutput("reference_production"),
            conditionalPanel("output.ped_has_result === 'oui'",
              div(class="ped-detail-nav ped-detail-nav-bottom",
                actionButton("ped_hide_bottom","Replier et revenir à la synthèse",class="ped-light",
                  onclick="SimulationLabNav.go(false);",`aria-controls`="ped-resultats-detail"))))),
        uiOutput("ped_compare"),
        uiOutput("ped_questions")
      )
    ),
    tags$footer(class="sl-footer","Daniel Coulombe · DCStats · SimulationLab interactif",tags$a(href="https://dcstats.org/StatsThink/",target="_blank",rel="noopener","Apprendre à penser statistiquement ↗"))
  )
)
# UI historique conservée pour les scripts de validation existants.
ui <- construire_ui()
# L'application rend la bonne sélection dès la première réponse HTML.
ui_requete <- function(request) construire_ui(experience_url(request$QUERY_STRING))
server <- function(input,output,session){
  dernier<-reactiveVal(NULL);message_erreur<-reactiveVal(NULL)
  ped<-pedagogie_server(input,output,session,dernier)
  plan_actuel<-reactive({
    req(input$experiment)
    if(input$experiment%in%IDS_H){
      plan_h_input(input)
    } else if(input$experiment%in%IDS_G){
      plan_g_input(input)
    } else if(input$experiment%in%IDS_F){
      plan_f_input(input)
    } else if(input$experiment%in%IDS_E){
      plan_e_input(input)
    } else if(input$experiment%in%IDS_D){
      plan_d_input(input)
    } else if(input$experiment%in%IDS_C){
      plan_c_input(input)
    } else if(input$experiment%in%IDS_B){
      plan_b_input(input)
    } else if(input$experiment%in%IDS_A){
      plan_a_input(input)
    } else if(input$experiment=="MC10"){
      req(input$n_over,input$p_over,input$signal_over);plan_over(as.numeric(input$n_over),as.numeric(input$p_over),as.numeric(input$signal_over))
    } else if(input$experiment=="MC09"){
      req(input$n_fid,input$rho_fid,input$Rx_fid,input$Ry_fid);plan_fid(as.numeric(input$n_fid),as.numeric(input$rho_fid),as.numeric(input$Rx_fid),as.numeric(input$Ry_fid))
    } else if(input$experiment=="MC08"){
      req(input$n_conf,input$a_conf,input$beta_conf,input$gamma_conf);plan_conf(as.numeric(input$n_conf),as.numeric(input$a_conf),as.numeric(input$beta_conf),as.numeric(input$gamma_conf))
    } else if(input$experiment=="MC07"){
      req(input$nmax_stop,input$K_stop,input$d_stop);plan_stop(as.numeric(input$nmax_stop),as.numeric(input$K_stop),as.numeric(input$d_stop))
    } else if(input$experiment=="MC06"){
      req(input$n_power,input$d_power,input$alpha_power,input$cible_power);plan_power(as.numeric(input$n_power),as.numeric(input$d_power),as.numeric(input$alpha_power),as.numeric(input$cible_power))
    } else if(input$experiment=="MC05"){
      req(input$distribution_boot,input$n_boot,input$R_boot);plan_boot(input$distribution_boot,as.integer(input$n_boot),as.integer(input$R_boot))
    } else if(input$experiment=="MC04"){
      req(input$distribution_ic,input$n_ic,input$niveau_ic);plan_ic(input$distribution_ic,as.integer(input$n_ic),as.numeric(input$niveau_ic))
    } else if(input$experiment=="MC03"){
      req(input$m,input$rho,input$regime);choix(input$regime,c("global","mixte"),"situation");plan_m(as.integer(input$m),as.numeric(input$rho),input$regime=="mixte")
    } else {
      req(input$scenario,input$delta)
      if(input$experiment=="MC02")req(input$distribution,input$nbase)
      plan_t(input$experiment,input$scenario,if(input$experiment=="MC02")input$distribution else "Normale",
             if(input$experiment=="MC02")as.integer(input$nbase) else 30L,as.numeric(input$delta))
    }
  })
  B_actuel<-reactive({req(input$experiment);as.integer(if(input$experiment%in%IDS_H)input$B_H else if(input$experiment%in%IDS_G)input$B_G else if(input$experiment%in%IDS_F)input$B_F else if(input$experiment%in%IDS_E)input$B_E else if(input$experiment%in%IDS_D)input$B_D else if(input$experiment%in%IDS_C)input$B_C else if(input$experiment%in%IDS_B)input$B_B else if(input$experiment%in%IDS_A)input$B_A else if(input$experiment=="MC10")input$B_over else if(input$experiment=="MC05")input$B_boot else input$B)})
  output$description_t<-renderUI({
    req(input$experiment %in% c("MC01","MC02"));p<-plan_actuel()
    div(class="mini-plan",tags$strong("Les populations simulées"),
        p(paste0("Groupe 1 : n = ",p$n1,", écart-type = ",p$sigma1,".")),
        p(paste0("Groupe 2 : n = ",p$n2,", écart-type = ",p$sigma2,".")))
  })
  output$description_m<-renderUI({
    req(input$experiment=="MC03");p<-plan_actuel()
    div(class="mini-plan",tags$strong("Dans chaque famille"),p(paste(p$m0,"hypothèses nulles vraies et",p$m1,"effets réels.")))
  })
  output$description_stop<-renderUI({
    req(input$experiment=="MC07");p<-plan_actuel()
    div(class="mini-plan",tags$strong("Plan de collecte"),
      p(paste0("Effectifs par groupe lors des analyses : ",paste(seq_len(p$K)*p$n_bloc,collapse=", "),". Total maximal : ",p$n_total_max," participants.")),
      p("Deux groupes normaux indépendants, de variance égale. Seuil global : 5 %. Arrêt au premier rejet selon la règle choisie, ou à l’effectif maximal."))
  })
  output$question<-renderUI({
    req(input$experiment)
    if(input$experiment%in%IDS_H){q<-QUESTIONS_H[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    if(input$experiment%in%IDS_G){q<-QUESTIONS_G[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    if(input$experiment%in%IDS_F){q<-QUESTIONS_F[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    if(input$experiment%in%IDS_E){q<-QUESTIONS_E[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    if(input$experiment%in%IDS_D){q<-QUESTIONS_D[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    if(input$experiment%in%IDS_C){q<-QUESTIONS_C[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    if(input$experiment%in%IDS_B){q<-QUESTIONS_B[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    if(input$experiment%in%IDS_A){q<-QUESTIONS_A[[input$experiment]];return(div(h2(q$t),p(q$p)))}
    q<-switch(input$experiment,
      "MC01"=list(t="L'inégalité des variances change-t-elle les conclusions ?",p="Comparez Student et Welch sur les mêmes échantillons. Commencez lorsque les moyennes sont égales : un taux de rejet proche de 5 % est alors attendu pour un test bien calibré."),
      "MC02"=list(t="Les tests t résistent-ils à une distribution asymétrique ?",p="Modifiez la distribution, puis augmentez l'effectif. Comparez les rejets de Student et de Welch sans confondre le niveau réel du test et sa capacité à détecter un effet."),
      "MC03"=list(t="Combien de résultats significatifs peuvent être faux ?",p="Comparez quatre méthodes de correction. Augmentez le nombre de tests, changez leur corrélation, puis introduisez des effets réels."),
      "MC04"=list(t="Un intervalle de confiance à 95 % couvre-t-il la vraie moyenne 95 % du temps ?",p="Construisez des intervalles sur des échantillons répétés. Comparez la couverture et la largeur des méthodes t et z, puis observez les intervalles qui manquent la vraie valeur."),
      "MC05"=list(t="Le bootstrap est-il une solution à la non-normalité ?",p="Comparez les intervalles classiques et bootstrap en estimant la couverture de la même moyenne. Explorez le rééchantillonnage et l’effet de l’effectif initial."),
      "MC06"=list(t="Combien de participants faut-il pour détecter un effet ?",p="Faites varier l’effet réel, le seuil de significativité et l’effectif. Comparez la puissance simulée à la puissance exacte, puis planifiez une étude visant 80 % ou 90 % de puissance."),
      "MC07"=list(t="Que se passe-t-il si on arrête la collecte dès que p < 0,05 ?",p="Comparez trois règles d’analyse des mêmes données cumulées. Commencez avec un effet nul pour mesurer le risque de faux positif, puis introduisez un effet réel."),
      "MC08"=list(t="Une corrélation indique-t-elle un effet direct ?",p="Modifiez l’effet d’une variable commune Z sur X et Y. Comparez une analyse brute et une analyse qui contrôle Z. L’effet direct vrai est connu dans cette simulation."),
      "MC09"=list(t="Une faible fidélité réduit-elle la corrélation observée ?",p="Faites varier la qualité des mesures et l’effectif. Comparez les scores vrais, les scores observés et la correction pour atténuation. Découvrez le compromis entre biais et variabilité."),
      "MC10"=list(t="Plus de prédicteurs, est-ce toujours mieux ?",p="Comparez l’erreur d’entraînement à l’erreur de validation croisée et à celle d’un test indépendant. Découvrez pourquoi un modèle qui décrit mieux ses données peut généraliser moins bien."),
      list(t="Choisissez une expérience",p=""))
    div(h2(q$t),p(q$p))
  })
  observeEvent(input$run,{
    message_erreur(NULL)
    # Parcours guidé : une étape n'est simulée qu'après une prédiction explicite.
    id0<-input$experiment
    if(identical(input$ped_mode,"guide")&&isTRUE(id0%in%PED_IDS)&&length(ped_match(id0,input))==1L){
      pr<-input[[PED_PRED[[id0]]]]
      if(is.null(pr)||!nzchar(pr)){
        showNotification("Étape du parcours : choisissez d’abord votre prédiction (« Avant de simuler, votre prédiction »), puis lancez la simulation.",type="warning",duration=7)
        return(invisible(NULL))
      }
    }
    tryCatch({
      p<-plan_actuel()
      B<-B_actuel();choix(B,if(p$id%in%IDS_H)B_H else if(p$id%in%IDS_G)B_G else if(p$id%in%IDS_F)B_F else if(p$id%in%IDS_E)B_E else if(p$id%in%IDS_D)B_D else if(p$id%in%IDS_C)B_C else if(p$id%in%IDS_B)B_B else if(p$id%in%IDS_A)B_A else if(p$id=="MC10")NB_CHOIX_OVER else if(p$id=="MC05")NB_CHOIX_BOOT else NB_CHOIX,"répétitions")
      txt<-trimws(if(is.null(input$seed))"" else input$seed)
      if(nchar(txt)>0){
        if(!grepl("^[0-9]{1,10}$",txt))stop("Graine non valide.")
        seed<-as.numeric(txt)
      }else seed<-sample.int(2147483646L,1L)
      pred<-if(p$id%in%c(IDS_A,IDS_B,IDS_C,IDS_D,IDS_E,IDS_F,IDS_G,IDS_H))input[[paste0("pred_",p$id)]] else if(p$id=="MC10")input$prediction_over else if(p$id=="MC09")input$prediction_fid else if(p$id=="MC08")input$prediction_conf else if(p$id=="MC07")input$prediction_stop else if(p$id=="MC06")input$prediction_power else if(p$id=="MC05")input$prediction_boot else if(p$id=="MC04")input$prediction_ic else if(p$id=="MC03")input$prediction_m else input$prediction_t
      if(is.null(pred))pred<-""
      if(p$id%in%IDS_H)choix(pred,c("",PRED_H[[p$id]][-1]),"prédiction") else if(p$id%in%IDS_G)choix(pred,c("",PRED_G[[p$id]][-1]),"prédiction") else if(p$id%in%IDS_F)choix(pred,c("",PRED_F[[p$id]][-1]),"prédiction") else if(p$id%in%IDS_E)choix(pred,c("",PRED_E[[p$id]][-1]),"prédiction") else if(p$id%in%IDS_D)choix(pred,c("",PRED_D[[p$id]][-1]),"prédiction") else if(p$id%in%IDS_C)choix(pred,c("",PRED_C[[p$id]][-1]),"prédiction") else if(p$id%in%IDS_B)choix(pred,c("",PRED_B[[p$id]][-1]),"prédiction") else if(p$id%in%IDS_A)choix(pred,c("",PRED_A[[p$id]][-1]),"prédiction") else if(p$id=="MC10")choix(pred,PREDICTIONS_OVER,"prédiction") else if(p$id=="MC09")choix(pred,PREDICTIONS_FID,"prédiction") else if(p$id=="MC08")choix(pred,PREDICTIONS_CONF,"prédiction") else if(p$id=="MC07")choix(pred,PREDICTIONS_STOP,"prédiction") else if(p$id=="MC06")choix(pred,PREDICTIONS_POWER,"prédiction") else if(p$id=="MC05")choix(pred,PREDICTIONS_BOOT,"prédiction") else if(p$id=="MC04")choix(pred,PREDICTIONS_IC,"prédiction") else if(p$id=="MC03")choix(pred,c("","≤ 5 %","5–50 %","> 50 %"),"prédiction") else choix(pred,c("","Student","Welch","Proches"),"prédiction")
      # Un seul calcul, borné, par clic ; aucun processus supplémentaire.
      ans<-withProgress(message="Simulation en cours…",value=.1,{
        ans<-if(p$id%in%IDS_H)executer_h(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else if(p$id%in%IDS_G)executer_g(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else if(p$id%in%IDS_F)executer_f(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else if(p$id%in%IDS_E)executer_e(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else if(p$id%in%IDS_D)executer_d(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else if(p$id%in%IDS_C)executer_c(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else if(p$id%in%IDS_B)executer_b(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else if(p$id%in%IDS_A)executer_a(p,B,seed,progress=function(frac)setProgress(value=.1+.85*frac)) else executer(p,B,seed,progress=if(p$id %in% c("MC05","MC10"))function(frac)setProgress(value=.1+.85*frac)else NULL)
        setProgress(1);ans
      })
      if(p$id%in%IDS_H)ans$campagne<-ref_h_condition(ans$plan,REF_H) else if(p$id%in%IDS_G)ans$campagne<-ref_g_condition(ans$plan,REF_G) else if(p$id%in%IDS_F)ans$campagne<-ref_f_condition(ans$plan,REF_F) else if(p$id%in%IDS_E)ans$campagne<-ref_e_condition(ans$plan,REF_E) else if(p$id%in%IDS_D)ans$campagne<-ref_d_condition(ans$plan,REF_D) else if(p$id%in%IDS_C)ans$campagne<-ref_c_condition(ans$plan,REF_C) else if(p$id%in%IDS_B)ans$campagne<-ref_b_condition(ans$plan,REF_B) else if(p$id%in%IDS_A)ans$campagne<-ref_a_condition(ans$plan,REF_A) else ans$ref<-reference(ans$plan,REFS)
      ans$prediction<-pred
      ans$etape<-if(p$id%in%PED_IDS)ped_match(p$id,input) else integer(0)
      dernier(ans)
    },error=function(e){
      message("SimulationLab : ",conditionMessage(e))
      message_erreur("La simulation n’a pas abouti. Vérifiez les paramètres (la graine doit être un entier de 1 à 2 147 483 646) puis réessayez.")
    })
  },ignoreInit=TRUE)
  output$status<-renderUI({
    ans<-dernier();err<-message_erreur()
    if(!is.null(err))return(div(class="callout error",role="alert",err))
    if(is.null(ans)||!identical(ans$plan$id,input$experiment))return(NULL)
    nouveau<-tryCatch(plan_actuel(),error=function(e)NULL)
    if(!identical(nouveau,ans$plan)||!identical(B_actuel(),ans$B))
      div(class="callout",role="status","Les paramètres ont changé. Les résultats ci-dessous appartiennent à la dernière simulation ; relancez-la pour appliquer les nouveaux paramètres.")
  })
  # Les résultats d'une autre expérience ne sont jamais affichés sous l'expérience choisie.
  output$results<-renderUI({
    ans<-dernier()
    if(!is.null(ans)&&!identical(ans$plan$id,input$experiment))ans<-NULL
    fr_tags(rendre_resultats(ans))
  })
  rendre_resultats<-function(ans){
    if(is.null(ans))return(div(class="panel empty",h2("Prêt à expérimenter"),p("Choisissez les paramètres à gauche et lancez une première simulation. Les résultats, les graphiques et leur interprétation apparaîtront ici.")))
    if(ans$plan$id%in%IDS_H)return(resultats_h(ans))
    if(ans$plan$id%in%IDS_G)return(resultats_g(ans))
    if(ans$plan$id%in%IDS_F)return(resultats_f(ans))
    if(ans$plan$id%in%IDS_E)return(resultats_e(ans))
    if(ans$plan$id%in%IDS_D)return(resultats_d(ans))
    if(ans$plan$id%in%IDS_C)return(resultats_c(ans))
    if(ans$plan$id%in%IDS_B)return(resultats_b(ans))
    if(ans$plan$id%in%IDS_A)return(resultats_a(ans))
    if(ans$plan$id=="MC10")return(resultats_over(ans))
    if(ans$plan$id=="MC09")return(resultats_fid(ans))
    if(ans$plan$id=="MC08")return(resultats_conf(ans))
    if(ans$plan$id=="MC07")return(resultats_stop(ans))
    if(ans$plan$id=="MC06")return(resultats_power(ans))
    if(ans$plan$id=="MC05")return(resultats_boot(ans))
    if(ans$plan$id=="MC04")return(resultats_ic(ans))
    p<-ans$plan;r<-ans$table;ref<-ans$ref;multi<-p$id=="MC03"
    titre<-if(multi)"Risque et puissance" else if(p$delta==0)"Erreur de type I : rejets alors que H₀ est vraie" else "Puissance : rejets lorsque les moyennes diffèrent"
    param<-if(multi)paste0(p$m," tests · ρ = ",p$rho," · ",p$m1," effets réels") else paste0(p$scenario," · ",p$distribution," · n₁ = ",p$n1,", n₂ = ",p$n2," · σ₁ = ",p$sigma1,", σ₂ = ",p$sigma2," · Δ = ",p$delta)
    # La référence est visuellement et textuellement distinguée du nouveau tirage.
    cell<-function(v,refvalue,ic=NULL,mc=NULL,unit=pct){
      if(is.na(v))return(tags$td(class="missing","Non définie"))
      tags$td(tags$strong(unit(v)),tags$small(paste("Référence :",pct(refvalue))),
              if(!is.null(ic))tags$small(paste0("IC [",pct(ic[1])," ; ",pct(ic[2]),"]")),
              if(!is.null(mc))tags$small(paste("Erreur MC :",pp(mc))))
    }
    if(multi){
      head<-tags$tr(tags$th("Procédure"),tags$th("FWER"),tags$th("FDR"),tags$th("Puissance"))
      lignes<-lapply(seq_len(nrow(r)),function(i)tags$tr(tags$th(scope="row",r$methode[i]),
        cell(r$FWER[i],ref$FWER[i],ic=c(r$FWER_IC_inf[i],r$FWER_IC_sup[i])),
        cell(r$FDR[i],ref$FDR[i],mc=r$FDR_MCSE[i]),cell(r$puissance[i],ref$puissance[i],mc=r$puissance_MCSE[i])))
      interpretation<-if(p$m1==0)list(
        p("Aucun effet n'est présent : une découverte significative est nécessairement fausse. La FDR est donc égale à la FWER. La puissance ne peut pas être mesurée dans cette situation."),
        if(p$rho==0)p(paste0("Sans correction, la probabilité théorique d’au moins un faux positif vaut ",pct(ans$theorie),". Comparez-la à votre simulation.")) else p("La formule d'indépendance ne s'applique pas aux statistiques corrélées."),
        tags$strong("À essayer ensuite : passer de 5 à 100 tests, puis simuler 20 % d'effets réels.")
      )else list(
        p("La FWER est la probabilité d'au moins un faux positif dans une famille. La FDR mesure la proportion moyenne de faux positifs parmi les découvertes, en attribuant zéro aux familles sans découverte."),
        p(paste0("Dans votre expérience, Holm : FWER ",pct(r$FWER[3]),", puissance ",pct(r$puissance[3]),". BH : FDR ",pct(r$FDR[4]),", FWER ",pct(r$FWER[4]),", puissance ",pct(r$puissance[4]),".")),
        tags$strong("À réfléchir : quelle erreur est la plus coûteuse dans votre propre recherche ?")
      )
    } else {
      head<-tags$tr(tags$th("Test"),tags$th("Taux de rejet"))
      lignes<-lapply(seq_len(nrow(r)),function(i)tags$tr(tags$th(scope="row",r$methode[i]),cell(r$taux[i],ref$taux[i],ic=c(r$IC_inf[i],r$IC_sup[i]))))
      interpr<-if(p$delta==0)p("Lorsque les moyennes de population sont égales, rejeter H₀ constitue un faux positif. Comparez le taux de rejet à 5 %, en tenant compte de son intervalle Monte-Carlo.") else p("Lorsque les moyennes diffèrent, le taux de rejet estime la puissance. Un test qui rejette plus souvent n'est pas nécessairement préférable : comparez aussi son niveau d'erreur de type I dans la même configuration.")
      interpretation<-list(interpr,p(paste0("Différence Welch − Student : ",pp(ans$difference)," (erreur Monte-Carlo appariée : ",pp(ans$difference_mcse),"). Les deux méthodes ont été appliquées aux mêmes échantillons.")),
        tags$strong(if(p$id=="MC01")"À essayer ensuite : comparez S4 et S5. Quel effet produit l'inversion des variances ?" else "À essayer ensuite : augmentez l'effectif de 10 à 100 en gardant les autres paramètres constants."))
    }
    div(class="panel results-panel",
      div(class="result-heading",div(tags$span(class="eyebrow",paste0(ans$plan$id," · Résultats de votre simulation")),h2(titre),p(class="subtle",param)),
          div(class="count",tags$strong(format(ans$B,big.mark=" ",scientific=FALSE)),tags$small("répétitions"))),
      if(nzchar(ans$prediction))div(class="callout",tags$strong("Votre prédiction : "),paste0(ped_pred_lib(ans$prediction),". Confrontez-la aux observations.")),
      if(multi)selectInput("graph_metric","Indicateur du graphique",choices=if(p$m1==0)c("Risque d’au moins un faux positif (FWER)"="FWER","Proportion moyenne de fausses découvertes (FDR)"="FDR")else c("Risque d’au moins un faux positif (FWER)"="FWER","Proportion moyenne de fausses découvertes (FDR)"="FDR","Puissance"="puissance"),selected="FWER",width="100%"),
      plotOutput("plot",height="330px"),
      p(class="hint","Points : votre simulation ; traits : sa marge d’erreur Monte-Carlo à 95 %. Losanges : résultats de référence (20 000 répétitions). L’échelle verticale est agrandie lorsque les valeurs sont proches."),
      div(class="table-wrap",tags$table(class="result-table",tags$thead(head),tags$tbody(lignes))),
      div(class="reading",h3("Comprendre vos résultats"),interpretation),
      div(class="result-actions",downloadLink("download","Télécharger mes résultats (CSV)",class="download-button"),
          tags$a(href=paste0("https://dcstats.org/SimulationLab/experiences/",tolower(p$id),"/"),target="_blank",rel="noopener","Consulter l’étude de référence ↗")),
      tags$details(class="advanced",tags$summary("Informations de reproduction"),p(paste("Graine :",ans$seed,"| Durée du calcul :",round(ans$secondes,2),"s.")),p("Deux simulations avec les mêmes paramètres et des graines différentes peuvent donner des résultats légèrement différents. Le tableau de référence est issu d’une autre simulation, plus grande. Le CSV conserve vos paramètres, votre graine et les résultats de comparaison."))
    )
  }
  output$reference_production<-renderUI({
    ans<-dernier();if(is.null(ans)||!identical(ans$plan$id,input$experiment))return(NULL)
    if(ans$plan$id%in%c(IDS_A,IDS_B,IDS_C,IDS_D,IDS_E,IDS_F,IDS_G,IDS_H))return(NULL)
    production_panel(ans,PRODUCTION)
  })
  output$download_comparaison<-downloadHandler(
    filename=function(){ans<-dernier();req(ans);paste0("SimulationLab_",ans$plan$id,"_comparaison_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans);a<-comparaison_production(ans,PRODUCTION);req(a);write.csv(a,file,row.names=FALSE,na="",fileEncoding="UTF-8")}
  )
  output$download_reference_complete<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id%in%PROD_IDS);PROD_FICHIERS[[ans$plan$id]]},
    content=function(file){ans<-dernier();req(ans,ans$plan$id%in%PROD_IDS);stopifnot(file.copy(file.path("data","production",PROD_FICHIERS[[ans$plan$id]]),file,overwrite=TRUE))}
  )
  output$download_reference_aux<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id%in%c("MC07","MC10"));if(ans$plan$id=="MC07")"MC07_courbes.csv"else "MC10_selection.csv"},
    content=function(file){ans<-dernier();req(ans,ans$plan$id%in%c("MC07","MC10"));f<-if(ans$plan$id=="MC07")"MC07_courbes.csv"else "MC10_selection.csv";stopifnot(file.copy(file.path("data","production",f),file,overwrite=TRUE))}
  )
  output$plot<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id %in% c("MC01","MC02","MC03"));r<-ans$table;ref<-ans$ref;p<-ans$plan
    if(p$id=="MC03"){
      metric<-input$graph_metric
      if(is.null(metric)||!metric %in% c("FWER","FDR","puissance")|| (metric=="puissance" && p$m1==0))metric<-"FWER"
      est<-r[[metric]];base<-ref[[metric]];ic<-if(metric=="FWER")cbind(r$FWER_IC_inf,r$FWER_IC_sup)else NULL
      title<-switch(metric,FWER="FWER",FDR="FDR",puissance="Puissance")
      cible<-metric!="puissance"
    } else {
      est<-r$taux;base<-ref$taux;ic<-cbind(r$IC_inf,r$IC_sup);title<-if(p$delta==0)"Erreur de type I" else "Puissance"
      cible<-p$delta==0
    }
    labels<-if(p$id=="MC03")c("Sans\ncorrection","Bonferroni","Holm","BH")else r$methode
    if(is.null(ic)){mc<-r[[paste0(metric,"_MCSE")]];ic<-if(!is.null(mc))cbind(pmax(0,est-1.96*mc),pmin(1,est+1.96*mc))else ic_binom(est,ans$B)}
    graph_taux(est,ic[,1],ic[,2],labels,unname(COULEURS[r$methode]),ref=base,cible=if(cible)0.05 else NULL,
      ylab=paste0(title," (%)"),nom_cible="Seuil nominal")
  },res=110)
  output$plot_couverture<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC04")
    p<-ans$plan;r<-ans$table;ref<-ans$ref
    graph_taux(r$couverture,r$MC_IC_inf,r$MC_IC_sup,c("t : s estimé","z : s estimé","z : sigma connu"),
      unname(COULEURS_IC[r$methode]),ref=ref$couverture_exacte,cible=p$confiance,ylab="Couverture (%)",nom_cible="Confiance annoncée")
  },res=110)
  premiers_ic<-reactive({
    ans<-dernier();req(ans,ans$plan$id=="MC04")
    k<-input$methode_ic
    if(is.null(k)||!k %in% METHODES_IC)k<-METHODES_IC[1]
    a<-ans$intervalles
    a[a$methode==k & a$repetition<=40L,,drop=FALSE]
  })
  output$plot_intervalles<-renderPlot({
    a<-premiers_ic();mu<-dernier()$plan$mu
    col<-ifelse(a$couvre,"#168476","#B64A51")
    par(mar=c(4.4,4,.8,.8),las=1,bg="white",col.axis="#415454")
    plot(a$moyenne,a$repetition,type="n",xlim=range(c(a$IC_inf,a$IC_sup,mu)),
      ylim=c(nrow(a)+.5,.5),xlab="Moyenne estimée et intervalle de confiance (pointillé : moyenne vraie)",ylab="Échantillon",yaxt="n")
    axis(2,at=c(1,10,20,30,40),las=1)
    abline(v=mu,lty=2,lwd=2,col="#365652")
    segments(a$IC_inf,a$repetition,a$IC_sup,a$repetition,col=col,lwd=1.7)
    points(a$moyenne,a$repetition,pch=16,cex=.65,col=col)
  },res=110)
  output$compte_intervalles<-renderUI({
    a<-premiers_ic()
    tags$strong(paste0(sum(a$couvre)," sur ",nrow(a)," intervalles affichés contiennent la moyenne vraie. Le bilan ci-dessus utilise toutes les répétitions."))
  })
  output$download_intervalles<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC04");paste0("SimulationLab_MC04_intervalles_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC04");write.csv(exporter_intervalles(ans),file,row.names=FALSE,na="",fileEncoding="UTF-8")}
  )

  output$plot_boot_couverture<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC05")
    r<-ans$table;ref<-ans$ref
    graph_taux(r$couverture,r$MC_IC_inf,r$MC_IC_sup,c("t classique","Percentile","Basic","Bootstrap-t"),
      unname(COULEURS_BOOT[r$methode]),ref=ref$couverture_exacte,cible=0.95,ylab="Couverture (%)",nom_cible="Confiance annoncée")
  },res=110)
  output$plot_boot_hist<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC05")
    z<-ans$premier
    par(mar=c(4.5,4.5,.8,.8),las=1,bg="white",col.axis="#415454")
    hist(z$moyennes_boot,breaks="Sturges",main="",xlab="Moyennes des rééchantillonnages",ylab="Nombre de tirages",
      col="#acd8c8",border="white",xlim=range(c(z$moyennes_boot,ans$plan$mu,z$moyenne,z$limites[2,])))
    abline(v=z$limites[2,],col="#2878B5",lwd=2)
    abline(v=z$moyenne,col="#596560",lty=2,lwd=2)
    abline(v=ans$plan$mu,col="#B64A51",lty=3,lwd=2)
  },res=110)
  output$download_boot_premier<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC05");paste0("SimulationLab_MC05_retirages_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC05");write.csv(exporter_boot_premier(ans),file,row.names=FALSE,na="",fileEncoding="UTF-8")}
  )
  output$plot_power<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC06")
    p<-ans$plan;r<-ans$table;ref<-ans$ref
    # Axe couvrant l'effectif choisi et au moins les cibles accessibles.
    nmax<-as.integer(min(N_MAX_POWER,max(50,p$n*1.2,
      if(p$d==0)0 else 1.15*max(c(ref$n_min_80,ref$n_min_90,0),na.rm=TRUE))))
    ns<-sort(unique(c(as.integer(round(seq(2,nmax,length.out=min(200L,nmax-1L)))),p$n,ref$n_min_cible[!is.na(ref$n_min_cible)])));y<-100*power_exact(ns,p$d,p$alpha)
    par(mar=c(4.6,4.5,.8,.8),las=1,bg="white",col.axis="#415454")
    plot(ns,y,type="l",lwd=2.5,col="#168476",ylim=c(0,100),xlim=c(0,nmax),
      xlab="Effectif par groupe",ylab=if(p$d==0)"Erreur de type I (%)" else "Puissance (%)",yaxt="n")
    axis(2,at=seq(0,100,20),labels=paste0(seq(0,100,20),"%"))
    if(p$d!=0){
      abline(h=100*p$cible,col="#596560",lty=2)
      if(!is.na(ref$n_min_cible)){
        abline(v=ref$n_min_cible,col="#596560",lty=3)
        points(ref$n_min_cible,100*power_exact(ref$n_min_cible,p$d,p$alpha),pch=23,bg="white",col="#168476",cex=1.5,lwd=1.4)
      }
    }
    points(p$n,100*r$taux,pch=19,col="#2878B5",cex=1.25)
    arrows(p$n,100*r$IC_inf,p$n,100*r$IC_sup,angle=90,code=3,length=.045,lwd=1.5,col="#2878B5")
  },res=110)
  output$download_courbe_power<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC06");paste0("SimulationLab_MC06_courbe_",ans$seed,".csv")},
    content=function(file){
      ans<-dernier();req(ans,ans$plan$id=="MC06");p<-ans$plan;ns<-seq.int(2,N_MAX_POWER)
      write.csv(data.frame(n_par_groupe=ns,n_total=2*ns,d=p$d,alpha=p$alpha,cible=p$cible,
        taux_exact=power_exact(ns,p$d,p$alpha)),file,row.names=FALSE,fileEncoding="UTF-8")
    })
  output$plot_stop<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC07")
    p<-ans$plan;r<-ans$table;ref<-ans$ref
    graph_taux(r$taux,r$IC_inf,r$IC_sup,c("Analyse finale","Arrêt naïf","Arrêt Bonferroni"),
      unname(COULEURS_STOP[r$methode]),ref=ref$taux_exact,cible=if(p$d==0)0.05 else NULL,
      ylab=if(p$d==0)"Erreur de type I (%)" else "Puissance (%)",nom_cible="Seuil nominal")
  },res=110)
  output$plot_stop_courbe<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC07")
    p<-ans$plan;courbe<-ans$courbe
    ymax<-min(100,max(10,1.12*100*max(courbe$cumul)))
    par(mar=c(4.5,4.5,.8,.8),las=1,bg="white",col.axis="#415454")
    plot(0,0,type="n",xlim=c(0,p$nmax),ylim=c(0,ymax),xlab="Effectif cumulé par groupe",
      ylab="Études ayant rejeté (%)")
    for(k in METHODES_STOP){
      d<-courbe[courbe$methode==k,]
      lines(c(0,d$n_par_groupe),c(0,100*d$cumul),type="s",lwd=2,col=COULEURS_STOP[k],lty=match(k,METHODES_STOP))
      points(d$n_par_groupe,100*d$cumul,col=COULEURS_STOP[k],pch=15+match(k,METHODES_STOP),cex=.75)
    }
    if(p$d==0)abline(h=5,lty=3,col="#596560")
    legend("topleft",legend=METHODES_STOP,col=unname(COULEURS_STOP[METHODES_STOP]),lty=1:3,lwd=2,bty="n",cex=.8)
  },res=110)
  output$plot_stop_exemple<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC07")
    p<-ans$plan;e<-ans$exemple;y<-pmax(1e-16,e$p_value)
    par(mar=c(4.5,4.5,.9,.8),las=1,bg="white",col.axis="#415454")
    plot(e$n_par_groupe,y,type="b",log="y",pch=19,col="#2878B5",lwd=2,
      xlim=c(0,p$nmax*1.03),ylim=c(min(y,p$alpha/p$K)/1.25,1),
      xlab="Effectif cumulé par groupe",ylab="p-value (échelle logarithmique)")
    abline(h=p$alpha,col="#B64A51",lty=2,lwd=1.5)
    abline(h=p$alpha/p$K,col="#00886F",lty=3,lwd=1.5)
    legend("topright",legend=c("Seuil naïf","Seuil Bonferroni"),col=c("#B64A51","#00886F"),lty=c(2,3),bty="n",cex=.8)
  },res=110)
  output$download_stop_courbe<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC07");paste0("SimulationLab_MC07_cumuls_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC07");write.csv(exporter_stop_courbe(ans),file,row.names=FALSE,fileEncoding="UTF-8")})
  output$download_stop_exemple<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC07");paste0("SimulationLab_MC07_trajectoire_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC07");p<-ans$plan
      write.csv(cbind(data.frame(graine=ans$seed,effet_d=p$d,analyses=p$K,nmax_par_groupe=p$nmax,
        repetition=ans$exemple_index,exemple_selectionne=ans$exemple_selectionne,
        seuil_naif=p$alpha,seuil_bonferroni=p$alpha/p$K),ans$exemple),file,row.names=FALSE,fileEncoding="UTF-8")})
  output$plot_conf_pentes<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC08")
    p<-ans$plan;r<-ans$detail;ref<-ans$ref
    par(mar=c(4.8,4.5,.9,.8),las=1,bg="white",col.axis="#415454")
    boxplot(r$pente_brute,r$pente_ajustee,names=c("Sans ajustement","Avec ajustement"),
      col=c("#e7b9b8","#add4e9"),border=c("#B64A51","#2878B5"),
      ylim=range(c(r$pente_brute,r$pente_ajustee,ref$pente_population,p$beta)),
      ylab="Pentes de régression",outline=TRUE,cex=.65)
    abline(h=p$beta,lty=2,col="#596560",lwd=1.5)
    points(1:2,ref$pente_population,pch=23,bg="white",col="#173e39",cex=1.6,lwd=1.5)
  },res=110)
  plot_conf_scatter<-function(ajuste=FALSE){
    ans<-dernier();req(ans,ans$plan$id=="MC08")
    d<-ans$premier
    x<-if(ajuste)residuals(lm(X~Z,data=d)) else d$X
    y<-if(ajuste)residuals(lm(Y~Z,data=d)) else d$Y
    par(mar=c(4.5,4.5,1,.8),las=1,bg="white",col.axis="#415454")
    couleur<-if(ajuste)"#2878B5"else"#B64A51"
    plot(x,y,pch=19,col=adjustcolor(couleur,alpha.f=.6),cex=.78,
      xlab=if(ajuste)"Résidus de X sur Z" else "X",
      ylab=if(ajuste)"Résidus de Y sur Z" else "Y")
    abline(lm(y~x),col=couleur,lwd=2)
    legend("topleft",legend=paste0(if(ajuste)"r partiel = " else "r = ",formatC(cor(x,y),digits=3,format="f",decimal.mark=",")),bty="n",cex=.9)
  }
  output$plot_conf_brut<-renderPlot({plot_conf_scatter(FALSE)},res=110)
  output$plot_conf_partiel<-renderPlot({plot_conf_scatter(TRUE)},res=110)
  output$download_conf_detail<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC08");paste0("SimulationLab_MC08_estimations_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC08");write.csv(exporter_conf_detail(ans),file,row.names=FALSE,fileEncoding="UTF-8")})
  output$download_conf_premier<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC08");paste0("SimulationLab_MC08_echantillon_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC08");p<-ans$plan
      write.csv(cbind(data.frame(graine=ans$seed,n=p$n,a=p$a,beta=p$beta,gamma=p$gamma),ans$premier),
        file,row.names=FALSE,fileEncoding="UTF-8")})
  output$plot_fid<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC09")
    p<-ans$plan;d<-ans$detail;ref<-ans$ref
    par(mar=c(5.4,4.5,.9,.8),las=1,bg="white",col.axis="#415454")
    boxplot(d$r_vrai,d$r_observe,d$r_corrige,names=c("Scores vrais","Scores observés","Correction\natténuation"),
      col=c("#b4dfcf","#e7b9b8","#add4e9"),border=unname(COULEURS_FID[METHODES_FID]),
      ylim=range(c(d$r_vrai,d$r_observe,d$r_corrige,-1,1)),ylab="Corrélations et estimations corrigées",
      outline=TRUE,cex=.65)
    abline(h=c(-1,1),col="#9caeaa",lty=3)
    abline(h=p$rho,lty=2,col="#168476",lwd=1.5)
    points(1:3,ref$cible_population,pch=23,bg="white",col="#173e39",cex=1.6,lwd=1.5)
  },res=110)
  plot_fid_scatter<-function(observe=FALSE){
    ans<-dernier();req(ans,ans$plan$id=="MC09")
    d<-ans$premier
    x<-if(observe)d$X_obs else d$X_vrai
    y<-if(observe)d$Y_obs else d$Y_vrai
    bornes<-range(c(d$X_vrai,d$Y_vrai,d$X_obs,d$Y_obs))
    par(mar=c(4.5,4.5,1,.8),las=1,bg="white",col.axis="#415454")
    couleur<-if(observe)"#B64A51"else"#00886F"
    plot(x,y,pch=19,col=adjustcolor(couleur,alpha.f=.6),cex=.8,
      xlim=bornes,ylim=bornes,asp=1,xlab=if(observe)"X observé" else "X latent",
      ylab=if(observe)"Y observé" else "Y latent")
    abline(lm(y~x),col=couleur,lwd=2)
    legend("topleft",legend=paste0("r = ",formatC(cor(x,y),digits=3,format="f",decimal.mark=",")),bty="n",cex=.9)
  }
  output$plot_fid_vrai<-renderPlot({plot_fid_scatter(FALSE)},res=110)
  output$plot_fid_obs<-renderPlot({plot_fid_scatter(TRUE)},res=110)
  output$download_fid_detail<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC09");paste0("SimulationLab_MC09_estimations_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC09");write.csv(exporter_fid_detail(ans),file,row.names=FALSE,fileEncoding="UTF-8")})
  output$download_fid_premier<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC09");paste0("SimulationLab_MC09_echantillon_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC09");p<-ans$plan
      write.csv(cbind(data.frame(graine=ans$seed,n=p$n,rho_latent=p$rho,fiabilite_X=p$Rx,fiabilite_Y=p$Ry),ans$premier),
        file,row.names=FALSE,fileEncoding="UTF-8")})
  output$plot_over<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC10")
    p<-ans$plan;r<-ans$table;ref<-ans$ref
    vals<-as.matrix(r[,c("train","cv","test")])
    # 2 modèles et 3 sources d’erreur.
    theo<-as.matrix(ref[,c("train_theorie","cv_theorie","test_theorie")])
    par(mar=c(4.5,4.6,2,.7),las=1,bg="white",col.axis="#415454")
    ymax<-1.18*max(c(vals,theo,p$sigma2))
    at<-barplot(vals,beside=TRUE,names.arg=c("Entraînement","Validation\ncroisée","Test indépendant"),
      col=unname(COULEURS_OVER[METHODES_OVER]),border=NA,ylim=c(0,ymax),ylab="MSE",cex.names=.85)
    abline(h=p$sigma2,col="#596560",lty=2)
    points(as.vector(at),as.vector(theo),pch=23,bg="white",col="#173e39",cex=1.2,lwd=1.4)
    legend("top",legend=c("3 prédicteurs",paste(p$nb_pred,"prédicteurs (complet)")),
      fill=unname(COULEURS_OVER[METHODES_OVER]),bty="n",horiz=TRUE,cex=.78)
  },res=110)
  output$plot_over_dispersion<-renderPlot({
    ans<-dernier();req(ans,ans$plan$id=="MC10")
    d<-ans$detail;p<-ans$plan
    par(mar=c(4.7,4.4,.8,.8),las=1,bg="white",col.axis="#415454")
    boxplot(d$test_petit,d$test_complet,names=c("3 prédicteurs","Modèle complet"),
      col=c("#add4e9","#e7b9b8"),border=unname(COULEURS_OVER[METHODES_OVER]),
      ylab="MSE test",outline=TRUE,cex=.65)
    abline(h=p$sigma2,lty=2,col="#596560")
  },res=110)
  output$download_over_selection<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC10");paste0("SimulationLab_MC10_selection_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC10");write.csv(exporter_over_selection(ans),file,row.names=FALSE,fileEncoding="UTF-8")})
  output$download_over_detail<-downloadHandler(
    filename=function(){ans<-dernier();req(ans,ans$plan$id=="MC10");paste0("SimulationLab_MC10_etudes_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans,ans$plan$id=="MC10");write.csv(exporter_over_detail(ans),file,row.names=FALSE,fileEncoding="UTF-8")})
  output$plot_a_est<-renderPlot({
    a<-dernier();req(a,a$plan$id%in%IDS_A)
    est<-lapply(a$mesures,function(d)d$estimation[is.finite(d$estimation)])
    par(mar=c(5.2,4.5,.6,.7),las=1,bg="white",col.axis="#415454")
    boxplot(est,names=ped_short_labels(a$plan$id),cex.axis=.78,col=A_COULEURS[seq_along(est)],ylab="Estimation",xlab="",outline=TRUE,ylim=range(c(unlist(est),a$plan$cible)))
    abline(h=a$plan$cible,lty=2,lwd=2,col="#365652")
  },res=110)
  output$plot_a_taux<-renderPlot({
    a<-dernier();req(a,a$plan$id%in%IDS_A);t<-a$table
    par(mar=c(5.2,4.5,1,.7),las=1,bg="white",col.axis="#415454")
    v<-rbind(t$couverture,t$taux_rejet)*100
    b<-barplot(v,beside=TRUE,names.arg=ped_short_labels(a$plan$id),cex.names=.78,ylim=c(0,128),yaxt="n",col=c("#2878B5","#B64A51"),border=NA,
      ylab="Pourcentage",xlab="");axis(2,at=seq(0,100,20),las=1)
    barres_ic(b,v/100,n_valides(a))
    abline(h=95,lty=2,col="#365652")
    legend("top",legend=c("Couverture","Rejet"),fill=c("#2878B5","#B64A51"),bty="n",horiz=TRUE,cex=.85)
  },res=110)
  output$download_detail_a<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_A);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_A);write.csv(exporter_detail_a(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_a<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_A);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_A,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_a",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$plot_b_est<-renderPlot({
    a<-dernier();req(a,a$plan$id%in%IDS_B)
    est<-lapply(seq_along(a$mesures),function(i){d<-a$mesures[[i]];d$estimation[is.finite(d$estimation)]-a$table$cible[i]})
    par(mar=c(5.2,4.5,.6,.7),las=1,bg="white",col.axis="#415454")
    boxplot(est,names=ped_short_labels(a$plan$id),cex.axis=.78,col=B_COULEURS[seq_along(est)],ylab="Estimation moins cible",xlab="",outline=TRUE,ylim=range(c(unlist(est),0)))
    abline(h=0,lty=2,lwd=2,col="#365652")
  },res=110)
  output$plot_b_taux<-renderPlot({
    a<-dernier();req(a,a$plan$id%in%IDS_B,a$plan$id!="MC19");t<-a$table
    par(mar=c(5.2,4.5,1,.7),las=1,bg="white",col.axis="#415454")
    v<-rbind(t$couverture,t$taux_rejet)*100
    b<-barplot(v,beside=TRUE,names.arg=ped_short_labels(a$plan$id),cex.names=.78,ylim=c(0,128),yaxt="n",col=c("#2878B5","#B64A51"),border=NA,
      ylab="Pourcentage",xlab="");axis(2,at=seq(0,100,20),las=1)
    barres_ic(b,v/100,n_valides(a))
    abline(h=95,lty=2,col="#365652")
    legend("top",legend=c("Couverture","Rejet"),fill=c("#2878B5","#B64A51"),bty="n",horiz=TRUE,cex=.85)
  },res=110)
  output$download_detail_b<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_B);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_B);write.csv(exporter_detail_b(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_b<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_B);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_B,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_b",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$plot_c_est<-renderPlot({
    a<-dernier();req(a,a$plan$id%in%IDS_C)
    est<-lapply(seq_along(a$mesures),function(i){d<-a$mesures[[i]];d$estimation[is.finite(d$estimation)]-a$table$cible[i]})
    par(mar=c(5.2,4.5,.6,.7),las=1,bg="white",col.axis="#415454")
    if(!length(unlist(est))){plot.new();text(.5,.5,"Aucune estimation finie");return(invisible(NULL))}
    lim<-range(c(unlist(est),0));if(diff(lim)==0)lim<-lim+c(-1,1)
    boxplot(est,names=ped_short_labels(a$plan$id),cex.axis=.78,col=C_COL[seq_along(est)],ylab="Estimation moins cible",xlab="",outline=TRUE,ylim=lim)
    abline(h=0,lty=2,lwd=2,col="#365652")
  },res=110)
  output$plot_c_taux<-renderPlot({
    a<-dernier();req(a,a$plan$id%in%IDS_C,a$plan$id!="MC23");t<-a$table
    par(mar=c(5.2,4.5,1,.7),las=1,bg="white",col.axis="#415454")
    v<-rbind(t$couverture,t$taux_rejet)*100
    b<-barplot(v,beside=TRUE,names.arg=ped_short_labels(a$plan$id),cex.names=.78,ylim=c(0,128),yaxt="n",col=C_COL[1:2],border=NA,ylab="Pourcentage",xlab="");axis(2,at=seq(0,100,20),las=1)
    barres_ic(b,v/100,n_valides(a))
    abline(h=95,lty=2,col="#365652")
    legend("top",legend=c("Couverture","Rejet"),fill=C_COL[1:2],bty="n",horiz=TRUE,cex=.85)
  },res=110)
  output$download_detail_c<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_C);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_C);write.csv(exporter_detail_c(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_c<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_C);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_C,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_c",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$plot_d<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_D);plot_d_result(a)},res=110)
  output$download_detail_d<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_D);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_D);write.csv(exporter_detail_d(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_d<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_D);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_D,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_d",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$plot_e<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_E);plot_e_result(a)},res=110)
  output$download_detail_e<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_E);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_E);write.csv(exporter_detail_e(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_e<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_E);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_E,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_e",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$plot_f_est<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_F);plot_f_est(a)},res=110)
  output$plot_f_rates<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_F);plot_f_rates(a)},res=110)
  output$download_detail_f<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_F);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_F);write.csv(exporter_detail_f(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_f<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_F);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_F,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_f",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$plot_g_est<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_G);plot_g_est(a)},res=110)
  output$plot_g_rates<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_G);plot_g_rates(a)},res=110)
  output$download_detail_g<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_G);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_G);write.csv(exporter_detail_g(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_g<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_G);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_G,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_g",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$plot_h_est<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_H);plot_h_est(a)},res=110)
  output$plot_h_rates<-renderPlot({a<-dernier();req(a,a$plan$id%in%IDS_H);plot_h_rates(a)},res=110)
  output$download_detail_h<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_H);paste0("SimulationLab_",a$plan$id,"_etudes_",a$seed,".csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_H);write.csv(exporter_detail_h(a),file,row.names=FALSE,na="",fileEncoding="UTF-8")})
  output$download_campagne_h<-downloadHandler(
    filename=function(){a<-dernier();req(a,a$plan$id%in%IDS_H);paste0(a$plan$id,"_reference.csv")},
    content=function(file){a<-dernier();req(a,a$plan$id%in%IDS_H,!is.null(a$campagne));stopifnot(file.copy(file.path("data","bloc_h",paste0(a$plan$id,"_reference.csv")),file,overwrite=TRUE))})
  output$download<-downloadHandler(
    filename=function(){ans<-dernier();req(ans);paste0("SimulationLab_",ans$plan$id,"_",ans$seed,".csv")},
    content=function(file){ans<-dernier();req(ans);write.csv(if(ans$plan$id%in%IDS_H)exporter_h_interactif(ans)else if(ans$plan$id%in%IDS_G)exporter_g_interactif(ans)else if(ans$plan$id%in%IDS_F)exporter_f_interactif(ans)else if(ans$plan$id%in%IDS_E)exporter_e_interactif(ans)else if(ans$plan$id%in%IDS_D)exporter_d_interactif(ans)else if(ans$plan$id%in%IDS_C)exporter_c_interactif(ans)else if(ans$plan$id%in%IDS_B)exporter_b_interactif(ans)else if(ans$plan$id%in%IDS_A)exporter_a_interactif(ans)else exporter(ans,ans$ref,ans$prediction),file,row.names=FALSE,na="",fileEncoding="UTF-8")}
  )
}
# ── Page partagée ─────────────────────────────────────────────────────────
# Sans cela, Shiny refabrique la page entière pour chaque visiteur, ce qui fait
# attendre une classe qui ouvre l'application en même temps. La page est ici
# fabriquée une seule fois, puis servie à tous. En cas d'imprévu, l'application
# revient d'elle-même au fonctionnement habituel de Shiny.
page_partagee <- function(ui, cle = function(req) "page") {
  pages <- new.env(parent = emptyenv())
  function(req) {
    k <- paste0("p_", cle(req))
    if (is.null(pages[[k]])) {
      contenu <- if (is.function(ui)) ui(req) else ui
      html <- tryCatch(
        enc2utf8(paste(get("renderPage", asNamespace("shiny"))(contenu), collapse = "\n")),
        error = function(e) { message("Page partagée indisponible : ", conditionMessage(e)); NULL })
      if (is.null(html) || !grepl("</html>", html, fixed = TRUE)) return(contenu)
      pages[[k]] <- html
    }
    shiny::httpResponse(200L, "text/html; charset=UTF-8", pages[[k]])
  }
}

shinyApp(ui=page_partagee(ui_requete,function(req)experience_url(req$QUERY_STRING)),server=server)
