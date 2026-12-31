# Simulations du guide : étapes guidées de quelques expériences, graines fixes.
bloc_de <- function(id) { for (b in c("A","B","C","D","E","F","G","H")) if (id %in% get(paste0("IDS_", b))) return(b); "P" }
lancer <- function(id, vals, seed) {
  old <- setwd(racine_app); on.exit(setwd(old))
  b <- bloc_de(id); inp <- vals; inp$experiment <- id
  if (b != "P") {
    p <- get(paste0("plan_", tolower(b), "_input"))(inp)
    a <- get(paste0("executer_", tolower(b)))(p, as.integer(inp[[paste0("B_", b)]]), seed)
    a$ref_camp <- get(paste0("ref_", tolower(b), "_condition"))(a$plan, get(paste0("REF_", b)))
  } else {
    nm <- function(k) as.numeric(inp[[k]])
    p <- switch(id,
      MC04 = plan_ic(inp$distribution_ic, as.integer(inp$n_ic), nm("niveau_ic")),
      MC07 = plan_stop(nm("nmax_stop"), nm("K_stop"), nm("d_stop")),
      MC05 = plan_boot(inp$distribution_boot, as.integer(inp$n_boot), as.integer(inp$R_boot)),
      MC06 = plan_power(as.integer(inp$n_power), nm("d_power"), nm("alpha_power"), nm("cible_power")),
      plan_t(id, inp$scenario, if (id == "MC02") inp$distribution else "Normale", if (id == "MC02") as.integer(inp$nbase) else 30L, nm("delta")))
    Bv <- if (id == "MC05") inp$B_boot else inp$B
    a <- executer(p, as.integer(Bv), seed); a$ref <- reference(a$plan, REFS)
  }
  a$mesures <- NULL; a$intervalles <- NULL
  a
}
calculer_tout <- function() {
  charger_app()
  ex <- c("MC01","MC04","MC13","MC30","MC31","MC40","MC44","MC46")
  res <- setNames(lapply(ex, function(id) lapply(1:3, function(i) lancer(id, ped_preset(id, i), 20261220L + 10L * match(id, ex) + i))), ex)
  # Expériences proposées en exercice (graines distinctes)
  ex2 <- c("MC07","MC20","MC26","MC32","MC37","MC41","MC50")
  res2 <- setNames(lapply(ex2, function(id) lapply(1:3, function(i) lancer(id, ped_preset(id, i), 20270000L + 10L * match(id, ex2) + i))), ex2)
  c(res, res2)
}

# Simulations des solutions (exploration libre), graines fixes.
calculer_solutions <- function() {
  charger_app()
  g <- 20271000L
  list(
    MC05 = lapply(1:3, function(i) lancer("MC05", ped_preset("MC05", i), g + i)),
    MC06 = lapply(1:3, function(i) lancer("MC06", ped_preset("MC06", i), g + 10L + i)),
    MC01_S3 = lancer("MC01", list(scenario = "S3", delta = "0", B = "1000"), g + 21L),
    MC01_S4d = lancer("MC01", list(scenario = "S4", delta = "0.5", B = "1000"), g + 22L),
    MC01_S5d = lancer("MC01", list(scenario = "S5", delta = "0.5", B = "1000"), g + 23L),
    MC31_k = lapply(c(1, 2), function(k) lancer("MC31", modifyList(ped_preset("MC31", 2), list(e31_k = as.character(k))), g + 40L + k)),
    MC40_s1 = lancer("MC40", modifyList(ped_preset("MC40", 2), list(f40_prior = "1")), g + 50L),
    MC44_n = lancer("MC44", modifyList(ped_preset("MC44", 3), list(g44_n = "1000")), g + 60L),
    MC46_n = lapply(c(50, 500), function(n) lancer("MC46", modifyList(ped_preset("MC46", 3), list(h46_n = as.character(n))), g + 70L + n)),
    MC04_exp = lapply(c(10, 30, 100), function(n) lancer("MC04", list(distribution_ic = "Exponentielle", n_ic = as.character(n), niveau_ic = "0.95", B = "1000"), g + 30L + n)))
}
