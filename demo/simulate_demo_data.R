### ============================================================================
### Simulated demo dataset for BirdInequity
### Purpose : Create a small, fully simulated dataset with the same file layout
###           and column names as the North American Breeding Bird Survey (BBS)
###           2024 release and EltonTraits 1.0, so that the complete analysis
###           pipeline can be tested quickly without downloading the real data.
### NOTE    : All species, routes, observers, counts and traits are SIMULATED.
###           They are not real BBS or EltonTraits records, and results obtained
###           from them have no biological meaning.
### Usage   : from the repository root, run  Rscript demo/simulate_demo_data.R
###           (base R only; the output is already included in demo/data/)
### ============================================================================

set.seed(20261218)
out_dir <- file.path("demo", "data")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

years      <- setdiff(1966:2023, 2020)   # the real BBS was not run in 2020
n_routes   <- 30
diet_cats  <- c("PlantSeed", "Omnivore", "Invertebrate", "VertFishScav", "FruiNect")
n_per_diet <- 6

# ------------------------------------------------------------------------------
# 1. Simulated species list (BBS SpeciesList.csv layout)
# ------------------------------------------------------------------------------
n_sp    <- length(diet_cats) * n_per_diet
epithet <- c("alba", "borealis", "cinerea", "dorsalis", "elegans", "fusca",
             "gracilis", "hiemalis", "minor", "major", "nigra", "olivacea",
             "pallida", "rufa", "striata", "varia", "virens", "viridis",
             "flava", "maculata", "obscura", "picta", "ruficollis", "simplex",
             "tenuis", "undulata", "vulgaris", "aurea", "caerulea", "lineata")
genus   <- rep(c("Simulata", "Fictavis", "Demornis", "Exemplus", "Modelus"),
               each = n_per_diet)
diet    <- rep(diet_cats, each = n_per_diet)

species <- data.frame(
  Seq                 = seq_len(n_sp),
  AOU                 = 1000 + 10 * seq_len(n_sp),
  English_Common_Name = sprintf("Simulated %s bird %02d", tolower(diet), seq_len(n_sp)),
  French_Common_Name  = sprintf("Oiseau simule %02d", seq_len(n_sp)),
  Spanish_Common_Name = sprintf("Ave simulada %02d", seq_len(n_sp)),
  ORDER               = "Simuliformes",
  Family              = "Simulidae",
  Genus               = genus,
  Species             = epithet,
  stringsAsFactors    = FALSE
)

# Two extra BBS-style entries that the cleaning step must handle:
# an unidentified taxon (removed by the species filter) and a species
# without EltonTraits data (kept in S, N and Gini; NA traits).
species <- rbind(species, data.frame(
  Seq = n_sp + 1:2, AOU = c(9990, 9980),
  English_Common_Name = c("unid. Simulata sp.", "Simulated untraited bird"),
  French_Common_Name  = c("Simulata non identifie", "Oiseau simule sans traits"),
  Spanish_Common_Name = c("Simulata no identificada", "Ave simulada sin rasgos"),
  ORDER = "Simuliformes", Family = "Simulidae",
  Genus = c("Simulata", "Ignotus"), Species = c("sp.", "nullus"),
  stringsAsFactors = FALSE))
write.csv(species, file.path(out_dir, "SpeciesList.csv"), row.names = FALSE)

# ------------------------------------------------------------------------------
# 2. Simulated traits (EltonTraits BirdFuncDat.csv layout, needed columns)
# ------------------------------------------------------------------------------
diet_cols <- c("Diet.Inv", "Diet.Vend", "Diet.Vect", "Diet.Vfish", "Diet.Vunk",
               "Diet.Scav", "Diet.Fruit", "Diet.Nect", "Diet.Seed", "Diet.PlantO")
main_col  <- c(PlantSeed = "Diet.Seed", Omnivore = NA, Invertebrate = "Diet.Inv",
               VertFishScav = "Diet.Vend", FruiNect = "Diet.Fruit")
mass_mu   <- c(PlantSeed = log(25), Omnivore = log(60), Invertebrate = log(15),
               VertFishScav = log(600), FruiNect = log(30))

diet_mat <- t(sapply(diet, function(d) {
  v <- setNames(rep(0, length(diet_cols)), diet_cols)
  if (is.na(main_col[d])) {                     # omnivore: mixed diet
    v[c("Diet.Inv", "Diet.Seed", "Diet.Fruit", "Diet.Vend")] <- c(40, 30, 20, 10)
  } else {
    v[main_col[d]] <- 80
    v["Diet.Inv"]  <- v["Diet.Inv"] + 20
  }
  v
}))

elton <- data.frame(
  SpecID         = seq_len(n_sp),
  Scientific     = paste(genus, epithet),
  English        = species$English_Common_Name[seq_len(n_sp)],
  diet_mat,
  Diet.5Cat      = diet,
  BodyMass.Value = round(exp(rnorm(n_sp, mass_mu[diet], 0.5)), 1),
  row.names      = NULL,
  stringsAsFactors = FALSE
)
write.csv(elton, file.path(out_dir, "BirdFuncDat.csv"), row.names = FALSE)

# ------------------------------------------------------------------------------
# 3. Simulated routes (BBS Routes.csv layout)
# ------------------------------------------------------------------------------
routes <- data.frame(
  CountryNum = rep(c(840, 124), c(20, 10)),     # 840 = USA, 124 = Canada
  StateNum   = rep(c(11, 22, 33), each = 10),
  Route      = rep(1:10, 3),
  RouteName  = sprintf("SIMULATED ROUTE %02d", 1:n_routes),
  Active     = 1,
  Latitude   = round(runif(n_routes, 35, 55), 5),
  Longitude  = round(runif(n_routes, -120, -70), 5),
  Stratum    = 1, BCR = 1, RouteTypeID = 1, RouteTypeDetailID = 1
)
write.csv(routes, file.path(out_dir, "Routes.csv"), row.names = FALSE)

# ------------------------------------------------------------------------------
# 4. Survey events, observers (BBS Weather.csv layout) and counts
#    (BBS state count files layout, already combined)
# ------------------------------------------------------------------------------
# Guild-specific log-scale trends per year (simulated, loosely mimicking the
# directions reported in the paper so the demo output is easy to read)
trend <- c(PlantSeed = -0.010, Omnivore = -0.012, Invertebrate = -0.008,
           VertFishScav = 0.020, FruiNect = 0.000)
sp_mean  <- exp(rnorm(n_sp, log(8), 1)) *
            ifelse(diet == "VertFishScav", 0.15, 1)    # predators are rarer

weather_rows <- list()
count_rows   <- list()
rdid <- 6000000L

for (r in seq_len(n_routes)) {
  first_year  <- sample(c(1966:1975, 1980:1990), 1)   # survey coverage expands
  route_years <- years[years >= first_year & runif(length(years)) > 0.1]
  route_eff   <- rnorm(1, 0, 0.3)
  sp_present  <- runif(n_sp) < 0.8                      # local species pool
  # a new observer roughly every 8 years
  obs_breaks  <- cumsum(rpois(10, 8) + 1)
  obs_ids     <- 900000L + r * 100L + seq_along(obs_breaks)
  obs_skill   <- rnorm(length(obs_ids), 0, 0.15)

  for (y in route_years) {
    rdid  <- rdid + 1L
    k     <- min(which(obs_breaks > (y - first_year)), length(obs_ids))
    lam   <- sp_mean * exp(route_eff + obs_skill[k] + trend[diet] * (y - 1966)) *
             sp_present
    cnt   <- rpois(n_sp, lam)
    # occasional unidentified and untraited records
    extra <- c(`9990` = rpois(1, 0.5), `9980` = rpois(1, 2))
    aou   <- c(species$AOU[seq_len(n_sp)], as.numeric(names(extra)))
    tot   <- c(cnt, extra)
    keep  <- tot > 0
    if (!any(keep)) next
    tot <- tot[keep]; aou <- aou[keep]
    # split each species total across the five 10-stop sections
    split <- t(sapply(tot, function(n) tabulate(sample.int(5, n, TRUE), 5)))

    count_rows[[length(count_rows) + 1]] <- data.frame(
      RouteDataID = rdid, CountryNum = routes$CountryNum[r],
      StateNum = routes$StateNum[r], Route = routes$Route[r], RPID = 101,
      Year = y, AOU = aou,
      Count10 = split[, 1], Count20 = split[, 2], Count30 = split[, 3],
      Count40 = split[, 4], Count50 = split[, 5],
      StopTotal = pmin(tot, 50), SpeciesTotal = tot)

    weather_rows[[length(weather_rows) + 1]] <- data.frame(
      RouteDataID = rdid, CountryNum = routes$CountryNum[r],
      StateNum = routes$StateNum[r], Route = routes$Route[r], RPID = 101,
      Year = y, Month = 6, Day = sample(1:30, 1), ObsN = obs_ids[k],
      TotalSpp = length(tot), StartTime = 500, EndTime = 1000,
      QualityCurrentID = 1, RunType = 1)
  }
}

counts  <- do.call(rbind, count_rows)
weather <- do.call(rbind, weather_rows)
write.csv(counts,  file.path(out_dir, "States_combined_2025.csv"), row.names = FALSE)
write.csv(weather, file.path(out_dir, "Weather.csv"),              row.names = FALSE)

cat(sprintf("Demo data written to %s: %d routes, %d route-years, %d count rows\n",
            out_dir, n_routes, nrow(weather), nrow(counts)))
