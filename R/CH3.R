library(sf)
library(RiskMap)
library(lme4)

## ------------------------------------------------------------
## 1. Italy administrative boundaries
##    -> data/ita_adm2_geoboundaries.rds
##    -> data/ita_adm3_geoboundaries.rds
## ------------------------------------------------------------
library(geobounds)

italy_regions <- gb_get_adm2("Italy")
italy_provinces <- gb_get_adm3("Italy")

attr(italy_regions, "geobounds_metadata") <- gb_get_metadata(
  "Italy", adm_lvl = "adm2"
)
attr(italy_provinces, "geobounds_metadata") <- gb_get_metadata(
  "Italy", adm_lvl = "adm3"
)
attr(italy_regions, "retrieved_on") <- Sys.Date()
attr(italy_provinces, "retrieved_on") <- Sys.Date()

saveRDS(italy_regions,   file = "data/ita_adm2_geoboundaries.rds")
saveRDS(italy_provinces, file = "data/ita_adm3_geoboundaries.rds")

## ------------------------------------------------------------
## 2. Empirical variogram for the Italy simulated data
##    -> data/italy_sim_variog.rds
## ------------------------------------------------------------
data(italy_sim)  # from RiskMap

lmer_fit <- lmer(y ~ log(pop_dens) + (1 | ID_loc), data = italy_sim)

italy_sim$rand_eff <- ranef(lmer_fit)$ID_loc[italy_sim$ID_loc, 1]

italy_sim_variog <- variogram(
  italy_sim,
  variable = "rand_eff",
  distance_units = "km",
  n_permutations = 999,
  seed = 2026
)

saveRDS(italy_sim_variog, file = "data/italy_sim_variog.rds")

## ------------------------------------------------------------
## 3. Galicia geostatistical model and kappa profile
##    -> data/fit_galicia.rds
##    -> data/galicia_kappa_profile.rds
## ------------------------------------------------------------
data(galicia)  # from RiskMap

fit_galicia <- glgpm(log(lead) ~ gp(kappa = 1.5),
                     data = galicia, family = "gaussian",
                     distance_units = "km", messages = FALSE)

saveRDS(fit_galicia, file = "data/fit_galicia.rds")

n_kappa <- 10
kappa_values <- seq(0.5, 3.5, length = n_kappa)
llik_values <- rep(NA_real_, n_kappa)
sigma2_me_hat <- rep(NA_real_, n_kappa)
fit_galicia_list <- vector("list", n_kappa)

for (i in seq_len(n_kappa)) {
  formula_i <- as.formula(
    sprintf("log(lead) ~ gp(kappa = %s)", kappa_values[i])
  )
  fit_galicia_list[[i]] <- glgpm(formula_i,
                                 data = galicia, family = "gaussian",
                                 distance_units = "km", messages = FALSE)
  llik_values[i] <- logLik(fit_galicia_list[[i]])
  sigma2_me_hat[i] <- coef(fit_galicia_list[[i]])$sigma2_me
}

galicia_kappa_profile <- list(
  kappa_values = kappa_values,
  llik_values = llik_values,
  sigma2_me_hat = sigma2_me_hat
)

saveRDS(galicia_kappa_profile, file = "data/galicia_kappa_profile.rds")

## ------------------------------------------------------------
## 4. Italy spatial mixed model
##    -> data/italy_fit.rds
## ------------------------------------------------------------
italy_fit <- glgpm(y ~ log(pop_dens) + gp(kappa = 0.5, nugget = FALSE) +
                     re(region, province),
                   data = italy_sim, distance_units = "km",
                   family = "gaussian")

saveRDS(italy_fit, file = "data/italy_fit.rds")

## ------------------------------------------------------------
## 5. Anopheles geostatistical model
##    -> data/an_fit.rds
## ------------------------------------------------------------
data(anopheles)  # from RiskMap

an_fit <- glgpm(An.gambiae ~ elevation + gp(),
                data = anopheles,
                family = "poisson",
                seed = 2026,
                messages = FALSE)

saveRDS(an_fit, file = "data/an_fit.rds")

## ------------------------------------------------------------
## 6. Liberia river-blindness models
##    -> data/fit_Liberia.rds             (fit_liberia)
##    -> data/fit_liberia_nugget.rds       (fit_liberia_nugget)
## ------------------------------------------------------------
data(liberia)  # from RiskMap
liberia <- st_as_sf(liberia, coords = c("long", "lat"), crs = 4326)

# Distance in km to the coastline saved by R/CH2.R, as in the chunk
# liberia-coast-distance of Chapter 3
coastline <- readRDS("data/ne_10m_coastline.rds")
nearest <- st_nearest_feature(liberia, coastline)
liberia$coast_km <- as.numeric(
  st_distance(liberia, coastline[nearest, ], by_element = TRUE)
) / 1000

## --- 6a. Main Binomial geostatistical model (no nugget), used
##         throughout Sec. "Example: river-blindness in Liberia"
fit_liberia <- glgpm(npos ~ log(coast_km) + gp(),
                     denominator = ntest, data = liberia,
                     distance_crs = 32629,
                     seed = 2026,
                     return_samples = TRUE,
                     family = "binomial")

saveRDS(fit_liberia, file = "data/fit_Liberia.rds")

## --- 6b. Refit with the nugget estimated, starting from the
##         estimates of the model without it (Sec. "Adding a nugget
##         effect")
start_liberia <- coef(fit_liberia)
start_liberia$tau2 <- 0.1

fit_liberia_nugget <- glgpm(npos ~ log(coast_km) + gp(nugget = TRUE),
                            denominator = ntest, data = liberia,
                            distance_crs = 32629,
                            start_pars = start_liberia,
                            seed = 2026,
                            return_samples = FALSE,
                            family = "binomial")

saveRDS(fit_liberia_nugget, file = "data/fit_liberia_nugget.rds")

## ------------------------------------------------------------
## 7. Profile likelihoods for fit_liberia, with the joint profile of
##    sigma2 and phi
##    -> data/liberia_profile.rds (object: liberia_profile)
## ------------------------------------------------------------
liberia_profile <- profile(fit_liberia,
                           pairs = list(c("sigma2", "phi")),
                           seed = 1)

saveRDS(liberia_profile, file = "data/liberia_profile.rds")

## ------------------------------------------------------------
## 8. Parametric bootstrap for fit_liberia
##    -> data/liberia_bootstrap.rds (object: liberia_bootstrap)
## ------------------------------------------------------------
liberia_bootstrap <- parametric_bootstrap(fit_liberia,
                                          n_sim = 1000,
                                          seed = 2026,
                                          cores = 8)

saveRDS(liberia_bootstrap, file = "data/liberia_bootstrap.rds")

## ------------------------------------------------------------
message("Done. All files written to ./data:")
print(list.files("data", pattern = "\\.(rds|RData)$"))
