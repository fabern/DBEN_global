#' @example
#' res_biomee_PRECURSOR <- runread_biomee_f(drivers = drivers_biomee, makecheck = TRUE)
#' res_biomee <- res_biomee_PRECURSOR |> unnest_wider(data, simplify = FALSE)

prepare_BiomeEP_output_for_AI4PEX_DBEN <- function(res_biomee){
  # The aim of the outputs below is to be able to intercompare and evaluate:
  # a.	mortality rates by both stem and biomass metrics
  # b.	Relationships between productivity and mortality by ecosystem
  # c.	Relationships between size and mortality by ecosystem
  # d.	Forest structure by ecosystem
  # 
  
  
  # [x] tile   levelNPP, GPP
  # [x] cohort levelNPP, GPP
  # [x] tile   level: size (QMD12, DBH12)
  # [x] cohort level: size (QMD12, DBH12)
  # [x] cohort level: mortality rates (stems/yr)   output_annual_cohorts%deathrate  (ANNUAL_COHORTS_DEATHRATE)
  # [x] cohort level: mortality biomass (kg C/yr)                                   (ANNUAL_COHORTS_C_LOSS)
  
  # [ ] cohort level: mortality rates (stems/yr)
  # [ ] cohort level: mortality biomass (kg C/yr)
  # [ ] forest structure (DBH distribution: over X years averaged)?
  # [ ] bring into NetCDF format (example: https://lu.box.com/s/mt9s1j72axfef8d9oaj91k9tp2kdvvt3)
  #     - by sizeclasses:
  #             <1cm, <5, <10, <15, <20, <30, <40, <50, <60, <70,< 80, <90, <100, <115, <130, <150, <175, <200,< 225, >=225
  #     ==> BIOMEEP_[name].nc:
  #     POOLS:
  #     - 3 cveg: carbon mass in vegetation by PFT (kg C/m2)
  #     - 3 cveg_size: 
  #     - 3 AGB: aboveground biomass (kg C/m2)
  #     - 3 cwood_size
  #     - 3 BA_size: basal_area by size class (m2 / ha)
  #     - 3 nstem_size: stem number by size class (count / ha)
  #     - 3 BA:  basal area       by PFT (m2 / ha)
  #     - 1 lai: leaf  area index by PFT (m2 / m2)
  #     - 1 CA:  crown area       by PFT (m2 / ha)
  #     - 2 height: 95th perc. of tree height by PFT (m)
  #     - 2 Cleaf: carbon mass in leaves (kg C / m2)
  #     - 2 Csap: carbon mass in sapwood (kg C / m2)
  #     - 2 Cheart: carbon mass in heartwood (kg C / m2)
  #     - 2 Cfroots: carbon mass in fine roots (kg C / m2)
  #     - 2 Ccroots: carbon mass in coarse roots (kg C / m2)
  #     - [1 z0]
  #     - [1 albedo]
  #     FLUXES:
  #     - 3 WBgrowth: Woody biomass growth (kg C / m2 / yr) Gross growth (=allocation of carbon to wood). Note: This is *not* net change in wood.
  #     - 3 WBgrowth_size: 
  #     - 3 cmort: Carbon Mass Flux lost from live wood due to mortality or other turnover process. (kg C / m2 /yr) per sizeclass and per PFT
  #     - 3 stemmort: stem number flux lost ( count / ha)
  #     - 2 GPP:     per PFT ( kg C / m2 / yr)
  #     - 2 NPP:     per PFT ( kg C / m2 / yr)
  #     - 2 NBP:  (NEE)      ( kg C / m2 / yr)
  #     - [2 Cleafloss ] carbon mass flux lost due to leaf turnover (kg C / m2 / yr)
  #     - [2 Csaploss  ] carbon mass flux lost due to sapwood turnover (kg C / m2 / yr)
  #     - [2 Cheartloss] carbon mass flux lost due to heartwood turnover (kg C / m2 / yr)
  #     - [2 Cfroots   ] carbon mass flux lost due to fine root turnover (kg C / m2 / yr)
  #     - [2 Ccroots   ] carbon mass flux lost due to coarse root turnover (kg C / m2 / yr)


  browser()
  list(
    "POOLS" = list(
      "cveg"           = NULL, # build_cveg(res_biomee)
      "cveg_size"      = NULL, # build_cveg_size(res_biomee)
      "AGB"            = NULL, # build_AGB(res_biomee)
      "cwood_size"     = NULL, # build_cwood_size(res_biomee)
      "BA_size"        = NULL, # build_BA_size(res_biomee)
      "nstem_size"     = NULL, # build_nstem_size(res_biomee)
      "BA"             = NULL, # build_BA(res_biomee)
      "lai"            = NULL, # build_lai(res_biomee)
      "CA"             = NULL, # build_CA(res_biomee)
      "height"         = NULL, # build_height(res_biomee)
      "Cleaf"          = NULL, # build_Cleaf(res_biomee)
      "Csap"           = NULL, # build_Csap(res_biomee)
      "Cheart"         = NULL, # build_Cheart(res_biomee)
      "Cfroots"        = NULL, # build_Cfroots(res_biomee)
      "Ccroots"        = NULL # build_Ccroots(res_biomee)
      # "z0"
      # "albedo"
    ),
    "FLUXES" = list(
      "WBgrowth"       = NULL, # build_WBgrowth(res_biomee)
      "WBgrowth_size"  = NULL, # build_WBgrowth_size(res_biomee)
      "cmort"          = NULL, # build_cmort(res_biomee)
      "stemmort"       = NULL, # build_stemmort(res_biomee)
      "GPP"            = NULL, # build_GPP(res_biomee)
      "NPP"            = NULL, # build_NPP(res_biomee)
      "NBP"            = NULL  # build_NBP(res_biomee)
      # "Cleafloss"
      # "Csaploss"
      # "Cheartloss"
      # "Cfroots"
      # "Ccroots"
    )
  )
  
}


# <1cm, <5, <10, <15, <20, <30, <40, <50, <60, <70,< 80, <90, <100, <115, <130, <150, <175, <200,< 225, >=225

DBEN_size_classes_DBHcm <- c(-0.01, 1,5,10,15,20,30,40,50,60,70,80,90,100,115,130,150,175,200,225,500)

#' @example
#' DBH_sample <- seq(0.999,5,by=0.001)[c(1,2,3,3999,4000,4001,4002)]
#' tibble(DBH = DBH_sample) |>
#'   mutate(DBH_class = DBEN_bin_DBHcm(DBH))
DBEN_bin_DBHcm <- function(x_cm){
  cut(x_cm, breaks = DBEN_size_classes_DBHcm, right = FALSE)
}

# TODO: maybe we can simplify:
# sum_by_DBHbins <- function(df){
# }

# example data
DBEN_size_classes_DBHcm


# POOLS
build_cveg <- function(res_biomee){                # 3 cveg: carbon mass in vegetation by PFT (kg C/m2)
  df <- res_biomee |>
    group_by(sitename) |>
    select(output_annual_tile) |>
    unnest(output_annual_tile) |> 
    # NOTE: plantC = self%plabl + self%pseed + self%pleaf + self%proot + self%psapw + self%pwood
    select(year, cveg = plantC) |>  
    mutate(units = "kg C / m2") 
  # dimensions:  ~pft~, time, lat, lon
  return(df)}
build_cveg_size <- function(res_biomee){           # 3 cveg_size: 
  df <- res_biomee |>
    group_by(sitename) |>
    select(output_annual_cohorts) |>
    unnest(output_annual_cohorts) |> 
    # units: ...C   : kg C / tree
    # units: density: tree / ha
    mutate(cveg = density/1e4 * (seedC + leafC + rootC + sapwoodC + heartwoodC)) |>
    select(year, PFT, DBH, cveg) |> 
    mutate(DBH_bins = DBEN_bin_DBHcm(DBH)) |>
    group_by(sitename, year, PFT, DBH_bins, .drop = FALSE) |> 
    summarise(cveg = sum(cveg), .groups = 'drop')
  return(df)}
build_AGB <- function(res_biomee){                 #   3 AGB: aboveground biomass (kg C/m2)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_cwood_size <- function(res_biomee){          # 3 cwood_size
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_BA_size <- function(res_biomee){             # 3 BA_size: basal_area by size class (m2 / ha)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_nstem_size <- function(res_biomee){          # 3 nstem_size: stem number by size class (count / ha)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_BA <- function(res_biomee){                  # 3 BA:  basal area       by PFT (m2 / ha)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_lai <- function(res_biomee){                 # 1 lai: leaf  area index by PFT (m2 / m2)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_CA <- function(res_biomee){                  # 1 CA:  crown area       by PFT (m2 / ha)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_height <- function(res_biomee){              # 2 height: 95th perc. of tree height by PFT (m)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_Cleaf <- function(res_biomee){               # 2 Cleaf: carbon mass in leaves (kg C / m2)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_Csap <- function(res_biomee){                # 2 Csap: carbon mass in sapwood (kg C / m2)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_Cheart <- function(res_biomee){              # 2 Cheart: carbon mass in heartwood (kg C / m2)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_Cfroots <- function(res_biomee){             # 2 Cfroots: carbon mass in fine roots (kg C / m2)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_Ccroots <- function(res_biomee){             # 2 Ccroots: carbon mass in coarse roots (kg C / m2)
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}


# FLUXES
build_WBgrowth <- function(res_biomee){
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_WBgrowth_size <- function(res_biomee){
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_cmort <- function(res_biomee){
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_stemmort <- function(res_biomee){
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_GPP <- function(res_biomee){
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_NPP <- function(res_biomee){
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
build_NBP <- function(res_biomee){
  browser()
  df <- res_biomee|>slice(0) # TODO implement
  return(df)}
