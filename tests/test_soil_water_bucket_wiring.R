# End-to-end f_simulate_ij() wiring tests for the 2-layer soil water bucket:
#   1. Backward compatibility when soil_water_model = 'prescribed'
#   2. Isolated rainfed crop columns vs. skipped irrigated PFTs (AgMIP-style forcing without GWET/HFLUX/EFLUX)
#   3. Shared natural column fraction-weighted g_can & exact PFT-order invariance
#   4. Multi-day checkpoint restart (continue_flag = TRUE) & deficit irrigation via PRECTOT
# Run from repository root: Rscript tests/test_soil_water_bucket_wiring.R

source('code_v2.0/geophys_const.R')
source('code_v2.0/tools.R')
source('code_v2.0/Monin_Obukhov.R')
source('code_v2.0/radiative_transfer.R')
source('code_v2.0/Farquhar_Ball_Berry.R')
source('code_v2.0/settings_soil_water_bucket.R')
source('code_v2.0/soil_water_bucket.R')
source('code_v2.0/simulate_ij.R')

setup_synthetic_world = function(sim_dir, sim_PFT_vec, soil_model = 'bucket',
                                 pft_frac_overrides = NULL, lai_overrides = NULL,
                                 init_opt = 0.55) {
    PFT_df_loc = data.frame(
        PFT_number = 0:24,
        PFT_description = c(
            'not_vegetated',
            'needleleaf_evergreen_temperate_tree', 'needleleaf_evergreen_boreal_tree',
            'needleleaf_deciduous_boreal_tree', 'broadleaf_evergreen_tropical_tree',
            'broadleaf_evergreen_temperate_tree', 'broadleaf_deciduous_tropical_tree',
            'broadleaf_deciduous_temperate_tree', 'broadleaf_deciduous_boreal_tree',
            'broadleaf_evergreen_shrub', 'broadleaf_deciduous_temperate_shrub',
            'broadleaf_deciduous_boreal_shrub', 'c3_arctic_grass',
            'c3_non-arctic_grass', 'c4_grass', 'c3_crop', 'c3_irrigated',
            'corn', 'irrigated_corn',
            'spring_temperate_cereal', 'irrigated_spring_temperate_cereal',
            'winter_temperate_cereal', 'irrigated_winter_temperate_cereal',
            'soybean', 'irrigated_soybean'
        ),
        stringsAsFactors = FALSE
    )
    pftnum_loc = 0:24
    pftname_loc = PFT_df_loc$PFT_description
    n_pft = length(pftname_loc)

    PFT_frac_loc = array(0.20, dim = c(1, 1, n_pft))
    PFT_frac_loc[1, 1, 1] = 0.0
    if (!is.null(pft_frac_overrides)) {
        for (nm in names(pft_frac_overrides)) {
            PFT_frac_loc[1, 1, as.integer(nm)] = pft_frac_overrides[[nm]]
        }
    }
    LAI_loc = array(3.0, dim = c(1, 1, n_pft, 365))
    SAI_loc = array(0.3, dim = c(1, 1, n_pft, 365))
    if (!is.null(lai_overrides)) {
        for (nm in names(lai_overrides)) {
            LAI_loc[1, 1, as.integer(nm), ] = lai_overrides[[nm]]
            SAI_loc[1, 1, as.integer(nm), ] = 0.1 * lai_overrides[[nm]]
        }
    }
    dir.create(file.path(sim_dir, 'temp_data'), showWarnings = FALSE, recursive = TRUE)

    list2env(list(
        PFT_df = PFT_df_loc,
        pftnum = pftnum_loc,
        pftname = pftname_loc,
        c3psn = ifelse(pftnum_loc %in% c(14, 17, 18), 0, 1),
        irrigated = ifelse(pftnum_loc %in% c(16, 18, 20, 22, 24), 1, 0),
        crop = ifelse(pftnum_loc >= 15, 1, 0),
        evergreen = ifelse(pftnum_loc %in% c(1, 2, 4, 5, 9), 1, 0),
        plantgroup = c('none', rep('needleleaf', 3), rep('broadleaf', 5),
                       rep('shrub', 3), 'C3_grass', 'C3_grass', 'C4_grass',
                       'C3_grass', 'C3_grass', 'C4_grass', 'C4_grass',
                       rep('C3_grass', 6)),
        dleaf = rep(0.04, n_pft),
        vcmax25top = c(0, rep(60, 14), 100, 100, 100, 100, rep(80, 4), 100, 100),
        lnctop = rep(2.0, n_pft),
        smpsc = rep(-275000, n_pft),
        smpso = rep(-74000, n_pft),
        leaf_long = rep(1.0, n_pft),
        xl = rep(0.1, n_pft),
        rholvis = rep(0.10, n_pft),
        rhosvis = rep(0.16, n_pft),
        taulvis = rep(0.05, n_pft),
        tausvis = rep(0.001, n_pft),
        g1_med_table = rep(4.0, n_pft),
        fraction_in_top = c(0, rep(0.10, 12), rep(0.25, 3), rep(0.15, 9)),
        htop = c(0, rep(15, 8), rep(1, 3), rep(0.5, 13)),
        lon = c(115.0),
        lat = c(35.0),
        dt_hr = 1,
        dt = 3600,
        z1_TEMIR = 0.05,
        z2_TEMIR = 1.0,
        psi_sat_bulk = matrix(-250, 1, 1),
        theta_sat_bulk = matrix(0.45, 1, 1),
        b_psi_bulk = matrix(5.5, 1, 1),
        psi_sat_bulk_top = matrix(-250, 1, 1),
        theta_sat_bulk_top = matrix(0.45, 1, 1),
        b_psi_bulk_top = matrix(5.5, 1, 1),
        psi_sat_bulk_bottom = matrix(-250, 1, 1),
        theta_sat_bulk_bottom = matrix(0.45, 1, 1),
        b_psi_bulk_bottom = matrix(5.5, 1, 1),
        soil_albedo = array(c(0.20, 0.35, 0.10, 0.20), dim = c(1, 1, 4)),
        PHIS = matrix(100 * g_E, 1, 1),
        disp_on_z0m = matrix(6.5, 1, 1),
        PFT_frac = PFT_frac_loc,
        LAI_day_PFT = LAI_loc,
        SAI_day_PFT = SAI_loc,
        biogeochem_flag = FALSE,
        O3_damage_flag = FALSE,
        O3_fixed_flag = TRUE,
        O3_conc = 40,
        O3_damage_scheme = 'Lombardozzi',
        O3_sensitivity = 'average',
        FLUXNET_flag = FALSE,
        single_site_flag = TRUE,
        use_site_obs_flag = FALSE,
        using_site_met_flag = FALSE,
        using_site_o3_flag = FALSE,
        using_site_LAI_flag = FALSE,
        PFT_frac_method = 'CLM',
        custom_PFT_frac_ipft = integer(),
        met_name = 'CUSTOM',
        custom_wind_input = 'speed',
        custom_pressure_input = 'surface',
        infer_canopy_met_flag = FALSE,
        ga_scheme = 'CLM4.5',
        gs_scheme = 'FBB',
        gs_scheme_type = 'ecophysiological',
        radiative_scheme = 'two-stream',
        soil_layer_scheme = 'two-layer',
        drydep_scheme = NULL,
        CO2_conc = 400,
        K_n = 0.30,
        Phi_PSII = 0.85,
        Theta_PSII = 0.70,
        soil_water_model = soil_model,
        bucket_init_method = init_opt,
        bucket_runoff_method = 'SCS_CN',
        bucket_snow_flag = TRUE,
        bucket_snow_melt_factor = 3.5,
        bucket_psi_fc_mm = -3365,
        bucket_psi_wp_mm = -153000,
        bucket_CN2_override = NA_real_,
        bucket_drain_frac_hr = NA_real_,
        sim_PFT = sim_PFT_vec,
        simulation_dir = paste0(normalizePath(sim_dir, winslash = '/'), '/'),
        var_name = data.frame(
            variable_name = c('A_can', 'g_can', 'beta_t',
                              if (soil_model == 'bucket') c('theta_top', 'theta_bot', 'theta_root',
                                                            'GWETTOP', 'GWETROOT', 'SWE',
                                                            'ET_transp', 'ET_evap',
                                                            'surf_runoff', 'deep_drain')),
            res_level = 'PFT',
            stringsAsFactors = FALSE
        )
    ), envir = .GlobalEnv)
}

set_day_forcing = function(day_idx, date_int, rain_mm_day = 0, include_gwet = FALSE) {
    YYYY_s = substr(as.character(date_int), 1, 4)
    MM_s = substr(as.character(date_int), 5, 6)
    DD_s = substr(as.character(date_int), 7, 8)
    dir.create(paste0(get('simulation_dir', envir = .GlobalEnv), 'temp_data/temp_', YYYY_s, MM_s, DD_s),
               showWarnings = FALSE, recursive = TRUE)

    hrs = 0:23
    sw_prof = pmax(0, 750 * sin((hrs - 5) * pi / 14))
    T_prof = 296.15 + 6 * sin((hrs - 6) * pi / 12)

    list2env(list(
        d = day_idx,
        current_date = date_int,
        YYYY = YYYY_s,
        MM = MM_s,
        DD = DD_s,
        leap = FALSE,
        n_day_whole = date.to.day(yyyymmdd = date_int, leap = FALSE),
        PARDR = array(0.32 * sw_prof, dim = c(1, 1, 24)),
        PARDF = array(0.14 * sw_prof, dim = c(1, 1, 24)),
        SWGDN = array(sw_prof, dim = c(1, 1, 24)),
        T2M = array(T_prof, dim = c(1, 1, 24)),
        T10M = array(T_prof - 0.5, dim = c(1, 1, 24)),
        QV2M = array(0.009, dim = c(1, 1, 24)),
        WS = array(3.0, dim = c(1, 1, 24)),
        USTAR = array(0.35, dim = c(1, 1, 24)),
        Z0M = array(0.08, dim = c(1, 1, 24)),
        PS = array(100000, dim = c(1, 1, 24)),
        PRECTOT = array(rain_mm_day / 24 / 3600, dim = c(1, 1, 24))
    ), envir = .GlobalEnv)

    # AgMIP-style omission check: remove optional fluxes and prescribed GWET when testing bucket
    for (opt_v in c('GWETTOP', 'GWETROOT', 'HFLUX', 'EFLUX', 'EVAP', 'PRECSNO', 'SNODP', 'CLDTOT')) {
        if (exists(opt_v, envir = .GlobalEnv, inherits = FALSE)) {
            rm(list = opt_v, envir = .GlobalEnv)
        }
    }
    if (include_gwet) {
        assign('GWETTOP', array(0.60, dim = c(1, 1, 24)), envir = .GlobalEnv)
        assign('GWETROOT', array(0.65, dim = c(1, 1, 24)), envir = .GlobalEnv)
    }
}

run_case = function(sim_PFT_vec, rain_schedule, soil_model = 'bucket',
                    pft_frac_overrides = NULL, lai_overrides = NULL,
                    init_opt = 0.36, restart_after_day = NULL) {
    td = tempfile('temir_bucket_wire_')
    dir.create(td, recursive = TRUE)
    on.exit(unlink(td, recursive = TRUE), add = TRUE)

    old_wd = getwd()
    on.exit(setwd(old_wd), add = TRUE)

    setup_synthetic_world(td, sim_PFT_vec, soil_model = soil_model,
                          pft_frac_overrides = pft_frac_overrides,
                          lai_overrides = lai_overrides, init_opt = init_opt)
    setwd(td)
    assign('continue_flag', FALSE, envir = .GlobalEnv)
    assign('start_date', 20150701, envir = .GlobalEnv)

    outs = vector('list', length(rain_schedule))
    for (k in seq_along(rain_schedule)) {
        if (!is.null(restart_after_day) && k == (restart_after_day + 1L)) {
            # Simulate stopping and restarting with continue_flag = TRUE
            assign('continue_flag', TRUE, envir = .GlobalEnv)
            assign('start_date', 20150700 + k, envir = .GlobalEnv)
            d_idx = 1L
        } else if (!is.null(restart_after_day) && k > (restart_after_day + 1L)) {
            d_idx = k - restart_after_day
        } else {
            d_idx = k
        }
        set_day_forcing(d_idx, 20150700 + k, rain_mm_day = rain_schedule[k],
                        include_gwet = (soil_model == 'prescribed'))
        outs[[k]] = f_simulate_ij(c(1, 1))
        stopifnot(isTRUE(outs[[k]]$success))
    }
    outs
}

# Test A: Backward compatibility in 'prescribed' mode
res_presc = run_case(c(17, 18), rain_schedule = c(0, 20), soil_model = 'prescribed')
stopifnot(all(res_presc[[1]]$beta_t_PFT_hist[19, ] == 1),
          all(is.finite(res_presc[[1]]$A_can_PFT_hist[18, ])))

# Test B: Isolated crop columns + skipped irrigated crops (without GWET/HFLUX/EFLUX)
# ipft = 18 is rainfed corn (PFT 17, LAI = 5); ipft = 19 is irrigated corn (PFT 18);
# ipft = 24 is rainfed soybean (PFT 23, seedling LAI = 0.05)
lai_map = list('18' = 5.0, '19' = 5.0, '24' = 0.05, '5' = 6.0, '14' = 1.0)
res_multi = run_case(c(4, 13, 17, 18, 23), rain_schedule = c(0, 0, 0, 25),
                     lai_overrides = lai_map, init_opt = 0.36)
res_corn_only = run_case(c(17), rain_schedule = c(0, 0, 0, 25),
                         lai_overrides = lai_map, init_opt = 0.36)

# 1) Irrigated corn skips hydrology (beta_t == 1, bucket states are NA):
for (day_k in 1:4) {
    stopifnot(all(res_multi[[day_k]]$beta_t_PFT_hist[19, ] == 1),
              all(is.na(res_multi[[day_k]]$theta_top_PFT_hist[19, ])),
              all(is.na(res_multi[[day_k]]$theta_root_PFT_hist[19, ])),
              all(is.na(res_multi[[day_k]]$GWETTOP_PFT_hist[19, ])),
              all(is.na(res_multi[[day_k]]$GWETROOT_PFT_hist[19, ])),
              all(is.na(res_multi[[day_k]]$ET_transp_PFT_hist[19, ])))
    # Verify GWETTOP, GWETROOT, and theta_root consistency for rainfed corn (ipft = 18):
    th_top = res_multi[[day_k]]$theta_top_PFT_hist[18, ]
    th_bot = res_multi[[day_k]]$theta_bot_PFT_hist[18, ]
    th_root = res_multi[[day_k]]$theta_root_PFT_hist[18, ]
    stopifnot(max(abs(th_root - (0.05 * th_top + 0.95 * th_bot))) < 1e-12,
              max(abs(res_multi[[day_k]]$GWETTOP_PFT_hist[18, ] - th_top / 0.45)) < 1e-12,
              max(abs(res_multi[[day_k]]$GWETROOT_PFT_hist[18, ] - th_root / 0.45)) < 1e-12)
}

# 2) High-LAI rainfed corn depletes subsoil faster than seedling soybean on dry days:
stopifnot(res_multi[[3]]$theta_bot_PFT_hist[18, 24] < res_multi[[3]]$theta_bot_PFT_hist[24, 24],
          sum(res_multi[[2]]$ET_transp_PFT_hist[18, ]) > sum(res_multi[[2]]$ET_transp_PFT_hist[24, ]))

# 3) Rainfed corn column is 100% isolated from co-simulated soybean and natural forest/grass:
for (day_k in 1:4) {
    stopifnot(identical(res_multi[[day_k]]$theta_top_PFT_hist[18, ],
                        res_corn_only[[day_k]]$theta_top_PFT_hist[18, ]),
              identical(res_multi[[day_k]]$theta_bot_PFT_hist[18, ],
                        res_corn_only[[day_k]]$theta_bot_PFT_hist[18, ]),
              identical(res_multi[[day_k]]$A_can_PFT_hist[18, ],
                        res_corn_only[[day_k]]$A_can_PFT_hist[18, ]))
}

# Test C: Shared natural column fraction-weighted g_can & exact PFT-order invariance
frac_tree_dom = list('5' = 0.85, '14' = 0.15)
frac_grass_dom = list('5' = 0.15, '14' = 0.85)
res_nat_fwd = run_case(c(4, 13), rain_schedule = c(0, 0, 15),
                       pft_frac_overrides = frac_tree_dom, lai_overrides = lai_map, init_opt = 0.45)
res_nat_rev = run_case(c(13, 4), rain_schedule = c(0, 0, 15),
                       pft_frac_overrides = frac_tree_dom, lai_overrides = lai_map, init_opt = 0.45)
res_nat_grass = run_case(c(4, 13), rain_schedule = c(0, 0, 15),
                         pft_frac_overrides = frac_grass_dom, lai_overrides = lai_map, init_opt = 0.45)

for (day_k in 1:3) {
    # Both natural PFTs share the exact same natural soil column:
    stopifnot(identical(res_nat_fwd[[day_k]]$theta_top_PFT_hist[5, ],
                        res_nat_fwd[[day_k]]$theta_top_PFT_hist[14, ]),
              identical(res_nat_fwd[[day_k]]$theta_bot_PFT_hist[5, ],
                        res_nat_fwd[[day_k]]$theta_bot_PFT_hist[14, ]),
              identical(res_nat_fwd[[day_k]]$GWETTOP_PFT_hist[5, ],
                        res_nat_fwd[[day_k]]$GWETTOP_PFT_hist[14, ]),
              identical(res_nat_fwd[[day_k]]$GWETROOT_PFT_hist[5, ],
                        res_nat_fwd[[day_k]]$GWETROOT_PFT_hist[14, ]))
    # Order-independent across sim_PFT = c(4, 13) vs c(13, 4):
    stopifnot(max(abs(res_nat_fwd[[day_k]]$theta_bot_PFT_hist[5, ] -
                      res_nat_rev[[day_k]]$theta_bot_PFT_hist[5, ])) < 1e-13,
              max(abs(res_nat_fwd[[day_k]]$A_can_PFT_hist[5, ] -
                      res_nat_rev[[day_k]]$A_can_PFT_hist[5, ])) < 1e-12)
}
# Tree-dominated natural column (LAI = 6) transpires more than grass-dominated (LAI = 1):
stopifnot(sum(res_nat_fwd[[2]]$ET_transp_PFT_hist[5, ]) >
          sum(res_nat_grass[[2]]$ET_transp_PFT_hist[5, ]),
          res_nat_fwd[[2]]$theta_bot_PFT_hist[5, 24] <
          res_nat_grass[[2]]$theta_bot_PFT_hist[5, 24])

# Test D: Multi-day checkpoint restart (continue_flag = TRUE after 10-day acclimation window)
#         & partial/deficit irrigation via PRECTOT
rain_14d = c(0, 0, 18, 0, 0, 10, 0, 0, 0, 12, 0, 0, 20, 0)
res_14d = run_case(c(17), rain_schedule = rain_14d,
                   lai_overrides = lai_map, init_opt = 0.34, restart_after_day = NULL)
res_restart = run_case(c(17), rain_schedule = rain_14d,
                       lai_overrides = lai_map, init_opt = 0.34, restart_after_day = 10L)
for (day_k in seq_along(rain_14d)) {
    stopifnot(identical(res_14d[[day_k]]$theta_top_PFT_hist[18, ],
                        res_restart[[day_k]]$theta_top_PFT_hist[18, ]),
              identical(res_14d[[day_k]]$theta_bot_PFT_hist[18, ],
                        res_restart[[day_k]]$theta_bot_PFT_hist[18, ]),
              identical(res_14d[[day_k]]$A_can_PFT_hist[18, ],
                        res_restart[[day_k]]$A_can_PFT_hist[18, ]))
}

res_dry = run_case(c(17), rain_schedule = c(0, 0, 0, 0),
                   lai_overrides = lai_map, init_opt = 0.28)
res_partial_irrig = run_case(c(17), rain_schedule = c(15, 0, 15, 0),
                             lai_overrides = lai_map, init_opt = 0.28)
stopifnot(mean(res_partial_irrig[[4]]$beta_t_PFT_hist[18, ]) >
          mean(res_dry[[4]]$beta_t_PFT_hist[18, ]),
          sum(res_partial_irrig[[4]]$A_can_PFT_hist[18, ]) >
          sum(res_dry[[4]]$A_can_PFT_hist[18, ]))

# Test E: initialize_TEMIR_v2.0.R copies settings_soil_water_bucket.R into new case directories
init_parent = tempfile('temir_init_bucket_')
dir.create(init_parent, recursive = TRUE)
init_script = readLines('code_v2.0/initialize_TEMIR_v2.0.R')
init_script = sub("^sim_parent_dir = .*",
                  paste0("sim_parent_dir = '", gsub('\\\\', '/', init_parent), "/'"),
                  init_script)
init_tmp = tempfile(fileext = '.R')
writeLines(init_script, init_tmp)
old_wd_init = getwd()
init_env = new.env(parent = globalenv())
sys.source(init_tmp, envir = init_env)
setwd(old_wd_init)
stopifnot(file.exists(file.path(init_parent, 'TEMIR_run', 'China_crop_1day_test',
                                'settings_soil_water_bucket.R')))
unlink(c(init_tmp, init_parent), recursive = TRUE)

cat('End-to-end f_simulate_ij() bucket wiring, isolation, shared natural column, init, and restart OK\n')
