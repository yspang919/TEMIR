# Unit and analytical water-balance tests for code_v2.0/soil_water_bucket.R
# Run from repository root: Rscript tests/test_soil_water_bucket.R

source('code_v2.0/geophys_const.R')
source('code_v2.0/Farquhar_Ball_Berry.R')
source('code_v2.0/settings_soil_water_bucket.R')
source('code_v2.0/soil_water_bucket.R')

# 1. Column classification test (bare, shared_natural, irrigated_skip, isolated_crop):
PFT_df_test = data.frame(
    PFT_number = 0:25,
    PFT_description = c(
        'not_vegetated',
        paste0('nat_veg_', 1:14),
        'c3_crop', 'c3_irrigated',
        'corn', 'irrigated_corn',
        'spring_temperate_cereal', 'irrigated_spring_temperate_cereal',
        'winter_temperate_cereal', 'irrigated_winter_temperate_cereal',
        'soybean', 'irrigated_soybean',
        'rice'
    ),
    crop_type = c(rep('none', 25), 'rice'),
    stringsAsFactors = FALSE
)
pftnum_test = 0:25
irrig_test = ifelse(grepl('irrigated', PFT_df_test$PFT_description), 1, 0)

stopifnot(f_bucket_column_type(1, pftnum_test, PFT_df_test, irrig_test) == 'bare')
for (ip in 2:16) {
    stopifnot(f_bucket_column_type(ip, pftnum_test, PFT_df_test, irrig_test) == 'shared_natural')
}
for (ip in c(17, 19, 21, 23, 25)) {
    stopifnot(f_bucket_column_type(ip, pftnum_test, PFT_df_test, irrig_test) == 'irrigated_skip')
}
for (ip in c(18, 20, 22, 24, 26)) {
    stopifnot(f_bucket_column_type(ip, pftnum_test, PFT_df_test, irrig_test) == 'isolated_crop')
}

# 2. Soil hydraulic limits & texture contrast (sandy vs. clay):
make_clm_props = function(sand, clay, om = 0.02) {
    theta_sat = (1 - om) * (0.489 - 0.00126 * sand) + om * 0.9
    b_psi = (1 - om) * (2.91 + 0.159 * clay) + om * 2.7
    psi_sat = (1 - om) * (-10 * 10^(1.88 - 0.0131 * sand)) + om * (-10.3)
    list(theta_sat = theta_sat, b_psi = b_psi, psi_sat = psi_sat)
}

sand_p = make_clm_props(85, 5)
clay_p = make_clm_props(10, 55)
sp_sand = f_bucket_soil_params(sand_p$theta_sat, sand_p$psi_sat, sand_p$b_psi,
                               sand_p$theta_sat, sand_p$psi_sat, sand_p$b_psi)
sp_clay = f_bucket_soil_params(clay_p$theta_sat, clay_p$psi_sat, clay_p$b_psi,
                               clay_p$theta_sat, clay_p$psi_sat, clay_p$b_psi)

stopifnot(sp_sand$top$theta_res < sp_sand$top$theta_wp,
          sp_sand$top$theta_wp < sp_sand$top$theta_fc,
          sp_sand$top$theta_fc < sp_sand$top$theta_sat)
stopifnot(sp_clay$top$theta_fc > sp_sand$top$theta_fc,
          sp_clay$top$theta_wp > sp_sand$top$theta_wp,
          sp_clay$top$CN2 > sp_sand$top$CN2,
          sp_sand$top$ksat_mm_hr > sp_clay$top$ksat_mm_hr,
          sp_sand$top$drain_frac_1hr > sp_clay$top$drain_frac_1hr)

# Verify 24 hourly free-drainage steps match daily swcon_day analytically:
stopifnot(abs((1 - (1 - sp_sand$top$drain_frac_1hr)^24) - sp_sand$top$swcon_day) < 1e-12)

# 3. Initialization options ('fc', 'MERRA2', numeric):
s_fc = f_bucket_init_state(sp_clay, 'fc')
stopifnot(abs(s_fc$theta_top - sp_clay$top$theta_fc) < 1e-12,
          abs(s_fc$theta_bot - sp_clay$bot$theta_fc) < 1e-12)

s_m2 = f_bucket_init_state(sp_clay, 'MERRA2', gwettop = 0.5, gwetroot = 0.7)
stopifnot(abs(s_m2$theta_top - 0.5 * sp_clay$top$theta_sat) < 1e-12,
          s_m2$theta_bot > s_m2$theta_top)

s_num = f_bucket_init_state(sp_clay, c(0.4, 0.8))
stopifnot(abs(s_num$theta_top - 0.4 * sp_clay$top$theta_sat) < 1e-12,
          abs(s_num$theta_bot - 0.8 * sp_clay$bot$theta_sat) < 1e-12)

# 4. Daily SCS-CN invariance between concentrated hourly rain and uniform daily/24 rain:
rain_conc = c(rep(0, 14), c(16, 20, 12) / 3600, rep(0, 7))   # 48 mm in 3 afternoon hours
rain_unif = rep(48 / 24 / 3600, 24)                          # 48 mm spread evenly over 24 hours
T_warm = rep(298.15, 24)

w_conc = f_bucket_estimate_daily_water_in(rain_conc, NULL, T_warm, SWE_init = 0, dt = 3600)
w_unif = f_bucket_estimate_daily_water_in(rain_unif, NULL, T_warm, SWE_init = 0, dt = 3600)
stopifnot(abs(w_conc - 48) < 1e-10, abs(w_unif - 48) < 1e-10)

fro_conc = f_bucket_daily_runoff_frac(w_conc, s_fc$theta_top, sp_clay, 'SCS_CN')
fro_unif = f_bucket_daily_runoff_frac(w_unif, s_fc$theta_top, sp_clay, 'SCS_CN')
stopifnot(fro_conc > 0, abs(fro_conc - fro_unif) < 1e-12)

# 5. Penman-Monteith sensitivity to g_can (eCO2/drought stomatal closure) & snow suppression:
et_high_gs = f_bucket_ET(g_can = 0.020, g_ah = 0.05, LAI = 4.0, SAI = 0.3,
                         swgdn = 650, T_a = 301.15, e_a = 1800, P_atm = 100000,
                         rho_atm = 1.16, cldtot = 0.2, theta_top = s_fc$theta_top,
                         SWE_mm = 0, root_frac_top = 0.15, wilt_top = 1, wilt_bot = 1,
                         soil_params = sp_clay, dt = 3600)
et_low_gs = f_bucket_ET(g_can = 0.010, g_ah = 0.05, LAI = 4.0, SAI = 0.3,
                        swgdn = 650, T_a = 301.15, e_a = 1800, P_atm = 100000,
                        rho_atm = 1.16, cldtot = 0.2, theta_top = s_fc$theta_top,
                        SWE_mm = 0, root_frac_top = 0.15, wilt_top = 1, wilt_bot = 1,
                        soil_params = sp_clay, dt = 3600)
stopifnot(et_high_gs$T_tot_mm > et_low_gs$T_tot_mm,
          et_low_gs$T_tot_mm > 0,
          abs((et_high_gs$T1_mm + et_high_gs$T2_mm) - et_high_gs$T_tot_mm) < 1e-12)

et_bare_snow = f_bucket_ET(g_can = 0, g_ah = 0.05, LAI = 0, SAI = 0,
                           swgdn = 400, T_a = 274.15, e_a = 500, P_atm = 100000,
                           rho_atm = 1.25, cldtot = 0.3, theta_top = s_fc$theta_top,
                           SWE_mm = 10.0, root_frac_top = 0.15, wilt_top = 1, wilt_bot = 1,
                           soil_params = sp_clay, dt = 3600)
stopifnot(et_bare_snow$T_tot_mm == 0, et_bare_snow$E_soil_mm == 0)

# 6. Strict 60-day (1440-hour) water mass-balance stress test (snow, melt, storm, drought):
loam_p = make_clm_props(35, 25)
sp_loam = f_bucket_soil_params(loam_p$theta_sat, loam_p$psi_sat, loam_p$b_psi,
                               loam_p$theta_sat, loam_p$psi_sat, loam_p$b_psi)
st = f_bucket_init_state(sp_loam, 'fc')
S_init = st$SWE + st$theta_top * sp_loam$top$dz_mm + st$theta_bot * sp_loam$bot$dz_mm

cum_P = 0; cum_Q = 0; cum_E = 0; cum_T = 0; cum_D2 = 0
max_step_err = 0

for (day in 1:60) {
    is_cold = day <= 12
    T_vec = if (is_cold) rep(268.15, 24) else if (day <= 18) rep(279.15, 24) else
            293.15 + 7 * sin((0:23 - 6) * pi / 12)
    P_day_mm = if (day %in% c(4, 9)) 18 else if (day %in% c(22, 45)) 65 else if (day == 55) 12 else 0
    P_vec = rep(P_day_mm / 24 / 3600, 24)

    w_in = f_bucket_estimate_daily_water_in(P_vec, NULL, T_vec, SWE_init = st$SWE, dt = 3600)
    f_ro = f_bucket_daily_runoff_frac(w_in, st$theta_top, sp_loam, 'SCS_CN')
    LAI_day = if (day < 20) 0 else min(5.0, (day - 19) * 0.15)

    for (h in 1:24) {
        res = f_bucket_step(state = st, prec_tot_kgm2s = P_vec[h], prec_sno_kgm2s = NA_real_,
                            T_2m = T_vec[h], dt = 3600, runoff_frac_day = f_ro,
                            soil_params = sp_loam, snow_flag = TRUE, snow_melt_factor = 3.5)
        st = res$state
        max_step_err = max(max_step_err, abs(res$water_balance_error_mm))
        stopifnot(st$theta_top >= sp_loam$top$theta_res - 1e-12,
                  st$theta_top <= sp_loam$top$theta_sat + 1e-12,
                  st$theta_bot >= sp_loam$bot$theta_res - 1e-12,
                  st$theta_bot <= sp_loam$bot$theta_sat + 1e-12,
                  st$SWE >= -1e-12)

        cum_P = cum_P + res$P_tot_mm
        cum_Q = cum_Q + res$Q_surf_mm
        cum_E = cum_E + res$E_act_mm
        cum_T = cum_T + res$T_act_mm
        cum_D2 = cum_D2 + res$D2_mm

        swrad = max(0, 750 * sin((h - 6) * pi / 12))
        wf = f_bucket_wilt_factors(st$theta_top, st$theta_bot, sp_loam,
                                   psi_c = -275000, psi_o = -74000, root_frac_in_top = 0.12)
        g_can_now = if (swrad > 0 && LAI_day > 0) 0.018 * wf$beta_t * (LAI_day / 5) else 0
        et = f_bucket_ET(g_can = g_can_now, g_ah = 0.04, LAI = LAI_day, SAI = 0.1 * LAI_day,
                         swgdn = swrad, T_a = T_vec[h], e_a = 1200, P_atm = 100000,
                         rho_atm = 1.2, cldtot = 0.3, theta_top = st$theta_top,
                         SWE_mm = st$SWE, root_frac_top = 0.12,
                         wilt_top = wf$wilt_top, wilt_bot = wf$wilt_bot,
                         soil_params = sp_loam, dt = 3600)
        st$T1_prev = et$T1_mm
        st$T2_prev = et$T2_mm
        st$E_prev = et$E_soil_mm
    }
    if (day == 10) stopifnot(st$SWE > 15)   # Snow accumulated during freezing period
    if (day == 20) stopifnot(st$SWE == 0)   # Snow completely melted after warming
}

S_final = st$SWE + st$theta_top * sp_loam$top$dz_mm + st$theta_bot * sp_loam$bot$dz_mm
cum_err = (S_final - S_init) - (cum_P - cum_Q - cum_E - cum_T - cum_D2)
stopifnot(max_step_err < 1e-11, abs(cum_err) < 1e-9,
          cum_Q > 0, cum_E > 0, cum_T > 0, cum_D2 > 0)

cat('Soil water bucket physics, snow, SCS-CN daily/24 invariance, and 1440-hr mass balance OK\n')
