################################################################################
### Two-layer cascading (tipping-bucket) soil water model for TEMIR v2.0
################################################################################
#
# Pure-function module loaded only when soil_water_model == 'bucket'.
# Uses TEMIR's two-layer soil geometry (Layer 1: 0-0.05 m; Layer 2: 0.05-1.0 m)
# and Clapp-Hornberger soil parameters (theta_sat, psi_sat, b_psi) to simulate
# volumetric soil water content from precipitation and evapotranspiration.
#
# Column separation rules:
#   - Irrigated PFTs: skipped (beta_t = 1; theoretical unstressed yield).
#   - Managed rainfed crops (PFT_number >= 17 or imported crop_type != 'none'):
#     isolated 2-layer soil column per crop PFT.
#   - Natural / unmanaged rainfed PFTs (PFT_number 1..15):
#     one shared 2-layer natural soil column per grid cell driven by the
#     fraction-weighted average canopy conductance, LAI, SAI, and root uptake.

f_bucket_clamp = function(x, lower, upper) {
    pmin(pmax(x, lower), upper)
}

# Classify which soil-column regime applies to 1-based PFT index ipft:
f_bucket_column_type = function(ipft, pftnum, PFT_df, irrigated) {
    pft_id = pftnum[ipft]
    if (is.na(pft_id) || pft_id == 0) {
        return('bare')
    }
    desc = as.character(PFT_df$PFT_description[ipft])
    irrig_names = c('c3_irrigated',
                    'irrigated_corn',
                    'irrigated_spring_temperate_cereal',
                    'irrigated_winter_temperate_cereal',
                    'irrigated_soybean')
    is_irrig = isTRUE(irrigated[ipft] == 1) || desc %in% irrig_names
    if (is_irrig) {
        return('irrigated_skip')
    }
    has_crop_type = 'crop_type' %in% names(PFT_df) &&
                    !is.na(PFT_df$crop_type[ipft]) &&
                    as.character(PFT_df$crop_type[ipft]) != 'none'
    if (pft_id >= 17 || has_crop_type) {
        return('isolated_crop')
    }
    return('shared_natural')
}

# Derive single-layer bucket hydraulic parameters from Clapp-Hornberger inputs:
f_bucket_layer_params = function(theta_sat, psi_sat, b_psi, dz_mm,
                                 psi_fc_mm = -3365, psi_wp_mm = -153000,
                                 is_top = TRUE,
                                 CN2_override = NA_real_,
                                 drain_frac_hr_override = NA_real_) {
    theta_sat_safe = if (is.finite(theta_sat) && theta_sat > 0.05) theta_sat else 0.45
    psi_sat_safe = if (is.finite(psi_sat) && psi_sat < -1) psi_sat else -200
    b_safe = if (is.finite(b_psi) && b_psi > 0.5) b_psi else 5.0

    # Clapp-Hornberger retention: psi(theta) = psi_sat * (theta / theta_sat)^(-b)
    ratio_fc = max(1.0, psi_fc_mm / psi_sat_safe)
    theta_fc = min(0.98 * theta_sat_safe, theta_sat_safe * (ratio_fc^(-1.0 / b_safe)))

    ratio_wp = max(1.0, psi_wp_mm / psi_sat_safe)
    theta_wp = min(0.90 * theta_fc, theta_sat_safe * (ratio_wp^(-1.0 / b_safe)))

    # Topsoil can dry below wilting point via bare-soil evaporation to air-dry residual;
    # subsoil residual floor prevents unphysical complete desiccation.
    res_mult = if (is_top) 0.25 else 0.50
    theta_res = min(0.80 * theta_wp, max(0.01 * theta_sat_safe, res_mult * theta_wp))

    # Invert effective Cosby et al. (1984) / CLM4.5 texture proxies for K_sat and CN2:
    # Mineral porosity in CLM4.5 is <= 0.489; higher values indicate organic fraction.
    om_est = if (theta_sat_safe > 0.489) {
        f_bucket_clamp((theta_sat_safe - 0.489) / (0.9 - 0.489), 0, 0.95)
    } else {
        0
    }
    psi_min_est = min(-10.3, (psi_sat_safe + 10.3 * om_est) / max(0.05, 1 - om_est))
    b_min_est = max(2.91, (b_safe - 2.7 * om_est) / max(0.05, 1 - om_est))

    sand_est = f_bucket_clamp((1.88 - log10(max(1.03, -psi_min_est / 10.0))) / 0.0131, 0, 100)
    clay_est = f_bucket_clamp((b_min_est - 2.91) / 0.159, 0, 100)
    if (sand_est + clay_est > 100) {
        scale_sc = 100 / (sand_est + clay_est)
        sand_est = sand_est * scale_sc
        clay_est = clay_est * scale_sc
    }

    # Cosby / Lawrence & Slater (2008) saturated hydraulic conductivity (mm hr^-1):
    ksat_min_mm_hr = 3600 * 0.0070556 * (10^(-0.884 + 0.0153 * sand_est))
    ksat_om_mm_hr = 360.0
    ksat_mm_hr = (1 - om_est) * ksat_min_mm_hr + om_est * ksat_om_mm_hr

    # Ritchie / DSSAT daily profile drainage fraction SWCON (day^-1), converted
    # to exact 1-hour step equivalent so 24 hourly steps equal 1 daily step:
    swcon_day = f_bucket_clamp(0.85 - 0.01 * clay_est, 0.15, 0.85)
    drain_frac_1hr = if (is.finite(drain_frac_hr_override)) {
        f_bucket_clamp(drain_frac_hr_override, 1e-4, 1.0)
    } else {
        1.0 - (1.0 - swcon_day)^(1.0 / 24.0)
    }

    # Default AMC-II USDA SCS Curve Number for agricultural / vegetated soils:
    CN2 = if (is.finite(CN2_override)) {
        f_bucket_clamp(CN2_override, 30, 99)
    } else {
        f_bucket_clamp(77 + 0.22 * clay_est - 0.14 * sand_est - 10 * om_est, 62, 91)
    }

    list(
        dz_mm = dz_mm,
        theta_sat = theta_sat_safe,
        psi_sat = psi_sat_safe,
        b_psi = b_safe,
        theta_fc = theta_fc,
        theta_wp = theta_wp,
        theta_res = theta_res,
        W_sat = theta_sat_safe * dz_mm,
        W_fc = theta_fc * dz_mm,
        W_wp = theta_wp * dz_mm,
        W_res = theta_res * dz_mm,
        ksat_mm_hr = ksat_mm_hr,
        swcon_day = swcon_day,
        drain_frac_1hr = drain_frac_1hr,
        CN2 = CN2,
        sand_est = sand_est,
        clay_est = clay_est,
        om_est = om_est
    )
}

# Build combined 2-layer soil parameter structure for a grid cell:
f_bucket_soil_params = function(theta_sat_top, psi_sat_top, b_psi_top,
                                theta_sat_bot, psi_sat_bot, b_psi_bot,
                                theta_sat_bulk = NA_real_,
                                dz_top_mm = 50, dz_bot_mm = 950,
                                psi_fc_mm = -3365, psi_wp_mm = -153000,
                                CN2_override = NA_real_,
                                drain_frac_hr_override = NA_real_) {
    top = f_bucket_layer_params(
        theta_sat = theta_sat_top, psi_sat = psi_sat_top, b_psi = b_psi_top,
        dz_mm = dz_top_mm, psi_fc_mm = psi_fc_mm, psi_wp_mm = psi_wp_mm,
        is_top = TRUE, CN2_override = CN2_override,
        drain_frac_hr_override = drain_frac_hr_override
    )
    bot = f_bucket_layer_params(
        theta_sat = theta_sat_bot, psi_sat = psi_sat_bot, b_psi = b_psi_bot,
        dz_mm = dz_bot_mm, psi_fc_mm = psi_fc_mm, psi_wp_mm = psi_wp_mm,
        is_top = FALSE, CN2_override = CN2_override,
        drain_frac_hr_override = drain_frac_hr_override
    )
    dz_tot = dz_top_mm + dz_bot_mm
    theta_sat_eff = if (is.finite(theta_sat_bulk) && theta_sat_bulk > 0.05) {
        theta_sat_bulk
    } else {
        (top$theta_sat * dz_top_mm + bot$theta_sat * dz_bot_mm) / dz_tot
    }
    list(top = top, bot = bot, dz_tot_mm = dz_tot, theta_sat_bulk = theta_sat_eff)
}

# Initialize a 2-layer bucket state on Day 1 (when continue_flag == FALSE):
f_bucket_init_state = function(soil_params, init_method = 'fc',
                               gwettop = NA_real_, gwetroot = NA_real_) {
    top = soil_params$top
    bot = soil_params$bot

    if (is.character(init_method) && init_method == 'fc') {
        theta_top = top$theta_fc
        theta_bot = bot$theta_fc
    } else if (is.character(init_method) && init_method %in% c('MERRA2', 'map')) {
        if (!is.finite(gwettop) || !is.finite(gwetroot)) {
            stop("bucket_init_method = 'MERRA2' requires finite Day-1 GWETTOP and GWETROOT")
        }
        theta_top = gwettop * top$theta_sat
        f_top = top$dz_mm / soil_params$dz_tot_mm
        f_bot = bot$dz_mm / soil_params$dz_tot_mm
        theta_bot = (soil_params$theta_sat_bulk * gwetroot - theta_top * f_top) / f_bot
    } else if (is.numeric(init_method)) {
        w_top = init_method[1L]
        w_bot = if (length(init_method) >= 2L) init_method[2L] else init_method[1L]
        theta_top = w_top * top$theta_sat
        theta_bot = w_bot * bot$theta_sat
    } else {
        stop('Unsupported bucket_init_method')
    }

    theta_top = f_bucket_clamp(theta_top, top$theta_res, top$theta_sat)
    theta_bot = f_bucket_clamp(theta_bot, bot$theta_res, bot$theta_sat)

    list(
        theta_top = theta_top,
        theta_bot = theta_bot,
        SWE = 0.0,
        T1_prev = 0.0,
        T2_prev = 0.0,
        E_prev = 0.0
    )
}

# Compute daily SCS Curve Number surface runoff fraction from daily liquid water supply:
f_bucket_daily_runoff_frac = function(P_liq_day_mm, theta_top, soil_params,
                                      runoff_method = 'SCS_CN') {
    if (runoff_method == 'sat_excess' || !is.finite(P_liq_day_mm) || P_liq_day_mm <= 0) {
        return(0.0)
    }
    top = soil_params$top
    CN2 = top$CN2
    # Continuous AMC-I to AMC-III scaling based on topsoil wetness above wilting point:
    CN1 = (4.2 * CN2) / (10.0 - 0.058 * CN2)
    CN3 = (23.0 * CN2) / (10.0 + 0.13 * CN2)
    denom = max(1e-6, top$theta_sat - top$theta_wp)
    f_ante = f_bucket_clamp((theta_top - top$theta_wp) / denom, 0.0, 1.0)
    CN = f_bucket_clamp(CN1 + f_ante * (CN3 - CN1), 20.0, 99.5)

    S_mm = max(0.0, 25400.0 / CN - 254.0)
    Ia_mm = 0.2 * S_mm
    if (P_liq_day_mm <= Ia_mm) {
        return(0.0)
    }
    Q_mm = ((P_liq_day_mm - Ia_mm)^2) / (P_liq_day_mm + 0.8 * S_mm)
    f_bucket_clamp(Q_mm / P_liq_day_mm, 0.0, 1.0)
}

# Compute layer-specific Clapp-Hornberger wilting factors consistent with f_water_stress():
f_bucket_wilt_factors = function(theta_top, theta_bot, soil_params,
                                 psi_c, psi_o, root_frac_in_top) {
    top = soil_params$top
    bot = soil_params$bot
    sw_top = max(0.01, theta_top / top$theta_sat)
    sw_bot = max(0.01, theta_bot / bot$theta_sat)

    psi_top = max(psi_c, top$psi_sat * (sw_top^(-top$b_psi)))
    psi_bot = max(psi_c, bot$psi_sat * (sw_bot^(-bot$b_psi)))

    wilt_top = f_bucket_clamp((psi_c - psi_top) / (psi_c - psi_o), 0.0, 1.0)
    wilt_bot = f_bucket_clamp((psi_c - psi_bot) / (psi_c - psi_o), 0.0, 1.0)
    beta_t = wilt_top * root_frac_in_top + wilt_bot * (1.0 - root_frac_in_top)

    list(
        soil_wetness_top = theta_top / top$theta_sat,
        soil_wetness_bottom = theta_bot / bot$theta_sat,
        soil_wetness_root = (theta_top * top$dz_mm + theta_bot * bot$dz_mm) /
                            (soil_params$theta_sat_bulk * soil_params$dz_tot_mm),
        wilt_top = wilt_top,
        wilt_bot = wilt_bot,
        beta_t = beta_t
    )
}

# Estimate net radiation Rn (W m^-2) following FAO-56 (Allen et al., 1998)
# using variables universally available across MERRA-2, FLUXNET, ERA5, and AgMIP:
f_net_radiation_FAO56 = function(swgdn, T_a, e_a, cldtot = NA_real_,
                                 albedo = 0.23, SWE_mm = 0.0) {
    sw_in = if (is.finite(swgdn) && swgdn > 0) swgdn else 0.0
    alb = if (is.finite(albedo)) f_bucket_clamp(albedo, 0.05, 0.85) else 0.23
    if (is.finite(SWE_mm) && SWE_mm > 5.0) {
        alb = max(alb, 0.70)
    }
    R_ns = (1.0 - alb) * sw_in

    sigma_sb = if (exists('sigma_SB', inherits = TRUE)) sigma_SB else 5.670367e-8
    ea_kPa = max(0.0, e_a) * 1e-3
    f_cloud = if (is.finite(cldtot)) {
        f_bucket_clamp(1.0 - 0.70 * f_bucket_clamp(cldtot, 0.0, 1.0), 0.25, 1.0)
    } else {
        0.75
    }
    R_nl = sigma_sb * (T_a^4) * max(0.02, 0.34 - 0.14 * sqrt(ea_kPa)) *
           max(0.05, 1.35 * f_cloud - 0.35)
    R_ns - R_nl
}

# Compute Penman-Monteith canopy transpiration (coupled to g_can) and
# Priestley-Taylor + wetness-throttled bare-soil evaporation over dt (seconds):
f_bucket_ET = function(g_can, g_ah, LAI, SAI = 0.0,
                       swgdn, T_a, e_a, P_atm, rho_atm,
                       cldtot = NA_real_, albedo = 0.23,
                       theta_top, SWE_mm = 0.0,
                       root_frac_top = 0.1, wilt_top = 1.0, wilt_bot = 1.0,
                       soil_params, dt = 3600,
                       w_root1_override = NULL, w_root2_override = NULL) {
    cp_air = if (exists('c_p', inherits = TRUE)) c_p else 1004.64
    lam_vap = if (exists('lambda_vap', inherits = TRUE)) lambda_vap else 2.501e6
    eps_mw = if (exists('M_w', inherits = TRUE) && exists('M_da', inherits = TRUE)) {
        M_w / M_da
    } else {
        0.62197
    }

    # Saturation vapor pressure (Pa) and slope Delta (Pa K^-1):
    e_sat_Pa = f_esat(T_K = T_a, derivative = FALSE)
    Delta_Pa_K = max(1.0, f_esat(T_K = T_a, derivative = TRUE))
    gamma_Pa_K = (cp_air * P_atm) / (eps_mw * lam_vap)
    vpd_Pa = max(0.0, e_sat_Pa - e_a)

    Rn = f_net_radiation_FAO56(swgdn = swgdn, T_a = T_a, e_a = e_a,
                               cldtot = cldtot, albedo = albedo, SWE_mm = SWE_mm)
    Rn_pos = max(0.0, Rn)

    pai = max(0.0, (if (is.finite(LAI)) LAI else 0.0) + (if (is.finite(SAI)) SAI else 0.0))
    f_can = 1.0 - exp(-0.5 * pai)
    Rn_can = f_can * Rn_pos
    # Account for ~10% daytime ground heat flux G on exposed soil radiation:
    Rn_soil = (1.0 - f_can) * Rn_pos * 0.90

    # Root water-uptake weights for Layer 1 and Layer 2:
    w1 = if (!is.null(w_root1_override)) max(0.0, w_root1_override) else max(0.0, root_frac_top * wilt_top)
    w2 = if (!is.null(w_root2_override)) max(0.0, w_root2_override) else max(0.0, (1.0 - root_frac_top) * wilt_bot)
    w_sum = w1 + w2

    # 1. Canopy transpiration via Penman-Monteith (mm over timestep dt):
    g_ah_safe = if (is.finite(g_ah) && g_ah > 1e-5) g_ah else 1e-3
    if (!is.finite(LAI) || LAI <= 1e-6 || !is.finite(g_can) || g_can <= 1e-8 || w_sum <= 1e-12) {
        T_tot_mm = 0.0
        T1_mm = 0.0
        T2_mm = 0.0
    } else {
        LE_transp = (Delta_Pa_K * Rn_can + rho_atm * cp_air * vpd_Pa * g_ah_safe) /
                    (Delta_Pa_K + gamma_Pa_K * (1.0 + g_ah_safe / g_can))
        T_tot_mm = max(0.0, (LE_transp / lam_vap) * dt)
        T1_mm = T_tot_mm * (w1 / w_sum)
        T2_mm = T_tot_mm * (w2 / w_sum)
    }

    # 2. Bare-soil evaporation from Layer 1 only (mm over timestep dt):
    top = soil_params$top
    if (is.finite(SWE_mm) && SWE_mm > 0.5) {
        E_soil_mm = 0.0
    } else {
        LE_pot_soil = 1.26 * (Delta_Pa_K / (Delta_Pa_K + gamma_Pa_K)) * Rn_soil
        E_pot_mm = max(0.0, (LE_pot_soil / lam_vap) * dt)
        evap_denom = max(1e-6, top$theta_fc - top$theta_res)
        beta_evap = f_bucket_clamp((theta_top - top$theta_res) / evap_denom, 0.0, 1.0)
        E_soil_mm = E_pot_mm * beta_evap
    }

    list(
        T_tot_mm = T_tot_mm,
        T1_mm = T1_mm,
        T2_mm = T2_mm,
        E_soil_mm = E_soil_mm,
        Rn = Rn
    )
}

# Advance a 2-layer soil bucket by one timestep dt (seconds) with strict mass conservation:
f_bucket_step = function(state, prec_tot_kgm2s, prec_sno_kgm2s = NA_real_,
                         T_2m, dt = 3600, runoff_frac_day = 0.0,
                         soil_params, snow_flag = TRUE, snow_melt_factor = 3.5) {
    top = soil_params$top
    bot = soil_params$bot
    dt_hr = dt / 3600.0

    W1_old = state$theta_top * top$dz_mm
    W2_old = state$theta_bot * bot$dz_mm
    SWE_old = state$SWE
    S_old = W1_old + W2_old + SWE_old

    # 1. Precipitation and snowpack update (mm):
    P_tot = if (is.finite(prec_tot_kgm2s) && prec_tot_kgm2s > 0) prec_tot_kgm2s * dt else 0.0
    if (snow_flag) {
        if (is.finite(prec_sno_kgm2s) && prec_sno_kgm2s >= 0) {
            P_snow = min(P_tot, prec_sno_kgm2s * dt)
        } else {
            P_snow = if (is.finite(T_2m) && T_2m <= 273.15) P_tot else 0.0
        }
        P_rain = P_tot - P_snow
        SWE_mid = SWE_old + P_snow
        T_above = if (is.finite(T_2m)) max(0.0, T_2m - 273.15) else 0.0
        M_snow = min(SWE_mid, snow_melt_factor * T_above * (dt / 86400.0))
        SWE_new = SWE_mid - M_snow
        W_in = P_rain + M_snow
    } else {
        P_snow = 0.0
        P_rain = P_tot
        M_snow = 0.0
        SWE_new = SWE_old
        W_in = P_tot
    }

    # 2. Direct storm surface runoff (SCS-CN) and infiltration into Layer 1:
    f_ro = f_bucket_clamp(runoff_frac_day, 0.0, 1.0)
    Q_cn = f_ro * W_in
    infil = W_in - Q_cn

    # 3. Apply infiltration and previous-step actual ET extraction:
    W1_a = W1_old + infil
    T1_req = max(0.0, state$T1_prev)
    E_req = max(0.0, state$E_prev)
    T1_act = min(T1_req, max(0.0, W1_a - top$W_res))
    W1_b = W1_a - T1_act
    E_act = min(E_req, max(0.0, W1_b - top$W_res))
    W1_c = W1_b - E_act

    T2_req = max(0.0, state$T2_prev)
    T2_act = min(T2_req, max(0.0, W2_old - bot$W_res))
    W2_a = W2_old - T2_act

    # 4. Cascading gravity drainage and saturation-excess overflow:
    f_drain_top = 1.0 - (1.0 - top$drain_frac_1hr)^dt_hr
    f_drain_bot = 1.0 - (1.0 - bot$drain_frac_1hr)^dt_hr

    # Layer 1 -> Layer 2 drainage:
    grav_1 = max(0.0, min(W1_c, top$W_sat) - top$W_fc)
    over_1 = max(0.0, W1_c - top$W_sat)
    D1_pot = min(max(0.0, W1_c - top$W_fc),
                 min(top$ksat_mm_hr * dt_hr, f_drain_top * grav_1 + over_1))

    # Layer 2 bottom drainage (computed from W2_a + D1_pot so free drainage frees pore space):
    # First check Layer 2 capacity; any water that cannot fit in Layer 2 backs up to Layer 1.
    W2_trial = W2_a + D1_pot
    grav_2_trial = max(0.0, min(W2_trial, bot$W_sat) - bot$W_fc)
    over_2_trial = max(0.0, W2_trial - bot$W_sat)
    D2_trial = min(max(0.0, W2_trial - bot$W_fc),
                   min(bot$ksat_mm_hr * dt_hr, f_drain_bot * grav_2_trial + over_2_trial))

    # Maximum D1 accepted by Layer 2 without exceeding W_sat after D2_trial:
    D1_cap = max(0.0, bot$W_sat + D2_trial - W2_a)
    D1 = min(D1_pot, D1_cap)

    W1_d = W1_c - D1
    Q_sat = max(0.0, W1_d - top$W_sat)
    W1_new = W1_d - Q_sat

    W2_b = W2_a + D1
    grav_2 = max(0.0, min(W2_b, bot$W_sat) - bot$W_fc)
    over_2 = max(0.0, W2_b - bot$W_sat)
    D2 = min(max(0.0, W2_b - bot$W_fc),
             min(bot$ksat_mm_hr * dt_hr, f_drain_bot * grav_2 + over_2))
    # Any residual above W_sat,2 (if ksat_bot limited) overflows to surface runoff:
    W2_c = W2_b - D2
    Q_sat_2 = max(0.0, W2_c - bot$W_sat)
    W2_new = W2_c - Q_sat_2

    Q_surf = Q_cn + Q_sat + Q_sat_2
    T_act = T1_act + T2_act

    S_new = W1_new + W2_new + SWE_new
    water_bal_err = (S_new - S_old) - (P_tot - Q_surf - E_act - T_act - D2)

    next_state = list(
        theta_top = W1_new / top$dz_mm,
        theta_bot = W2_new / bot$dz_mm,
        SWE = SWE_new,
        T1_prev = 0.0,
        T2_prev = 0.0,
        E_prev = 0.0
    )

    list(
        state = next_state,
        P_tot_mm = P_tot,
        P_snow_mm = P_snow,
        M_snow_mm = M_snow,
        W_in_mm = W_in,
        infil_mm = infil,
        Q_surf_mm = Q_surf,
        D1_mm = D1,
        D2_mm = D2,
        T1_act_mm = T1_act,
        T2_act_mm = T2_act,
        T_act_mm = T_act,
        E_act_mm = E_act,
        water_balance_error_mm = water_bal_err
    )
}

# Helper to estimate daily total liquid water input (rain + snowmelt, mm) across 24 hours
# so SCS Curve Number computes a single consistent daily runoff fraction at h == 1:
f_bucket_estimate_daily_water_in = function(prec_tot_vec, prec_sno_vec = NULL,
                                            T_2m_vec, SWE_init = 0.0, dt = 3600,
                                            snow_flag = TRUE, snow_melt_factor = 3.5) {
    n_hr = length(prec_tot_vec)
    swe = SWE_init
    w_in_day = 0.0
    for (hh in seq_len(n_hr)) {
        p_tot = if (is.finite(prec_tot_vec[hh]) && prec_tot_vec[hh] > 0) prec_tot_vec[hh] * dt else 0.0
        if (snow_flag) {
            p_sno_raw = if (!is.null(prec_sno_vec) && length(prec_sno_vec) >= hh) prec_sno_vec[hh] else NA_real_
            if (is.finite(p_sno_raw) && p_sno_raw >= 0) {
                p_sno = min(p_tot, p_sno_raw * dt)
            } else {
                p_sno = if (is.finite(T_2m_vec[hh]) && T_2m_vec[hh] <= 273.15) p_tot else 0.0
            }
            p_rain = p_tot - p_sno
            swe = swe + p_sno
            t_abv = if (is.finite(T_2m_vec[hh])) max(0.0, T_2m_vec[hh] - 273.15) else 0.0
            melt = min(swe, snow_melt_factor * t_abv * (dt / 86400.0))
            swe = swe - melt
            w_in_day = w_in_day + p_rain + melt
        } else {
            w_in_day = w_in_day + p_tot
        }
    }
    w_in_day
}
