###############################################################################
### Module for the main simulation function to loop over lon and lat
### Including a function to reshape history data into gridded format
###############################################################################

###############################################################################

# Both functions require access to variables in the global environment.

###############################################################################

# Conduct hourly simulation for one single day, looping over i (global longitude index) and j (global latitude index):

f_simulate_ij = function(IJ) {
    # "IJ = c(i, j)" is a 2-element vector containing the global lon ("i") and lat ("j") index.
    # It requires variables and parameters defined in the global environment.
    # When the list of c(i, j) is defined, oceanic and permanently glacial grid cells are already excluded.
    
    # Track whether dynamic two-layer soil water bucket simulation is active:
    bucket_active_flag = exists('soil_water_model') && identical(soil_water_model, 'bucket')

    # Redefine new history outputs within function:
    for (ivar in seq_along(var_name$variable_name)) {
        current_var = var_name$variable_name[ivar]
        if (var_name$res_level[ivar] == 'PFT') {
            assign(x = paste0(current_var, '_PFT_hist_ijd'), value = array(NA, dim = c(length(pftname), 24/dt_hr)))
        } else if (var_name$res_level[ivar] == 'grid') {
            assign(x = paste0(current_var, '_hist_ijd'), value =  array(NA, dim = 24/dt_hr))
        } else if (var_name$res_level[ivar] == 'PFT_daily') {
            assign(x = paste0(current_var, '_PFT_hist_ijd'), value = array(NA, dim = length(pftname)))
        }
    }; rm(current_var, ivar)
    
    # Redefine new history outputs within function if not existent for next simulation step:
    if (O3_damage_flag) {
        for (out_var in c('CUO_sun_PFT_hist_ijd', 'CUO_sha_PFT_hist_ijd', 'CUO_can_PFT_hist_ijd')) {
            assign(x = out_var, value = array(NA, dim = c(length(pftname), 24/dt_hr)))
        }
        rm(out_var)
    }
    
    # Redefine new history output for temp_data for crop simulation
    if (biogeochem_flag) {
        # Separate per-PFT state collector: loading prior-day checkpoints later
        # in this function must not overwrite states already updated today.
        winter_wheat_state_next = vector('list', length(pftname))
        BGC_temp_var_vec = c('LAI_PFT_hist_ijd', 'SAI_PFT_hist_ijd', 'htop_PFT_hist_ijd',
                             'leafC_PFT_hist_ijd', 
                             'livestemC_PFT_hist_ijd', 'livestemC_resv_PFT_hist_ijd', 'deadstemC_PFT_hist_ijd', 
                             'finerootC_PFT_hist_ijd', 'livecoarserootC_PFT_hist_ijd', 'deadcoarserootC_PFT_hist_ijd', 
                             'grainC_PFT_hist_ijd',
                             'GDDT2m_PFT_hist_ijd', 'GDDTsoil_PFT_hist_ijd', 'GDDmat_PFT_hist_ijd', 'GDDemer_PFT_hist_ijd', 'GDDrepr_PFT_hist_ijd',
                             'crop_live_flag_PFT_hist_ijd', 'crop_plant_flag_PFT_hist_ijd', 'leaf_emergence_flag_PFT_hist_ijd', 'grain_fill_flag_PFT_hist_ijd', 'harvest_flag_PFT_hist_ijd', 'peak_LAI_flag_PFT_hist_ijd',
                             'day_of_planting_PFT_hist_ijd', 'day_of_grain_filling_PFT_hist_ijd', 'day_of_harvesting_PFT_hist_ijd', 'day_since_crop_senescence_PFT_hist_ijd',
                             'astem_PFT_hist_ijd', 'aleaf_PFT_hist_ijd', 'astem_leafem_PFT_hist_ijd', 'aleaf_leafem_PFT_hist_ijd')
        
        for (out_var in BGC_temp_var_vec) {
            if (!exists(out_var)) {
                # All these variables are calculated daily, no hourly dimension
                assign(x = out_var, value = array(NA, dim = c(length(pftname))))
            }
        }
    }
    
    #############################################################################
    
    # Indices for lon/lat:
    i = IJ[1]
    j = IJ[2]
    
    if (nchar(i) > 3) stop('Max i >= 1000!')
    i_str = paste0(paste0(rep(0, 3 - nchar(i)), collapse = ''), i)
    if (nchar(j) > 3) stop('Max j >= 1000!')
    j_str = paste0(paste0(rep(0, 3 - nchar(j)), collapse = ''), j)
    
    # Longitude (rad):
    lon_rad = lon[i]/180*pi
    # Latitude (rad):
    lat_rad = lat[j]/180*pi
    
    # Geopotential height of surface (m): 
    if (FLUXNET_flag) {
        site_info = if (file.exists(paste0(FLUXNET_dir, 'FLUXNET_site_info.xlsx'))) read_excel(path = paste0(FLUXNET_dir, 'FLUXNET_site_info.xlsx')) else read_excel(path = paste0(FLUXNET_dir, 'FLUXNET_site_info.xlsx'))
        site_ind = match(FLUXNET_site_id, site_info$SITE_ID)
        Z_surf = as.double(unname(site_info[site_ind,"LOCATION_ELEV"]))
        rm(site_info, site_ind)
        # if elevation is not provided by FLUXNET then uses geopotential height of surface (m) as replacement
        if (is.na(Z_surf)) Z_surf = PHIS[i,j]/g_E
    } else {
        Z_surf = PHIS[i,j]/g_E
    }
    
    # Daily mean 2m air and soil temperature (K):
    T_daily = mean(T2M[i,j,], na.rm = TRUE) 
    Tmin_daily = min(T2M[i,j,], na.rm = TRUE)
    
    
    if (biogeochem_flag) {
        if (T_soil_source %in% c('MERRA2', 'custom-map')) {
            # Currently only using the shallowest layer of TSOIL for calculating mean soil temperature
            T_soil_daily =  mean(TSOIL1[i,j,], na.rm = TRUE) 
        }
    }
    
    # 10-day mean air temperature (K) to calculate temperature acclimation:
    acclimation_flag = ((d > 10) | continue_flag)
    if (acclimation_flag) {
        # Daily mean temperature of the past 10 days:
        T_daily_last10d = rep(NaN, times = 10)
        T_dailymin_last10d = rep(NaN, times = 10)
        for (d_prev in 10:1) {
            # Date of d_prev days before current date:
            previous_date = to.yyyymmdd(from.yyyymmdd(current_date) - d_prev*24)
            filename = paste0(simulation_dir, 'temp_data/temp_', as.character(previous_date), '/temp_i', i_str, '_j', j_str, '.RData')
            load(filename)
            T_daily_last10d[11 - d_prev] = T_daily_ijd
            T_dailymin_last10d[11 - d_prev] = T_dailymin_ijd
        }
        # 10-day mean air temperature (K):
        T_10d = mean(T_daily_last10d, na.rm = TRUE)
        Tmin_10d = mean(T_dailymin_last10d, na.rm = TRUE)
    } else {
        # 10-day mean air temperature (K):
        T_10d = T_daily
        Tmin_10d = Tmin_daily
    }
    # Soil parameters:
    # Soil parameters from CLM land surface data (default)
    # Saturated soil matric potential for bulk root zone (mm):
    psi_sat = psi_sat_bulk[i,j]
    # Saturated volumetric water content for bulk root zone (fraction):
    theta_sat = theta_sat_bulk[i,j]
    # Clapp and Homberger parameter for bulk root zone:
    b_psi = b_psi_bulk[i,j]
    # Saturated soil matric potential at top soil layer (mm):
    psi_sat_top = psi_sat_bulk_top[i,j]
    # Saturated volumetric water content at top soil layer (fraction):
    theta_sat_top = theta_sat_bulk_top[i,j]
    # Clapp and Homberger parameter at top soil layer (mm):
    b_psi_top = b_psi_bulk_top[i,j]
    # Saturated soil matric potential in bottom soil layer (mm):
    psi_sat_bottom = psi_sat_bulk_bottom[i,j]
    # Saturated volumetric water content in bottom soil layer (fraction):
    theta_sat_bottom = theta_sat_bulk_bottom[i,j]
    # Clapp and Homberger parameter in bottom soil layer:
    b_psi_bottom = b_psi_bulk_bottom[i,j]
    
    
    # Jacky: handle soil albedo later, not relevant to the simulation
    # Soil albedo for PAR for dry and saturated soil:
    # 3rd dim of "soil albedo" = [dry (visible), dry (Near IR), saturated (visible), saturated (Near IR)]
    alpha_soil_dry = soil_albedo[i,j,1]
    alpha_soil_sat = soil_albedo[i,j,3]
    
    # Other model parameters:
    met_cond_flag = TRUE
    colimit_flag = TRUE

    # Initialize two-layer soil water bucket parameters and prior-day checkpoints:
    if (bucket_active_flag) {
        dz_top_mm_bucket = (if (exists('z1_TEMIR')) z1_TEMIR else 0.05) * 1000
        dz_bot_mm_bucket = ((if (exists('z2_TEMIR')) z2_TEMIR else 1.0) -
                            (if (exists('z1_TEMIR')) z1_TEMIR else 0.05)) * 1000
        cell_bucket_soil_params = f_bucket_soil_params(
            theta_sat_top = theta_sat_top, psi_sat_top = psi_sat_top, b_psi_top = b_psi_top,
            theta_sat_bot = theta_sat_bottom, psi_sat_bot = psi_sat_bottom, b_psi_bot = b_psi_bottom,
            theta_sat_bulk = theta_sat,
            dz_top_mm = dz_top_mm_bucket, dz_bot_mm = dz_bot_mm_bucket,
            psi_fc_mm = if (exists('bucket_psi_fc_mm')) bucket_psi_fc_mm else -3365,
            psi_wp_mm = if (exists('bucket_psi_wp_mm')) bucket_psi_wp_mm else -153000,
            CN2_override = if (exists('bucket_CN2_override')) bucket_CN2_override else NA_real_,
            drain_frac_hr_override = if (exists('bucket_drain_frac_hr')) bucket_drain_frac_hr else NA_real_
        )

        bucket_nat_state_prev = NULL
        bucket_nat_ET_prev_day = NULL
        bucket_crop_state_prev = vector('list', length(pftname))
        bucket_nat_state_next = NULL
        bucket_nat_ET_next_day = NULL
        bucket_crop_state_next = vector('list', length(pftname))

        if (d > 1 || continue_flag) {
            prev_date_bucket = to.yyyymmdd(from.yyyymmdd(current_date) - 24)
            ckpt_prefix = if (exists('simulation_dir') && nzchar(simulation_dir)) simulation_dir else ''
            bucket_ckpt_file = paste0(ckpt_prefix, 'temp_data/temp_', as.character(prev_date_bucket),
                                      '/temp_i', i_str, '_j', j_str, '.RData')
            bucket_ckpt_env = new.env(parent = emptyenv())
            load(bucket_ckpt_file, envir = bucket_ckpt_env)
            if (exists('bucket_nat_state_lasthd_ijd', envir = bucket_ckpt_env, inherits = FALSE)) {
                bucket_nat_state_prev = bucket_ckpt_env$bucket_nat_state_lasthd_ijd
            }
            if (exists('bucket_nat_ET_day_lasthd_ijd', envir = bucket_ckpt_env, inherits = FALSE)) {
                bucket_nat_ET_prev_day = bucket_ckpt_env$bucket_nat_ET_day_lasthd_ijd
            }
            if (exists('bucket_crop_state_PFT_lasthd_ijd', envir = bucket_ckpt_env, inherits = FALSE) &&
                !is.null(bucket_ckpt_env$bucket_crop_state_PFT_lasthd_ijd)) {
                prev_list = bucket_ckpt_env$bucket_crop_state_PFT_lasthd_ijd
                n_copy = min(length(prev_list), length(bucket_crop_state_prev))
                if (n_copy > 0L) bucket_crop_state_prev[seq_len(n_copy)] = prev_list[seq_len(n_copy)]
            }
            rm(bucket_ckpt_env, prev_date_bucket, ckpt_prefix, bucket_ckpt_file)
        }

        use_site_gauge_precip = single_site_flag && use_site_obs_flag &&
            (FLUXNET_flag || (using_site_met_flag &&
                              exists('replaced_map_precip_flag') && replaced_map_precip_flag))
        n_step_day = 24 / dt_hr
        cell_prec_tot_vec = as.numeric(PRECTOT[i, j, seq_len(n_step_day)])
        cell_prec_sno_vec = if (!use_site_gauge_precip && exists('PRECSNO')) {
            as.numeric(PRECSNO[i, j, seq_len(n_step_day)])
        } else {
            rep(NA_real_, n_step_day)
        }
        cell_T2m_vec = as.numeric(T2M[i, j, seq_len(n_step_day)])
        bucket_snow_on = if (exists('bucket_snow_flag')) bucket_snow_flag else TRUE
        bucket_melt_fac = if (exists('bucket_snow_melt_factor')) bucket_snow_melt_factor else 3.5
        bucket_init_opt = if (exists('bucket_init_method')) bucket_init_method else 'fc'
        bucket_ro_opt = if (exists('bucket_runoff_method')) bucket_runoff_method else 'SCS_CN'
        gwettop_init = if (exists('GWETTOP')) GWETTOP[i, j, 1] else NA_real_
        gwetroot_init = if (exists('GWETROOT')) GWETROOT[i, j, 1] else NA_real_

        candidate_nat_ipfts = Filter(
            function(p) f_bucket_column_type(p, pftnum, PFT_df, irrigated) == 'shared_natural',
            sim_PFT + 1
        )
        active_nat_ipfts = integer()
        nat_rec = list()
        if (length(candidate_nat_ipfts) > 0L) {
            bucket_nat_state_start = if (!is.null(bucket_nat_state_prev)) {
                bucket_nat_state_prev
            } else {
                f_bucket_init_state(cell_bucket_soil_params, init_method = bucket_init_opt,
                                    gwettop = gwettop_init, gwetroot = gwetroot_init)
            }
            nat_w_in_day = f_bucket_estimate_daily_water_in(
                prec_tot_vec = cell_prec_tot_vec, prec_sno_vec = cell_prec_sno_vec,
                T_2m_vec = cell_T2m_vec, SWE_init = bucket_nat_state_start$SWE,
                dt = dt, snow_flag = bucket_snow_on, snow_melt_factor = bucket_melt_fac
            )
            nat_f_ro_day = f_bucket_daily_runoff_frac(
                P_liq_day_mm = nat_w_in_day, theta_top = bucket_nat_state_start$theta_top,
                soil_params = cell_bucket_soil_params, runoff_method = bucket_ro_opt
            )
            if (length(candidate_nat_ipfts) >= 2L) {
                nat_preview_states = vector('list', n_step_day)
                preview_cur = bucket_nat_state_start
                for (hh in seq_len(n_step_day)) {
                    if (!is.null(bucket_nat_ET_prev_day) && hh > 1L) {
                        preview_cur$T1_prev = bucket_nat_ET_prev_day$T1[hh - 1L]
                        preview_cur$T2_prev = bucket_nat_ET_prev_day$T2[hh - 1L]
                        preview_cur$E_prev = bucket_nat_ET_prev_day$E[hh - 1L]
                    }
                    p_step = f_bucket_step(
                        state = preview_cur,
                        prec_tot_kgm2s = cell_prec_tot_vec[hh],
                        prec_sno_kgm2s = cell_prec_sno_vec[hh],
                        T_2m = cell_T2m_vec[hh], dt = dt,
                        runoff_frac_day = nat_f_ro_day,
                        soil_params = cell_bucket_soil_params,
                        snow_flag = bucket_snow_on, snow_melt_factor = bucket_melt_fac
                    )
                    preview_cur = p_step$state
                    nat_preview_states[[hh]] = preview_cur
                }
                rm(preview_cur, p_step, hh)
            }
        }
    }
    
    #############################################################################
    
    success = FALSE
    
    # PFT-specific parameters:
    for (ipft in (sim_PFT + 1)) { # + 1 to shift counter bare land into the index
        
        if (!biogeochem_flag) {
            # Prescribed leaf area index (m^2 m^-2):
            if (leap & as.numeric(MM) > 2) n_PAI = n_day_whole - 1 else n_PAI = n_day_whole
            LAI = LAI_day_PFT[i,j,ipft,n_PAI]
        } else {
            # Modelled leaf and stem area index (m^2 m^-2)
            if (d == 1 && !continue_flag) {
                # Initialize values of LAI and SAI from initial_data for the first day of the simulation
                LAI = LAI_initial_map[i,j,ipft]
                SAI = SAI_initial_map[i,j,ipft]
            } else {
                # Reading LAI and SAI of the last modelled day from temp_data
                prev_date = to.yyyymmdd(from.yyyymmdd(current_date) - 24)
                # filename = paste0(sim_dir,'temp_data/temp_',prev_date,'/temp_i',i_str,'_j', j_str, '.RData')
                filename = paste0('temp_data/temp_',prev_date,'/temp_i',i_str,'_j', j_str, '.RData')
                if (single_site_flag) print(paste0("Loading ", filename))
                load(filename)
                
                LAI = tlai_PFT_lasthd_ijd[ipft]
                SAI = tsai_PFT_lasthd_ijd[ipft]
            }
            
            # Replacing LAI value from with measurements (single-site single-PFT simulation) for photosynthesis calculation.
            # The output LAI value is still updated at plant_physiology.R
            if (single_site_flag && use_site_obs_flag && using_site_LAI_flag) {
                LAI = LAI_today
            }
        }
        
        # Custom mapped PFTs run wherever their fraction is positive; other
        # PFTs retain TEMIR's existing minimum-fraction gate.
        custom_PFT_frac_mapped = PFT_frac_method == 'custom-map' &&
                                 ipft %in% custom_PFT_frac_ipft
        PFT_frac_min = if (biogeochem_flag) PFT_frac_threshold else 0.01
        low_PFT_frac = if (custom_PFT_frac_mapped) {
            PFT_frac[i,j,ipft] <= 0
        } else {
            PFT_frac[i,j,ipft] < PFT_frac_min
        }
        
        if ((LAI < 0.01 && !biogeochem_flag) | low_PFT_frac) {
            # Too little vegetation. Skip current PFT calculations.
            if (single_site_flag && d == 1) {
                print(paste0("Skip calculation for ipft = ", ipft, " - ", pftname[ipft], ' % converage at the grid cell = ', signif(PFT_frac[i,j,ipft]*100, digits = 3)))
                threshold_setting = if (custom_PFT_frac_mapped) {
                    'provide a positive custom PFT fraction (and nonzero LAI if biogeochemistry is disabled)'
                } else {
                    'adjust PFT_frac_threshold in input_TEMIR_crop_extension.R'
                }
                print(paste0('To simulate ', pftname[ipft], ', ', threshold_setting))
            }
            next
            
        } else {
            if (!biogeochem_flag) {
                # Leaf area index range (m^2 m^-2) (shsun)
                LAI_min = min(LAI_day_PFT[i,j,ipft,], na.rm = TRUE)
                LAI_max = max(LAI_day_PFT[i,j,ipft,], na.rm = TRUE)
                
                # Stem area index (m^2 m^-2):
                SAI = SAI_day_PFT[i,j,ipft,n_PAI]
                # Consider LAI only?
                # SAI = 0
                
                # Leaf area index of previous day (m^2 m^-2):
                if (n_PAI == 1) LAI_prev_day = LAI_day_PFT[i,j,ipft,365] else LAI_prev_day = LAI_day_PFT[i,j,ipft,n_PAI - 1]
            }
            
            # PFT-level displacement height and roughness length (not used in the current version):
            # Canopy height (m):
            # Needed for dry deposition calculation?
            z_can = htop[ipft]
            # z_can = 5
            
            # # Fractional weight (0-1):
            # V_fw = (1 - exp(-min(c((LAI + SAI), 2), na.rm=TRUE)))/(1 - exp(-2))
            # # PFT-level displacement height (m):
            # z_disp = htop[ipft]*displar[ipft]*V_fw
            # # PFT-level roughness length for momentum (m):
            # z_0m = exp(V_fw*log(htop[ipft]*z0mr[ipft]) + (1 - V_fw)*log(0.01))
            # # 0.01 is z_0m for soil, glacier and wetland. For snow-covered surface it should be 0.0024.
            # # Roughness lengths for heat and water vapor are assumed the same.
            
            #######################################################################
            
            # Photosynthetic and canopy radiative parameters:
            # C3 or C4 plant?
            C3_plant_flag = (c3psn[ipft] == 1)
            # Plant group:
            plant_group = plantgroup[ipft]
            # Evergreen?
            evergreen_flag = (evergreen[ipft] == 1)
            # Characteristic leaf dimension (m):
            d_leaf = dleaf[ipft]
            # Maximum rate of carboxylation at top of canopy at 25 degC (umol CO2 m^-2 s^-1):
            V_cmax25_0 = vcmax25top[ipft]
            # Leaf nitrogen concentration at top of canopy (g N m^-2 leaf area):
            leaf_N_conc = lnctop[ipft]
            # Soil matric potential when stomata are fully closed (mm):
            psi_c = smpsc[ipft]
            # Soil matric potential when stomata are fully opened (mm):
            psi_o = smpso[ipft]
            # Leaf longevity (yr):
            leaflong = leaf_long[ipft]
            # Leaf orientation:
            x_l = xl[ipft]
            # Leaf reflectance for PAR:
            alpha_leaf = rholvis[ipft]
            # Stem reflectance for PAR:
            alpha_stem = rhosvis[ipft]
            # Leaf transmittance for PAR:
            tau_leaf = taulvis[ipft]
            # Stem transmittance for PAR:
            tau_stem = tausvis[ipft]
            # Medlyn model parameter:
            g1_med = g1_med_table[ipft]
            # Fraction of roots in top soil layer:
            root_frac_in_top = fraction_in_top[ipft]
            
            # Additional PFT-specific parameters used in crop simulations
            if (biogeochem_flag) {
                # Flags for differentiating the parameters for crops planting season and phenology
                at_NH_flag = ifelse(test = lat[j] >= 0, yes = TRUE, no = FALSE)
                at_tropical_flag = ifelse(test = lat[j] < 30 & lat[j] > -30, yes = TRUE, no = FALSE)
                
                # Note:
                # C3 unmanaged rainfed/irrigated crops (ipft == 16:17) are belong to both stress deciduous and crop PFT, but the phenology is based on stress deciduous PFT 
                
                # Leaf allocation coefficient parameter for crops
                a_leaf_final = aleaff[ipft]
                a_leaf_alloc_power = allconsl[ipft]
                b_factor = bfact[ipft]
                a_leaf_base = fleafi[ipft]
                # Stem allocation coefficient parameter for crops
                a_stem_final = astemf[ipft]
                a_stem_alloc_power = allconss[ipft]
                GDD_decline_factor = declfact[ipft]
                # Root allocation coefficient parameter for crops
                a_root_initial = arooti[ipft]
                a_root_final = arootf[ipft]
                # Allocation ratio of coarse root : live stem
                allocRatio_croot.stem = croot_stem[ipft]
                # Crops (0 = non-crop; 1 = crop):
                crop_flag = crop[ipft]
                # Managed crops (i.e., excluding C3 generic crops):
                maize_flag = if (any(PFT_df$PFT_description[ipft] == c('corn', 'irrigated_corn'))) 1 else 0
                springwheat_flag = if (any(PFT_df$PFT_description[ipft] == c('spring_temperate_cereal', 'irrigated_spring_temperate_cereal'))) 1 else 0
                winterwheat_flag = if (any(PFT_df$PFT_description[ipft] == c('winter_temperate_cereal', 'irrigated_winter_temperate_cereal'))) 1 else 0
                soybean_flag = if (any(PFT_df$PFT_description[ipft] == c('soybean', 'irrigated_soybean'))) 1 else 0
                # Imported varieties declare their type instead of reserving IDs.
                # isTRUE also handles older cases without a crop_type column.
                maize_flag = maize_flag || isTRUE(PFT_df$crop_type[ipft] == 'maize')
                springwheat_flag = springwheat_flag || isTRUE(PFT_df$crop_type[ipft] == 'springwheat')
                winterwheat_flag = winterwheat_flag || isTRUE(PFT_df$crop_type[ipft] == 'winterwheat')
                soybean_flag = soybean_flag || isTRUE(PFT_df$crop_type[ipft] == 'soybean')
                rice_flag = isTRUE(PFT_df$crop_type[ipft] == 'rice')
                managed_crop_flag = maize_flag || springwheat_flag || winterwheat_flag || soybean_flag || rice_flag
                # Stress deciduous PFT:
                stress_decid_flag = (stress_decid[ipft] == 1)
                # Woody life form (0 = non-woody; 1 = woody):
                woody_flag = (woody[ipft] == 1)
                # Seasonal deciduous PFT:
                season_decid_flag = (season_decid[ipft] == 1)
                # Shrub PFT
                shrub_flag = if (any(PFT_df$PFT_description[ipft] == c('broadleaf_evergreen_shrub', 'broadleaf_deciduous_temperate_shrub', 'broadleaf_deciduous_boreal_shrub'))) 1 else 0
                # Base temperature of the accumulation of GDD for crops
                # Tropical maize/soybean: GDD_base_T = 10; 'Tropical' wheat: GDD_base_T = 12 - 0.4 * abs(lat)
                # TODO: double check 'spring_temperate_cereal' == CLM5 tropical wheat parameter-wise? 
                GDD_base_T = baset[ipft]
                if (at_tropical_flag && (maize_flag || soybean_flag)) GDD_base_T = 10
                if (at_tropical_flag && springwheat_flag) GDD_base_T = 12 - 0.4*abs(lat[j])
                # C:N ratio of dead wood
                deadwd_cn = deadwdcn[ipft]
                # Through canopy (projected area basis) dSLA/dLAI (m^2 gC^-1):
                dsla_dlai = dsladlai[ipft]
                # Allocation flag to storage pools (deciduous) or display pools (evergreen and crops)
                f_cur = fcur[ipft]
                # C:N ratio of fine root during reproductive stage for crops
                froot_cn_final = ffrootcn[ipft]
                # C:N ratio of leaf during reproductive stage for crops
                leaf_cn_final = fleafcn[ipft]
                # Allocation flag to wood
                alloc_livewood = flivewd[ipft]
                # C:N ratio of fine root
                froot_cn = frootcn[ipft]
                # Allocation ratio of fine root : leaf
                allocRatio_froot.leaf = froot_leaf[ipft]
                # C:N ratio of live stem during reproductive stage
                stem_cn_final = fstemcn[ipft]
                # C:N ratio of grain
                grain_cn = graincn[ipft]
                # % of GDD_mat to reach reproductive stage
                # Note that this parameters for temperate soybean is changed from 0.7 in CLM4.5 to 0.5 in CLM5 according to the technical note. Here we adopt the parameter in CLM5
                repr_GDDfraction = grnfill[ipft]
                if (at_tropical_flag && (maize_flag || soybean_flag)) repr_GDDfraction = 0.5
                # Maximum GDD_mat allowed for crops
                GDDmat_max = hybgdd[ipft]
                if (at_tropical_flag && soybean_flag) GDDmat_max = 2100
                # Prescribed maximum LAI allowed for crops
                LAI_max = laimx[ipft]
                # C:N ratio of leaf
                leaf_cn = leafcn[ipft]
                # % of GDD_mat to reach vegetative stage
                emer_GDDfraction = lfemerg[ipft]
                # C:N ratio of leaf litter
                leafLitter_cn = lflitcn[ipft]
                # C:N ratio of live wood
                liveWood_cn = livewdcn[ipft]
                # Daily min planting temperature requirement (K)
                min_T_planting_req = min_planting_temp[ipft]
                if (at_tropical_flag && (maize_flag || soybean_flag)) min_T_planting_req = 283.15
                # Maximum growing season length allowed
                crop_season_length_max = mxmat[ipft]
                if (at_tropical_flag && maize_flag) crop_season_length_max = 160
                # Maximum increase in GDD_T2m per day
                GDDT2m_change_max = mxtmp[ipft]
                # Daily average planting temperature requirement (K)
                avg_T_planting_req = planting_temp[ipft]; if (at_tropical_flag && (maize_flag || soybean_flag)) {avg_T_planting_req = 294.15}
                # Root fraction for the calculation of maintenance respiration (calculated from soil temperature measurement depth from a map source)
                root_frac_map_Tsoil_pft = if (length(map_TS_meas_depth) > 1) {root_frac_map_Tsoil[ipft,]} else {1}
                # Root fraction calculated from soil temperature measurements depth from a site source
                if (single_site_flag && use_site_obs_flag && using_site_met_flag && any(replace_TS_flag_array)) {
                    # dimension (pft, #soil layer)
                    root_frac_site_Tsoil_pft = if (length(site_TS_meas_depth) > 1) {root_frac_site_Tsoil[ipft,]} else {1}
                }
                # Specific leaf area (SLA) at top of canopy (projected area basis) (m^2 gC^-1):
                sla_top = slatop[ipft]
                # Allocation ratio of live stem : leaf
                allocRatio_stem.leaf = stem_leaf[ipft]
                # Maximum canopy height for crops:
                ztopmax = ztopmx[ipft]; if (at_tropical_flag && any(ipft == c(24,25))) {ztopmax = 1}
                # CLM4.5 planting period for crops
                # Not sure if the phenology in the SH tropical region in CLM5 is also 6 month later than the NH counterpart. Here we assume yes at the time being.
                earliest_planting_doy_NH = earliest_planting_jday_possible_NH[ipft]; if (at_tropical_flag) {if (maize_flag) {earliest_planting_doy_NH = 79} else if (soybean_flag) {earliest_planting_doy_NH = 105}}
                latest_planting_doy_NH = latest_planting_jday_possible_NH[ipft]; if (at_tropical_flag) {if (maize_flag) {latest_planting_doy_NH = 105} else if (soybean_flag) {latest_planting_doy_NH = 181}}
                earliest_planting_doy_SH = earliest_planting_jday_possible_SH[ipft]; if (at_tropical_flag) {if (maize_flag) {earliest_planting_doy_SH = 263} else if (soybean_flag) {earliest_planting_doy_SH = 288}}
                latest_planting_doy_SH = latest_planting_jday_possible_SH[ipft]; if (at_tropical_flag) {if (maize_flag) {latest_planting_doy_SH = 288} else if (soybean_flag) {latest_planting_doy_SH = 365}}
            }
            
            # Read custom phenology for this PFT and grid cell.
            if (biogeochem_flag) {
                GDDmat_map_value = GDDrepr_map_value = GDDemer_map_value = NA_real_
                if (managed_crop_flag &&
                    any(c(crop_planting_date_method, GDDmat_method,
                          GDDrepr_method, GDDemer_method) == 'prescribed-map')) {
                    custom_cell = f_custom_crop_phenology_cell(
                        custom_phenology_map, i, j, pftnum[ipft],
                        required_fields = required_custom_fields
                    )
                    if (crop_planting_date_method == 'prescribed-map') {
                        prescribed_planting_date = custom_cell$planting_date
                    }
                    GDDmat_map_value = custom_cell$GDDmat
                    GDDrepr_map_value = custom_cell$GDDrepr
                    GDDemer_map_value = custom_cell$GDDemer
                }
                if (GDDmat_method == 'CLM4.5') {
                    GDD0 = GDD0_map[i,j]
                    GDD8 = GDD8_map[i,j]
                    GDD10 = GDD10_map[i,j]
                }
            }

            # Prepare soil water bucket column state for this PFT:
            if (bucket_active_flag) {
                pft_bucket_col_type = f_bucket_column_type(ipft, pftnum, PFT_df, irrigated)
                if (pft_bucket_col_type == 'isolated_crop') {
                    pft_bucket_state = if (!is.null(bucket_crop_state_prev[[ipft]])) {
                        bucket_crop_state_prev[[ipft]]
                    } else {
                        f_bucket_init_state(cell_bucket_soil_params, init_method = bucket_init_opt,
                                            gwettop = gwettop_init, gwetroot = gwetroot_init)
                    }
                    crop_w_in_day = f_bucket_estimate_daily_water_in(
                        prec_tot_vec = cell_prec_tot_vec, prec_sno_vec = cell_prec_sno_vec,
                        T_2m_vec = cell_T2m_vec, SWE_init = pft_bucket_state$SWE,
                        dt = dt, snow_flag = bucket_snow_on, snow_melt_factor = bucket_melt_fac
                    )
                    pft_f_ro_day = f_bucket_daily_runoff_frac(
                        P_liq_day_mm = crop_w_in_day, theta_top = pft_bucket_state$theta_top,
                        soil_params = cell_bucket_soil_params, runoff_method = bucket_ro_opt
                    )
                } else if (pft_bucket_col_type == 'shared_natural') {
                    active_nat_ipfts = c(active_nat_ipfts, ipft)
                    if (length(candidate_nat_ipfts) == 1L) {
                        pft_bucket_state = bucket_nat_state_start
                        pft_f_ro_day = nat_f_ro_day
                    } else {
                        n_hr_rec = 24 / dt_hr
                        pft_nat_rec = list(
                            g_can = numeric(n_hr_rec), g_ah = numeric(n_hr_rec),
                            LAI = numeric(n_hr_rec), SAI = numeric(n_hr_rec),
                            swr = numeric(n_hr_rec), T_a = numeric(n_hr_rec),
                            e_a = numeric(n_hr_rec), P_atm = numeric(n_hr_rec),
                            rho_atm = numeric(n_hr_rec), cldtot = rep(NA_real_, n_hr_rec),
                            albedo = numeric(n_hr_rec),
                            w1 = numeric(n_hr_rec), w2 = numeric(n_hr_rec)
                        )
                    }
                }
            }
            
            #######################################################################
            
            for (h in 1:(24/dt_hr)) {
                # Number of days from 00:00 UTC Jan 1 including hours:
                # "0.5" because hourly met fields are 1-hour average, not instantaneous.
                n_day = n_day_whole - 1 + (h - 0.5)/24
                # Solar declination angle (rad):
                decl = f_decl(n_day = n_day)
                # Cosine of solar zenith angle:
                cos_SZA = f_cosSZA(lat = lat_rad, lon = lon_rad, n_day = n_day)
                
                # Incoming radiation:
                # Incident direct and diffuse beam PAR (W m^-2):
                PAR_beam = PARDR[i,j,h]; PAR_diff = PARDF[i,j,h]
                # If other forms of PAR measurement is available, PAR_beam and PAR_diff are re-calculated (only with single-site custom met. data)
                if (single_site_flag && using_site_met_flag && !FLUXNET_flag) {
                    if (exists('PARTOT') && replaced_PARTOT_flag && !replaced_map_PARDR_flag && !replaced_map_PARDF_flag) {
                        # Only total PAR is measured at the site, direct and diffuse PAR are derived based on the ratio of direct/diffuse PAR in MERRA2
                        # Direct and diffuse PAR are obtained by multiplying measured total PAR by the MERRA2 direct/diffuse partition.
                        par_beam_fraction = if (PARDR[i,j,h] + PARDF[i,j,h] > 0) {(PARDR[i,j,h]) / (PARDR[i,j,h] + PARDF[i,j,h])} else NA
                        PAR_beam = if (!is.na(par_beam_fraction)) {PARTOT[h] * par_beam_fraction} else 0
                        PAR_diff = if (!is.na(par_beam_fraction)) {PARTOT[h] * (1 - par_beam_fraction)} else 0
                    } else if (exists('PARTOT') && replaced_PARTOT_flag && sum(c(replaced_map_PARDR_flag, replaced_map_PARDF_flag)) == 1) {
                        # Total PAR and one of the direct / diffuse PAR is measured
                        # The unmeasured PAR component is the difference of the other two values
                        if (replaced_map_PARDR_flag) {PAR_diff = PARTOT[h] - PARDR[i,j,h]; PAR_beam = PARDR[i,j,h]}
                        if (replaced_map_PARDF_flag) {PAR_beam = PARTOT[h] - PARDF[i,j,h]; PAR_diff = PARDF[i,j,h]}
                    } else {
                        # Both direct and diffuse PAR measurements available, values at grid cell of interest of PARDR and PARDF are already replaced at f_replace_metmaps_with_custom_data().
                        # Or PAR measurements not available, therefore using default met. field values
                        # No action here.
                    }
                }
                
                # Shortwave radiation
                swr = SWGDN[i,j,h]
                
                ####################################################################
                
                # Micrometeorological variables:
                
                # Sensible heat flux (W m^-2):
                H_sen = if (exists('HFLUX')) HFLUX[i,j,h] else 0
                # Evapotranspiration flux (kg m^-2 s^-1):
                ET = if (exists('EVAP')) EVAP[i,j,h] else 0
                # Characteristic velocity scale or friction velocity (m s^-1):
                u_star = USTAR[i,j,h]
                # Grid-level surface roughness for momentum (m):
                Z_0m = Z0M[i,j,h]
                # Grid-level displacement height (m):
                Z_disp = Z_0m*disp_on_z0m[i,j]
                # The zero-plane displacement height where wind speed is extrapolated to zero is Z_disp + Z_0m. In what follows, "displacement height" means the zero-plane displacement height.
                
                # Sea-level pressure (Pa):
                if (met_name != 'CUSTOM' || custom_pressure_input == 'sea_level') slp = SLP[i,j,h]
                # Atmospheric temperature at 2 m above displacement height (K):
                T_2m = T2M[i,j,h]
                # Atmospheric temperature at 10 m above displacement height (K):
                T_10m = T10M[i,j,h]
                # Specific humidity at 2 m above displacement height (kg kg^-1):
                q_2m = QV2M[i,j,h]
                # # Specific humidity at 10 m above displacement height (kg kg^-1): # Not included in GEOS-Chem met fields
                # q_10m = QV10M[i,j,h]
                # Wind speed at 10 m above displacement height (m s^-1):
                if (single_site_flag && use_site_obs_flag && (FLUXNET_flag || (using_site_met_flag && replaced_map_WS_flag))) {
                    if (FLUXNET_flag) {u_10m = WS[i,j,h]} else {u_10m = WS[h]}
                } else if (met_name == 'CUSTOM' && custom_wind_input == 'speed') {
                    u_10m = WS[i,j,h]
                } else {
                    # Derived from met. field
                    u_10m = sqrt(U10M[i,j,h]^2 + V10M[i,j,h]^2)
                }
                
                # Variables below are needed for dry deposition (Sun, Oct 2018):
                if (single_site_flag && use_site_obs_flag && (FLUXNET_flag || (using_site_met_flag && replaced_map_precip_flag))) {
                    if (FLUXNET_flag) {prec_liq = 0} else {prec_liq = PRECTOT[i,j,h]}
                } else {
                    # Derived from met. field
                    prec_sno_cur = if (exists('PRECSNO') && is.finite(PRECSNO[i,j,h])) PRECSNO[i,j,h] else 0
                    prec_liq = PRECTOT[i,j,h] - prec_sno_cur
                }
                
                if (single_site_flag && use_site_obs_flag && FLUXNET_flag) {
                    d_snow = 0
                } else {
                    d_snow = if (exists('SNODP')) SNODP[i,j,h] else 0
                }
                
                # Latent heat (W m^-2):
                L_latent = if (exists('EFLUX')) EFLUX[i,j,h] else 0
                
                # Atmospheric scale height (m):
                Z_scale = R_da*(T_2m + 0.0065*(Z_surf + Z_disp + Z_0m + 2)/2)/g_E
                # Surface pressure P_surf (Pa):
                # Pressure at zero-plane displacement height (d + z0m) where wind speed is extrapolated to zero P_disp (Pa):
                # At 2 m above displacement height P_2m:
                # At 10 m above displacement height P_10m:
                # Define T = theta at the surface.
                # Atmospheric pressure (Pa):
                if (single_site_flag && use_site_obs_flag && (FLUXNET_flag || (using_site_met_flag && replaced_map_ATMP_flag))) {
                    # Using measured site air pressure as P_disp, P_surf, P_2m and P_10m 
                    if (FLUXNET_flag) {
                        P_surf = ATMP[i,j,h]; P_disp = ATMP[i,j,h]; P_2m = ATMP[i,j,h]; P_10m = ATMP[i,j,h] 
                    } else {
                        P_surf = ATMP[h]; P_disp = ATMP[h]; P_2m = ATMP[h]; P_10m = ATMP[h] 
                    }
                } else if (met_name == 'CUSTOM' && custom_pressure_input == 'surface') {
                    P_surf = PS[i,j,h]
                    P_disp = P_surf*exp(-(Z_disp + Z_0m)/Z_scale)
                    P_2m = P_surf*exp(-(Z_disp + Z_0m + 2)/Z_scale)
                    P_10m = P_surf*exp(-(Z_disp + Z_0m + 10)/Z_scale)
                } else {
                    P_surf = slp*exp(-Z_surf/Z_scale)
                    P_disp = slp*exp(-(Z_surf + Z_disp + Z_0m)/Z_scale)
                    P_2m = slp*exp(-(Z_surf + Z_disp + Z_0m + 2)/Z_scale)
                    P_10m = slp*exp(-(Z_surf + Z_disp + Z_0m + 10)/Z_scale)
                }
                
                # Atmospheric potential temperature (K):
                theta_2m = if (single_site_flag && use_site_obs_flag && FLUXNET_flag) T_2m + (g_E/c_p)*(Z_disp + Z_0m + 2) else T_2m*(P_surf/P_2m)^(R_da/c_p)
                # Vapor pressure (Pa):
                
                # For non-FLUXNET site measurements, use RH to deive e_2m
                if (single_site_flag && use_site_obs_flag && using_site_met_flag && exists('RH') && !is.na(RH[h])) {
                    # Using measured relative humidity to derive e_2m 
                    e_2m = RH[h] * f_esat(T_K = T_2m)
                } else {
                    e_2m = P_2m*q_2m/(0.622 + 0.378*q_2m)
                }
                
                # Moist air density (kg m^-3):
                rho_2m = (P_2m - 0.378*e_2m)/(R_da*T_2m)
                # Atmospheric potential temperature (K):
                # Define T = theta at the surface.
                theta_10m = if (single_site_flag && use_site_obs_flag && FLUXNET_flag) T_10m + (g_E/c_p)*(Z_disp + Z_0m + 10) else T_10m*(P_surf/P_10m)^(R_da/c_p)
                # If "q_10m" is not provided, needed to scale it from the temperature difference (theta_10m - theta_2m).
                # Specific humidity (kg kg^-1):
                q_10m = if (!exists('q_10m')) { if (H_sen == 0) q_2m else {q_2m + (theta_10m - theta_2m)*c_p*ET/H_sen }} else q_10m
                # Vapor pressure (Pa):
                e_10m = P_10m*q_10m/(0.622 + 0.378*q_10m)
                # Moist air density (kg m^-3):
                rho_10m = (P_10m - 0.378*e_10m)/(R_da*T_10m)
                
                # # Impose that "u_10m" cannot be smaller than "u_star" or 1:
                # if (u_10m < u_star) u_10m = u_star
                # if (u_10m < 1) u_10m = 1
                
                # Use a reference height (above zero-plane displacement height, which already includes roughness length here):
                Z_atm = 10
                # Atmospheric pressure at Z_atm (Pa):
                P_atm = P_10m
                # Atmospheric temperature at Z_atm (K):
                T_atm = T_10m
                # Atmospheric potential temperature at Z_atm (K):
                theta_atm = theta_10m
                # Wind speed at Z_atm (m s^-1):
                u_atm = u_10m
                # Moist air density (kg m^-3):
                rho_atm = rho_10m
                
                # Conductance for water vapor:
                # Not needed anywhere now (Tai, Feb 2019):
                # g_aw = if (Monin_Obukhov_flag) Monin_Obukhov$g_aw else NULL
                # Conversion from molar to meteorological conductance:
                mol_to_met = 1e-6*R_uni*theta_atm/P_atm
                
                # Delete temporary meteorological variables:
                rm(P_10m, T_10m, theta_10m, u_10m, rho_10m)
                
                ####################################################################
                
                # Biogeochemistry module initialization (Pang)
                # In the first simulation step, declare new variables and read initial conditions from initial_map.nc
                # In other time steps, read simulation results from temp_data/xxx.RData of the last model-day.
                
                if (biogeochem_flag) {
                    if (current_date == start_date && h == 1 && !continue_flag) {
                        
                        ###### Initialization by declaring variables
                        BGC_variable_declaration_names = c("a_stem","a_leaf","a_stem_leafem","a_leaf_leafem","GDDT2m","GDDTsoil","GDD_mat","GDD_repr","GDD_emer",
                                                           "crop_live_flag", "peak_LAI_flag", "crop_plant_flag","leaf_emergence_flag","grain_fill_flag","harvest_flag",
                                                           "livestem_resv_C", "htop",
                                                           "day_of_planting","day_of_grain_filling","day_of_harvest", "day_since_crop_senes",
                                                           "CUO_grainfill")
                        
                        BGC_variable_declaration_value = c(rep(0, length(c("a_stem","a_leaf","a_stem_leafem","a_leaf_leafem","GDDT2m","GDDTsoil","GDD_mat","GDD_repr","GDD_emer"))),
                                                           rep(FALSE, length(c("crop_live_flag", "peak_LAI_flag", "crop_plant_flag","leaf_emergence_flag","grain_fill_flag","harvest_flag"))), 
                                                           rep(0, length(c("livestem_resv_C", "htop"))),
                                                           rep(NA, length(c("day_of_planting","day_of_grain_filling","day_of_harvest", "CUO_grainfill", "day_since_crop_senes"))))
                        
                        if (length(BGC_variable_declaration_names) != length(BGC_variable_declaration_value)) {stop("[simulate_ij.R] length(BGC_variable_declaration_names) should be the same as length(BGC_variable_declaration_value)")}
                        for (z in seq(BGC_variable_declaration_names)) {assign(x = BGC_variable_declaration_names[z], value = BGC_variable_declaration_value[z])}
                        
                        ###### Turning flags back to logical values
                        BGC_flagvariable_names = c("crop_live_flag","peak_LAI_flag","crop_plant_flag","leaf_emergence_flag","grain_fill_flag","harvest_flag")
                        for (z in seq(BGC_flagvariable_names)) {assign(x = BGC_flagvariable_names[z], value = as.logical(eval(parse(text = BGC_flagvariable_names[z]))))}
                        
                        ###### Initialization by reading from CLM initialization map initial_map.nc
                        BGC_variable_readin_names = c("leaf_C","fineroot_C","livestem_C","deadstem_C","livecoarseroot_C","deadcoarseroot_C","grain_C", "LAI", "SAI")
                        BGC_variable_readin_value = c(leafC_initial_map[i,j,ipft], frootC_initial_map[i,j,ipft], livestemC_initial_map[i,j,ipft], deadstemC_initial_map[i,j,ipft], livecrootC_initial_map[i,j,ipft], deadcrootC_initial_map[i,j,ipft], grainC_initial_map[i,j,ipft], LAI_initial_map[i,j,ipft], SAI_initial_map[i,j,ipft])
                        if (length(BGC_variable_readin_names) != length(BGC_variable_readin_value)) {stop("[simulate_ij.R] length(BGC_variable_readin_names) should be the same as length(BGC_variable_readin_value)")}
                        for (z in seq(BGC_variable_readin_names)) {assign(x = BGC_variable_readin_names[z], value = BGC_variable_readin_value[z])}
                        
                        ### Turn NA LAI and SAI values to zero
                        LAI = ifelse(test = is.na(LAI), yes = 0, no = LAI); SAI = ifelse(test = is.na(SAI), yes = 0, no = SAI)
                        
                        rm(z, BGC_variable_declaration_names, BGC_variable_declaration_value, BGC_flagvariable_names, BGC_variable_readin_names, BGC_variable_readin_value)
                        
                    } else if (h == 1) {
                        ### LAI_prev for the second day is read from initial_data in BGC mode, otherwise it is read from temp_data from the day before yesterday
                        if (continue_flag || current_date != to.yyyymmdd(from.yyyymmdd(start_date) + 24)) {
                            date_before_yesterday = to.yyyymmdd(from.yyyymmdd(current_date) - 48)
                            # filename = paste0(sim_dir,'temp_data/temp_',date_before_yesterday,'/temp_i',i_str,'_j', j_str, '.RData')
                            filename = paste0('temp_data/temp_',date_before_yesterday,'/temp_i',i_str,'_j', j_str, '.RData')
                            load(filename)
                            LAI_prev_day = tlai_PFT_lasthd_ijd[ipft]
                        } else {
                            LAI_prev_day = LAI_initial_map[i,j,ipft]
                        }
                        
                        
                        prev_date = to.yyyymmdd(from.yyyymmdd(current_date) - 24)
                        # filename = paste0(sim_dir,'temp_data/temp_',prev_date,'/temp_i',i_str,'_j', j_str, '.RData')
                        filename = paste0('temp_data/temp_',prev_date,'/temp_i',i_str,'_j', j_str, '.RData')
                        if (single_site_flag) print(paste0("Loading ", filename))
                        load(filename)
                        
                        ### Name in BGC_variable_readin_value should be consistent to the output temp_data 
                        BGC_variable_readin_names = c("a_stem","a_leaf","a_stem_leafem","a_leaf_leafem",
                                                      "GDDT2m","GDDTsoil","GDD_mat","GDD_repr","GDD_emer",
                                                      "crop_live_flag", "peak_LAI_flag", "crop_plant_flag","leaf_emergence_flag","grain_fill_flag","harvest_flag",
                                                      "day_of_planting","day_of_grain_filling","day_of_harvest", "day_since_crop_senes",
                                                      "leaf_C","fineroot_C","livestem_C","livestem_resv_C","deadstem_C","livecoarseroot_C","deadcoarseroot_C","grain_C", 
                                                      "LAI", "SAI", "htop")
                        
                        BGC_variable_readin_value = c(astem_PFT_lasthd_ijd[ipft], aleaf_PFT_lasthd_ijd[ipft], astem_leafem_PFT_lasthd_ijd[ipft], aleaf_leafem_PFT_lasthd_ijd[ipft], 
                                                      GDDT2m_PFT_lasthd_ijd[ipft], GDDTsoil_PFT_lasthd_ijd[ipft], GDDmat_PFT_lasthd_ijd[ipft], GDDrepr_PFT_lasthd_ijd[ipft], GDDemer_PFT_lasthd_ijd[ipft],
                                                      crop_live_flag_PFT_lasthd_ijd[ipft], peak_LAI_flag_lasthd_ijd[ipft], crop_plant_flag_PFT_lasthd_ijd[ipft], leaf_emergence_flag_lasthd_ijd[ipft], grain_fill_flag_lasthd_ijd[ipft], harvest_flag_lasthd_ijd[ipft], planting_jday_lasthd_ijd[ipft], grain_filling_jday_lasthd_ijd[ipft], harvesting_jday_lasthd_ijd[ipft], day_since_crop_senescence_lasthd_ijd[ipft],
                                                      leafC_PFT_lasthd_ijd[ipft], frootC_PFT_lasthd_ijd[ipft], livestemC_PFT_lasthd_ijd[ipft], livestemC_resv_PFT_lasthd_ijd[ipft], deadstemC_PFT_lasthd_ijd[ipft], livecrootC_PFT_lasthd_ijd[ipft], deadcrootC_PFT_lasthd_ijd[ipft], grainC_PFT_lasthd_ijd[ipft], 
                                                      tlai_PFT_lasthd_ijd[ipft], tsai_PFT_lasthd_ijd[ipft], htop_PFT_lasthd_ijd[ipft])
                        
                        # if (O3_damage_flag & O3_damage_scheme == 'Lombardozzi' & O3_sensitivity == 'custom') {
                        #     BGC_variable_readin_names = c(BGC_variable_readin_names, 'CUO_grainfill')
                        #     BGC_variable_readin_value = c(BGC_variable_readin_value, CUO_grainfill_PFT_lasthd_ijd[ipft])
                        # } else {
                        #     BGC_variable_readin_names = c(BGC_variable_readin_names, 'CUO_grainfill')
                        #     BGC_variable_readin_value = c(BGC_variable_readin_value, NA)
                        # }
                        
                        if (length(BGC_variable_readin_names) != length(BGC_variable_readin_value)) {stop("[simulate_ij.R] length(BGC_variable_readin_names) should be the same as length(BGC_variable_readin_value)")}
                        for (z in seq(BGC_variable_readin_names)) {assign(x = BGC_variable_readin_names[z], value = BGC_variable_readin_value[z])}
                        
                        ### Turn flags back to logical values
                        BGC_flagvariable_names = c("crop_live_flag","peak_LAI_flag","crop_plant_flag","leaf_emergence_flag","grain_fill_flag","harvest_flag")
                        for (z in seq(BGC_flagvariable_names)) {assign(x = BGC_flagvariable_names[z], value = as.logical(eval(parse(text = BGC_flagvariable_names[z]))))}
                        
                        rm(z, BGC_flagvariable_names, BGC_variable_readin_names, BGC_variable_readin_value)
                        
                    }
                }
                
                ####################################################################
                
                # Restore winter state independently for each PFT at day start.
                # Older checkpoints are usable for an unplanted crop; an active
                # winter crop must not silently restart vernalization from zero.
                if (biogeochem_flag && winterwheat_flag && h == 1) {
                    winter_state = NULL
                    if (!(current_date == start_date && !continue_flag) &&
                        exists('winter_wheat_state_PFT_lasthd_ijd', inherits = FALSE)) {
                        winter_state = winter_wheat_state_PFT_lasthd_ijd[[ipft]]
                    }
                    if (is.null(winter_state) && crop_live_flag)
                        stop('Active winter wheat requires a winter-aware checkpoint; start the new scheme before planting')
                }

                # Calculate aerodynamic conductance and/or temperature and humidity profiles using Monin Obukhov theory:
                # Now g_ah is always computed using either one of the two schemes below. (Tai, Feb 2019)
                if (infer_canopy_met_flag | (ga_scheme == 'CLM4.5')) {
                    Monin_Obukhov = f_Monin_Obukhov(Z_0m = Z_0m, Z_atm = Z_atm, 
                                                    H_sen = H_sen, ET = ET, 
                                                    u_star = u_star, T_2m = T_2m, 
                                                    T_atm = T_atm, theta_2m = theta_2m, 
                                                    theta_atm = theta_atm, q_2m = q_2m, 
                                                    q_atm = NULL, rho_atm = rho_atm, 
                                                    u_atm = u_atm, P_disp = P_disp, 
                                                    P_surf = P_surf)
                    # Obukhov length (m):
                    L_Obuk = Monin_Obukhov$L_Obuk
                    # Aerodynamic conductance for scalars (m s^-1):
                    g_ah = min(c(Monin_Obukhov$g_ah, 1e4), na.rm = TRUE)
                } else {
                    # Make use of f_Obuk() and f_aerodyn_cond() in "drydep_toolbox.R" to calculate aerodynamic conductance.
                    # Obukhov length (m):
                    L_Obuk = f_Obuk(rho = rho_atm, T.s = T_2m, ustar = u_star, H = H_sen)
                    # Aerodynamic conductance for scalars (m s^-1):
                    g_ah = 1/f_aerodyn_cond(ustar = u_star, z0 = Z_0m, obk = L_Obuk, T.k = T_2m, cz = (Z_atm + Z_0m))
                }
                g_ah = max(c(g_ah, 1e-4), na.rm = TRUE)
                
                ####################################################################
                
                # Canopy and soil environment:
                
                # Canopy air temperature (K):
                # Surface temperature (at displacement height) is used as a proxy for canopy air temperature.
                T_a = if (infer_canopy_met_flag) Monin_Obukhov$T_s else T_2m
                # Vegetation temperature (K):
                # Canopy air temperature is used as a proxy for vegetation temperature.
                T_v = T_a
                
                # Specific humidity in canopy air (kg kg^-1):
                # Surface humidity (at displacement height) is used as a proxy for humidity in canopy air.
                q_a = if (infer_canopy_met_flag) Monin_Obukhov$q_s else q_2m
                rm(Monin_Obukhov)
                # Vapor pressure in canopy air (Pa):
                e_a = P_atm*q_a/0.622
                
                # Vapor pressure deficit (kPa) (Sun, Oct 2018): 
                vpd = if (single_site_flag && using_site_met_flag && use_site_obs_flag && replaced_map_VPD_flag) {
                    # Site-measurements
                    VPD[h]
                } else {
                    # Derived from reanalysis product
                    max(0, (f_esat(T_a) - e_a)/1000)
                }
                
                # Ambient (canopy) air CO2 partial pressure (Pa):
                c_a = CO2_conc*1e-6*P_atm
                # Wind speed incident on leaf (equivalent to "u_star") (m s^-1):
                u_leaf = u_star
                
                bucket_theta_top_cur = NA_real_
                bucket_theta_bot_cur = NA_real_
                bucket_theta_root_cur = NA_real_
                bucket_sw_top_cur = NA_real_
                bucket_sw_bot_cur = NA_real_
                bucket_sw_root_cur = NA_real_
                bucket_SWE_cur = NA_real_
                bucket_ET_transp_cur = NA_real_
                bucket_ET_evap_cur = NA_real_
                bucket_surf_runoff_cur = NA_real_
                bucket_deep_drain_cur = NA_real_

                if (bucket_active_flag) {
                    if (pft_bucket_col_type == 'irrigated_skip') {
                        # Skip hydrology calculation for irrigated PFTs (beta_t = 1);
                        # retain a nominal moist topsoil value solely for ground PAR albedo.
                        soil_wetness_top = if (exists('GWETTOP') && is.finite(GWETTOP[i,j,h])) GWETTOP[i,j,h] else 0.75
                        soil_wetness_bottom = soil_wetness_top
                        soil_wetness_root = soil_wetness_top
                        theta_wtop = theta_sat_top * soil_wetness_top
                    } else if (pft_bucket_col_type == 'isolated_crop' ||
                               (pft_bucket_col_type == 'shared_natural' && length(candidate_nat_ipfts) == 1L)) {
                        b_step = f_bucket_step(
                            state = pft_bucket_state,
                            prec_tot_kgm2s = cell_prec_tot_vec[h],
                            prec_sno_kgm2s = cell_prec_sno_vec[h],
                            T_2m = T_2m, dt = dt,
                            runoff_frac_day = pft_f_ro_day,
                            soil_params = cell_bucket_soil_params,
                            snow_flag = bucket_snow_on,
                            snow_melt_factor = bucket_melt_fac
                        )
                        pft_bucket_state = b_step$state
                        b_wilt = f_bucket_wilt_factors(
                            theta_top = pft_bucket_state$theta_top,
                            theta_bot = pft_bucket_state$theta_bot,
                            soil_params = cell_bucket_soil_params,
                            psi_c = psi_c, psi_o = psi_o,
                            root_frac_in_top = root_frac_in_top
                        )
                        soil_wetness_top = b_wilt$soil_wetness_top
                        soil_wetness_bottom = b_wilt$soil_wetness_bottom
                        soil_wetness_root = b_wilt$soil_wetness_root
                        theta_wtop = pft_bucket_state$theta_top

                        bucket_theta_top_cur = pft_bucket_state$theta_top
                        bucket_theta_bot_cur = pft_bucket_state$theta_bot
                        bucket_theta_root_cur = (pft_bucket_state$theta_top * cell_bucket_soil_params$top$dz_mm +
                                                 pft_bucket_state$theta_bot * cell_bucket_soil_params$bot$dz_mm) /
                                                cell_bucket_soil_params$dz_tot_mm
                        bucket_sw_top_cur = soil_wetness_top
                        bucket_sw_bot_cur = soil_wetness_bottom
                        bucket_sw_root_cur = soil_wetness_root
                        bucket_SWE_cur = pft_bucket_state$SWE
                        bucket_surf_runoff_cur = b_step$Q_surf_mm / dt_hr
                        bucket_deep_drain_cur = b_step$D2_mm / dt_hr
                    } else {
                        # Multi-PFT shared natural soil column: read order-independent preview state
                        preview_s = nat_preview_states[[h]]
                        b_wilt = f_bucket_wilt_factors(
                            theta_top = preview_s$theta_top,
                            theta_bot = preview_s$theta_bot,
                            soil_params = cell_bucket_soil_params,
                            psi_c = psi_c, psi_o = psi_o,
                            root_frac_in_top = root_frac_in_top
                        )
                        soil_wetness_top = b_wilt$soil_wetness_top
                        soil_wetness_bottom = b_wilt$soil_wetness_bottom
                        soil_wetness_root = b_wilt$soil_wetness_root
                        theta_wtop = preview_s$theta_top
                    }
                } else {
                    if (single_site_flag && use_site_obs_flag && 
                        (FLUXNET_flag || (using_site_met_flag && (replaced_map_GWETBULK_flag || (replaced_map_GWETTOP_flag && replaced_map_GWETROOT_flag))))) {
                
                        # Site-measured soil wetness data
                        if (FLUXNET_flag) {
                            soil_wetness_top = GWETTOP[i,j,h] / theta_sat_top / 100
                        } else if (replaced_map_GWETBULK_flag) {
                            # 1 layer of available SWC measurements
                            soil_wetness_top = GWETBULK[h] / theta_sat
                        } else if (replaced_map_GWETTOP_flag && replaced_map_GWETROOT_flag) {
                            # 2 layers of available SWC measurements
                            soil_wetness_top = GWETTOP[i,j,h] / theta_sat_top
                            soil_wetness_root = GWETROOT[i,j,h] / theta_sat_bottom
                        }
                    } else {
                        # Soil wetness data from MERRA2/GEOS-FP maps
                        # Soil wetness for root zone (0-1):
                        soil_wetness_root = GWETROOT[i,j,h]
                        # Soil wetness for top soil (0-1):
                        soil_wetness_top =  GWETTOP[i,j,h]
                        # Soil wetness for bottom soil layer (0-1):
                        # Since GWETTOP and GWETROOT overlaps, in order to obtain wetness of bottom layer, the wetness of top layer is removed from GWETROOT here. 0.05 and 0.95 are the depths of top and bottom layers, respectively. Volumetric soil moisture is 
                        # theta_w = theta_sat*soil_wetness
                        # theta_w_top = theta_sat_top*soil_wetness_top 
                        # theta_w_bottom = (theta_w - theta_w_top*0.05)/0.95
                        soil_wetness_bottom = (theta_sat*soil_wetness_root - theta_sat_top*soil_wetness_top*0.05)/0.95 / theta_sat_bottom 
                        # Soil volumetric water content for top soil (0-1):
                        # ... (Ma, Sep 2019)
                        # theta_wtop = theta_sat*soil_wetness_top
                        theta_wtop = theta_sat_top*soil_wetness_top
                    }
                    
                    theta_wtop = theta_sat*soil_wetness_top
                }
                
                # Cloud fraction (0-1):
                cldtot = if (exists('CLDTOT')) CLDTOT[i,j,h] else NA_real_
                
                # Soil temperature of different layers
                if (biogeochem_flag) {
                    if (single_site_flag && using_site_met_flag && use_site_obs_flag && any(replace_TS_flag_array) && replaced_map_TS_flag) {
                        # TS from valid site-measured values
                        TS_var_name = c('TSOIL1','TSOIL2','TSOIL3','TSOIL4','TSOIL5')
                        T_soil_array_input = c()
                        for (ts_index in 1:sum(replace_TS_flag_array)) {
                            # extract the hourly TS from the TS arrays based on the number of available TS layers
                            T_soil_array_input = c(T_soil_array_input, get(TS_var_name[ts_index])[i,j,h])
                        }
                        
                        # Remove layers that don't have a TS value
                        T_soil_array_input = T_soil_array_input[!is.na(T_soil_array_input)]
                        
                    } else {
                        # TS from data maps
                        if (T_soil_source == 'MERRA2') {
                            T_soil_array_input =  c(TSOIL1[i,j,h], TSOIL2[i,j,h], TSOIL3[i,j,h], TSOIL4[i,j,h], TSOIL5[i,j,h])
                        } else if (T_soil_source == 'custom-map') {
                            T_soil_array_input = vapply(names(custom_soil_temperature_vars),
                                function(soil_var) get(soil_var)[i,j,h], numeric(1))
                        }
                    }
                }
                
            
                ####################################################################
                
                # Ozone concentration in air
                if (!O3_fixed_flag) {
                    if (use_site_obs_flag && using_site_o3_flag) {
                        # O3 read from dataframe
                        O3_conc = O3_hourly[h]
                    } else {
                        # O3 read from .nc map
                        O3_conc = O3_hourly[i,j,(n_day_whole-1)*24+h]
                    }
                }
                
                # Cumulative ozone update from previous time step (mmol m^-2):
                if (!O3_damage_flag) {
                    # O3 damage is off
                    CUO_prev_sun = 0
                    CUO_prev_sha = 0
                    CUO_prev_can = 0
                } else {
                    if (h == 1 & (d == 1 & !continue_flag)) {
                        # First day and hour of the simulation, initialize CUO_prev
                        CUO_prev_sun = 0
                        CUO_prev_sha = 0
                        CUO_prev_can = 0
                    } else if (h == 1 & (d > 1 | continue_flag)) {
                        # Read temp data for the first hour of a simulation day
                        previous_date = to.yyyymmdd(from.yyyymmdd(current_date) - 1*24)
                        filename = paste0(simulation_dir, 'temp_data/temp_', as.character(previous_date), '/temp_i', i_str, '_j', j_str, '.RData')
                        load(filename)
                        CUO_prev_sun = CUO_sun_PFT_lasthd_ijd[ipft]
                        CUO_prev_sha = CUO_sha_PFT_lasthd_ijd[ipft]
                        CUO_prev_can = CUO_can_PFT_lasthd_ijd[ipft]
                    } else {
                        # CUO of the last hour
                        CUO_prev_sun = CUO_sun_PFT_hist_ijd[ipft,(h-1)]
                        CUO_prev_sha = CUO_sha_PFT_hist_ijd[ipft,(h-1)]
                        CUO_prev_can = CUO_can_PFT_hist_ijd[ipft,(h-1)]
                    }
                }
                
                # LAI of previous time step (assume linear interpolation):
                if (!biogeochem_flag) {
                    LAI_prev = LAI - (LAI - LAI_prev_day)/(24/dt_hr)
                } else {
                    if (current_date != start_date || continue_flag) {
                        # When LAI is calculated, new LAI is calculated at h == 24, therefore LAI_prev and LAI are taken from temp_data of d = n - 2 and d = n - 1 respectively.
                        # The 'heal' in f_ozone_impact calculated from these two variables will be overestimated (underestimated) if d^2LAI/dt^2 < 0 (> 0)
                        LAI_prev = LAI - (LAI - LAI_prev_day)/(24/dt_hr)
                    } else {
                        LAI_prev = 0
                    }
                }
                
                ####################################################################
                
                # Find canopy transfer for PAR:
                if (cos_SZA <= 0) {
                    # Canopy light extinction coefficient:
                    K_b = 1e6
                    # Absorption of direct beam and diffuse radiation by sunlit and shaded leaves (0-1):
                    I_beam_sun = 0
                    I_diff_sun = 0
                    I_beam_sha = 0
                    I_diff_sha = 0
                    # Absorbed photosynthetically active radiation by sunlit leaves (W m^-2):
                    phi_sun = 0
                    # Absorbed photosynthetically active radiation by shaded leaves (W m^-2):
                    phi_sha = 0
                    # Sunlit leaf area index:
                    LAI_sun = 0
                    # Shaded leaf area index:
                    LAI_sha = LAI
                    # Surface albedo for visible light:
                    surf_alb_beam = 0
                    surf_alb_diff = 0
                } else if (radiative_scheme == 'two-stream') {
                    canopy_albedo = f_canopy_albedo(cos_SZA = cos_SZA, x_l = x_l, 
                                                    LAI = LAI, SAI = SAI, 
                                                    alpha_soil_dry = alpha_soil_dry, 
                                                    alpha_soil_sat = alpha_soil_sat, 
                                                    theta0 = theta_wtop, 
                                                    alpha_leaf = alpha_leaf, 
                                                    alpha_stem = alpha_stem, 
                                                    tau_leaf = tau_leaf, 
                                                    tau_stem = tau_stem)
                    # Canopy light extinction coefficient:
                    K_b = canopy_albedo$K_b
                    # Assume spherical leaf orientation if K_b cannot be found:
                    if (is.na(K_b)) K_b = min(c(0.5/coz_SZA, 1e6), na.rm = TRUE)
                    # Absorption of direct beam and diffuse radiation by sunlit and shaded leaves (0-1):
                    # Handle the exceptions in crop simulations when LAI and SAI are 0 before planting. The outputs are NaN. (Pang, Jun 2019)
                    # I_beam_sun = canopy_albedo$I_beam_sun
                    # I_diff_sun = canopy_albedo$I_diff_sun
                    # I_beam_sha = canopy_albedo$I_beam_sha
                    # I_diff_sha = canopy_albedo$I_diff_sha
                    I_beam_sun = ifelse(test = biogeochem_flag && LAI <= 1e-5, yes = 0, no = canopy_albedo$I_beam_sun)
                    I_diff_sun = ifelse(test = biogeochem_flag && LAI <= 1e-5, yes = 0, no = canopy_albedo$I_diff_sun)
                    I_beam_sha = ifelse(test = biogeochem_flag && LAI <= 1e-5, yes = 0, no = canopy_albedo$I_beam_sha)
                    I_diff_sha = ifelse(test = biogeochem_flag && LAI <= 1e-5, yes = 0, no = canopy_albedo$I_diff_sha)
                    
                    # Find absorbed PAR:
                    PAR_absorb = f_PAR_absorb(PAR_beam = PAR_beam, PAR_diff = PAR_diff, 
                                              LAI = LAI, SAI = SAI, K_b = K_b, 
                                              I_beam_sun = I_beam_sun, 
                                              I_diff_sun = I_diff_sun, 
                                              I_beam_sha = I_beam_sha, 
                                              I_diff_sha = I_diff_sha)
                    # Absorbed photosynthetically active radiation by sunlit leaves (W m^-2):
                    phi_sun = PAR_absorb$phi_sun
                    if (is.na(phi_sun) || is.infinite(phi_sun)) phi_sun = 0
                    # Absorbed photosynthetically active radiation by shaded leaves (W m^-2):
                    phi_sha = PAR_absorb$phi_sha
                    if (is.na(phi_sha) || is.infinite(phi_sha)) phi_sha = 0
                    # Now calculate LAI_sun and LAI_sha explicitly from plant area index from f_PAR_absorb() (Tai, Feb 2019).
                    # Sunlit leaf area index:
                    # Handle the exception in the crop model. When the crops are not planted, LAI and SAI are zero. (Pang, Jun 2019)
                    # LAI_sun = PAR_absorb$PAI_sun*LAI/(LAI + SAI)
                    LAI_sun = if (LAI != 0 || SAI != 0) {PAR_absorb$PAI_sun*LAI/(LAI + SAI)} else 0
                    # Shaded leaf area index:
                    # LAI_sha = PAR_absorb$PAI_sha*LAI/(LAI + SAI)
                    LAI_sha = if (LAI != 0 || SAI != 0) {PAR_absorb$PAI_sha*LAI/(LAI + SAI)} else 0
                    # Surface albedo for visible light:
                    # surf_alb_beam = canopy_albedo$I_beam_up
                    # surf_alb_diff = canopy_albedo$I_diff_up
                    # In theory surf_alb_beam and surf_alb_diff should be NA if LAI and SAI = 0, but it would cause error when saving the array as ncdf4, so we just put a zero here.
                    surf_alb_beam = if (LAI != 0 || SAI != 0) canopy_albedo$I_beam_up else NA
                    surf_alb_diff = if (LAI != 0 || SAI != 0) canopy_albedo$I_diff_up else NA
                } else if (radiative_scheme == 'Beer') {
                    
                    # Use simplified radiative transfer scheme that is consistent with Zhang et al. (2002) dry deposition mechanisms to override "phi_sun", "phi_sha", "LAI_sun", "LAI_sha" and "K_b" from default model above: (Tai, Feb 2019)
                    
                    # Absorbed photosynthetically active radiation by sunlit vs. shaded leaves (W m^-2):
                    phi_sha = PAR_diff * exp(-0.5 * LAI^0.8) + 0.07 * PAR_beam * (1.1 - 0.1 * LAI) * exp(-cos_SZA)  # PAR_beam corrected to PAR_diff (Tai, Feb 2019)
                    phi_sun = phi_sha + PAR_beam^0.8 * 0.5 / cos_SZA
                    # Canopy light extinction coefficient:
                    K_b = 0.5 / cos_SZA
                    # Sunlit and shaded leaf area index:
                    # Note that this is exactly equivalent to the default method but with K_b = 0.5/cos_SZA for spherical leaf orientation and considering light extinction by leaves only (not by stems). (Tai, Feb 2019)
                    LAI_sun = (1 - exp(-K_b * LAI)) / K_b
                    LAI_sha = LAI - LAI_sun
                    # Use Zhang et al. 2001 to calculate radiative transfer (Wong)
                    # We now use Norman (1982) (c.f. Guether (1995)) to reproduce the result of GEOS-Chem Wesely scheme.
                    if (((LAI < 2.5 | swr < 200) & drydep_scheme == 'Zhang') | (drydep_scheme == 'Wesely')) {
                        # Please note, however, that Wesely scheme as exactly implemented in GEOS-Chem does not need phi_sun and phi_sha, but has its own way of accounting for light, although the original Wesely scheme does use them as input (Sun, Feb 2019).
                        # Absorbed photosynthetically active radiation by sunlit vs. shaded leaves (W m^-2):
                        phi_sha = PAR_diff * exp(-0.5 * LAI^0.7) + 0.07 * PAR_beam * (1.1 - 0.1 * LAI) * exp(-cos_SZA)
                        phi_sun = phi_sha + PAR_beam * 0.5 / cos_SZA
                    }
                }
                
                ####################################################################
                # Soil water stress function:
                if (irrigated[ipft] == 1 || any(PFT_df$PFT_description[ipft] == c('c3_irrigated',
                                                          'irrigated_corn',
                                                          'irrigated_spring_temperate_cereal',
                                                          'irrigated_winter_temperate_cereal',
                                                          'irrigated_soybean'))) {
                    # No water stress for irrigated PFTs.
                    beta_t = 1
                } else if (bucket_active_flag) {
                    beta_t = f_water_stress(soil_wetness = soil_wetness_root,
                                            soil_wetness_bottom = soil_wetness_bottom,
                                            soil_wetness_top = soil_wetness_top,
                                            root_frac_in_top = root_frac_in_top,
                                            theta_w = NULL, theta_sat = theta_sat,
                                            psi_sat = psi_sat, b_psi = b_psi,
                                            psi_c = psi_c, psi_o = psi_o,
                                            psi_sat_top = psi_sat_top, b_psi_top = b_psi_top,
                                            psi_sat_bottom = psi_sat_bottom, b_psi_bottom = b_psi_bottom,
                                            multilayer = soil_layer_scheme)
                } else {
                    # theta_sat_bulk; theta_sat_bulk_top; theta_sat_bottom
                    # b_psi_bulk; b_psi_bulk_top: b_psi_bulk_bottom
                    # psi_sat_bulk; psi_sat_bulk_top; psi_sat_bulk_bottom
                    # at [i,j] are replaced by site value already... 
                    if (single_site_flag && use_site_obs_flag && using_site_met_flag && 
                        (replaced_map_GWETBULK_flag || (replaced_map_GWETTOP_flag && replaced_map_GWETROOT_flag)) ) {
                        if (replaced_map_GWETBULK_flag) {
                            # Using bulk soil layer module to calculate beta_t
                            beta_t = f_water_stress(soil_wetness = soil_wetness_top, # from soil_wetness_top = GWETBULK[h] / theta_sat_top
                                                    soil_wetness_bottom = NULL,
                                                    soil_wetness_top = NULL,
                                                    root_frac_in_top = NA,
                                                    theta_w = theta_w, theta_sat = theta_sat,
                                                    psi_sat = psi_sat, b_psi = b_psi,
                                                    psi_c = psi_c, psi_o = psi_o,
                                                    psi_sat_top = NULL, b_psi_top = NULL,
                                                    psi_sat_bottom = NULL, b_psi_bottom = NULL,
                                                    multilayer = 'bulk')
                        } else if (replaced_map_GWETTOP_flag && replaced_map_GWETROOT_flag) {
                            beta_t = f_water_stress(soil_wetness = NULL,
                                                    soil_wetness_bottom = soil_wetness_root, 
                                                    soil_wetness_top = soil_wetness_top,    
                                                    root_frac_in_top = root_frac_in_top,
                                                    theta_w = NULL, theta_sat = NULL,
                                                    psi_sat = NULL, b_psi = NULL,
                                                    psi_c = psi_c, psi_o = psi_o,
                                                    psi_sat_top = psi_sat_top, b_psi_top = b_psi_top, 
                                                    psi_sat_bottom = psi_sat_bottom, b_psi_bottom = b_psi_bottom, 
                                                    multilayer = 'two-layer')
                        } else {
                            # reserve for beta_t calculation for more than 2 layers of SWC site measurements
                        }
                    } else {
                        # Calculate beta_t with met. field SWC (2 layer by default)
                       beta_t = f_water_stress(soil_wetness = soil_wetness_root,
                                                soil_wetness_bottom = soil_wetness_bottom,
                                                soil_wetness_top = soil_wetness_top,
                                                root_frac_in_top = root_frac_in_top,
                                                theta_w = theta_w, theta_sat = theta_sat,
                                                psi_sat = psi_sat, b_psi = b_psi,
                                                psi_c = psi_c, psi_o = psi_o,
                                                psi_sat_top = psi_sat_top, b_psi_top = b_psi_top,
                                                psi_sat_bottom = psi_sat_bottom, b_psi_bottom = b_psi_bottom,
                                                multilayer = soil_layer_scheme)
                    }
                }
                
                # Find canopy photosynthesis:
                canopy_photosyn = f_canopy_photosyn(c_a = c_a, e_a = e_a, 
                                                    phi_sun = phi_sun, 
                                                    phi_sha = phi_sha, 
                                                    T_v = T_v, P_atm = P_atm, 
                                                    theta_atm = theta_atm, 
                                                    C3_plant = C3_plant_flag, 
                                                    V_cmax25_0 = V_cmax25_0, 
                                                    Phi_PSII = Phi_PSII, 
                                                    Theta_PSII = Theta_PSII, 
                                                    beta_t = beta_t, 
                                                    acclimation = acclimation_flag, 
                                                    T_10d = T_10d, lat = lat_rad, 
                                                    decl = decl, 
                                                    colimit = colimit_flag, 
                                                    LAI = LAI, LAI_sun = LAI_sun, 
                                                    K_n = K_n, K_b = K_b, 
                                                    O3_damage = O3_damage_flag, 
                                                    O3_conc = O3_conc, 
                                                    scheme = O3_damage_scheme, 
                                                    gs_scheme = gs_scheme, dt = dt, 
                                                    LAI_prev = LAI_prev, 
                                                    evergreen = evergreen_flag, 
                                                    leaf_long = leaflong, 
                                                    CUO_prev_sun = CUO_prev_sun, 
                                                    CUO_prev_sha = CUO_prev_sha,
                                                    CUO_prev_can = CUO_prev_can,
                                                    sensitivity = O3_sensitivity, 
                                                    plant_group = plant_group, 
                                                    # u_atm = u_atm, 
                                                    g_ah = g_ah, 
                                                    biogeochem = biogeochem_flag, 
                                                    leaf_N_conc = leaf_N_conc, 
                                                    u_leaf = u_leaf, d_leaf = d_leaf, 
                                                    met_cond = met_cond_flag, 
                                                    tol = 1e-3, g1_med = g1_med)
                

                # Total absorbed PAR (W m^-2):
                PAR_tot = phi_sun * LAI_sun + phi_sha * LAI_sha
                # Canopy-integrated stomatal resistance (s m^-1):
                R_s = min(c(1/(canopy_photosyn$g_s * (LAI_sun + LAI_sha)), 1e7), na.rm = TRUE)

                # Compute evapotranspiration fluxes for the dynamic soil water bucket:
                if (bucket_active_flag && pft_bucket_col_type != 'irrigated_skip') {
                    alb_bucket = if (exists('surf_alb_beam') && is.finite(surf_alb_beam) && surf_alb_beam > 0) {
                        f_bucket_clamp(1.5 * surf_alb_beam, 0.10, 0.40)
                    } else {
                        0.23
                    }
                    if (pft_bucket_col_type == 'isolated_crop' ||
                        (pft_bucket_col_type == 'shared_natural' && length(candidate_nat_ipfts) == 1L)) {
                        b_et = f_bucket_ET(
                            g_can = canopy_photosyn$g_can, g_ah = g_ah,
                            LAI = LAI, SAI = SAI,
                            swgdn = swr, T_a = T_a, e_a = e_a,
                            P_atm = P_atm, rho_atm = rho_atm,
                            cldtot = cldtot, albedo = alb_bucket,
                            theta_top = pft_bucket_state$theta_top,
                            SWE_mm = pft_bucket_state$SWE,
                            root_frac_top = root_frac_in_top,
                            wilt_top = b_wilt$wilt_top, wilt_bot = b_wilt$wilt_bot,
                            soil_params = cell_bucket_soil_params, dt = dt
                        )
                        pft_bucket_state$T1_prev = b_et$T1_mm
                        pft_bucket_state$T2_prev = b_et$T2_mm
                        pft_bucket_state$E_prev = b_et$E_soil_mm
                        bucket_ET_transp_cur = b_et$T_tot_mm / dt_hr
                        bucket_ET_evap_cur = b_et$E_soil_mm / dt_hr
                    } else {
                        pft_nat_rec$g_can[h] = canopy_photosyn$g_can
                        pft_nat_rec$g_ah[h] = g_ah
                        pft_nat_rec$LAI[h] = LAI
                        pft_nat_rec$SAI[h] = SAI
                        pft_nat_rec$swr[h] = swr
                        pft_nat_rec$T_a[h] = T_a
                        pft_nat_rec$e_a[h] = e_a
                        pft_nat_rec$P_atm[h] = P_atm
                        pft_nat_rec$rho_atm[h] = rho_atm
                        pft_nat_rec$cldtot[h] = cldtot
                        pft_nat_rec$albedo[h] = alb_bucket
                        pft_nat_rec$w1[h] = root_frac_in_top * b_wilt$wilt_top
                        pft_nat_rec$w2[h] = (1.0 - root_frac_in_top) * b_wilt$wilt_bot
                    }
                }
                
                # Calculate dry deposition velocity (now ONLY for ozone):
                if (!is.null(drydep_scheme)) {
                    
                    if (drydep_scheme == 'Wesely') {
                        
                        # Dry deposition parameter (Anthony)
                        # Base cuticular resistance (s m-1)
                        rcut = RLU_table[WESELY_MAPPING[ipft + 1]]
                        # Ground aerodynamic resistance (s m^-1)
                        ra_g = RAC_table[WESELY_MAPPING[ipft + 1]]
                        # Ground resistance for ozone (s m-1)
                        rg_o = RGO_table[WESELY_MAPPING[ipft + 1]]
                        # Ground resistance for SO2 (s m-1) 
                        rg_s = RGS_table[WESELY_MAPPING[ipft + 1]]
                        # Lower canopy resistance for ozone (s m-1)
                        rcl_o = RCLO_table[WESELY_MAPPING[ipft + 1]]
                        # Lower canopy resistance for SO2 (s m-1)
                        rcl_s = RCLS_table[WESELY_MAPPING[ipft + 1]]
                        # Minimin stomatal resistance resistance for ozone (s m-1)
                        rsmin = RI_table[WESELY_MAPPING[ipft + 1]]
                        # Baldocchi dry deposition polynomial coefficients
                        drycoeff = DRYCOEFF_table
                        
                        v_d = f_drydep_Wesely(rho = rho_atm, T.s = T_2m, H = H_sen, 
                                              z0 = Z_0m, cz = (Z_atm + Z_0m), 
                                              rsmin = rsmin, r_s = R_s, 
                                              use_temir_rs = (gs_scheme_type == 'ecophysiological'), 
                                              r_a = 1/g_ah, 
                                              use_temir_ra = (ga_scheme == 'CLM4.5'), 
                                              L = LAI, p = P_atm, mx = 48e-3, 
                                              ustar = u_star, srad = swr, 
                                              par = PAR_tot, hstar = 0.01, f0 = 1, 
                                              h = z_can, SAI = SAI, e_a = e_a, 
                                              cldfrac = cldtot, drycoeff = drycoeff, 
                                              r.cut0 = rcut, rcls = rcl_s, 
                                              rclo = rcl_o, rgs = rg_s, rgo = rg_o,
                                              ra_g = ra_g, cosSZA = cos_SZA, 
                                              co2_scale = CO2_scale_flag)
                        
                    }
                    
                    if (drydep_scheme == 'Zhang') {
                        
                        # Determine whether the canopy is wet
                        # shsun 3/30/2018
                        # 1 mm hr^-1 = 2.78E-7 kg m^-2 s^-1
                        # rain.threshold = 0.2 / 3600 # Convert from mm hr^-1 to kg m^-2 s^-1
                        if (FLUXNET_flag) rain.threshold = 0.2 else rain.threshold = 0.2/1000/3600
                        
                        is_wet = (prec_liq > rain.threshold) | (L_latent < 0)   # le: latent heat
                        
                        # Fraction covered by snow:
                        fsnow = min(d_snow / sdmax[mapping_TEMIR[ipft]], 1)
                        # Read in PFT-specific parameters:
                        if (is_wet) r.cut0 = r_cut_wO[mapping_TEMIR[ipft]] else r.cut0 = r_cut_dO[mapping_TEMIR[ipft]]
                        
                        rst.min = rst_min[mapping_TEMIR[ipft]]
                        b.rs = b_rs[mapping_TEMIR[ipft]]
                        t.min.st = t_min_st[mapping_TEMIR[ipft]] 
                        t.max.st = t_max_st[mapping_TEMIR[ipft]]
                        t.opt.st = t_opt_st[mapping_TEMIR[ipft]]
                        b.vpd = b_vpd[mapping_TEMIR[ipft]]
                        psi.min = psi_min[mapping_TEMIR[ipft]]
                        psi.max = psi_max[mapping_TEMIR[ipft]]
                        rgs = rg_s[mapping_TEMIR[ipft]]
                        rgo = rg_o[mapping_TEMIR[ipft]]
                        rac0_min = Rac0_min[mapping_TEMIR[ipft]]
                        rac0_max = Rac0_max[mapping_TEMIR[ipft]]
                        
                        # new PAR calculation (Anthony) 
                        v_d = f_drydep_Zhang(rho = rho_atm, T.s = T_2m, H = H_sen, 
                                             z0 = Z_0m, cz = (Z_atm + Z_0m), r_s = R_s, 
                                             use_temir_rs = (gs_scheme_type == 'ecophysiological'), 
                                             r_a = 1/g_ah, 
                                             use_temir_ra = (ga_scheme == 'CLM4.5'), 
                                             use_temir_beta = (gs_water_stress_scheme == 'CLM4.5'), 
                                             rsmin = rst.min, brs = b.rs, 
                                             par.sun = phi_sun, par.sha = phi_sha, 
                                             Lsun = LAI_sun, Lsha = LAI_sha, 
                                             tmin = t.min.st, tmax = t.max.st, 
                                             topt = t.opt.st, vpd = vpd, bvpd = b.vpd, 
                                             e_a = e_a, srad = swr, psi.min = psi.min, 
                                             psi.max = psi.max, use.betat = FALSE, 
                                             betat = beta_t, L = LAI, LAI_min = LAI_min,
                                             LAI_max = LAI_max, rac0_min = rac0_min, 
                                             rac0_max = rac0_max, p = P_atm, 
                                             mx = 48e-3, ustar = u_star, hstar = 0.01, 
                                             f0 = 1, h = z_can, SAI = SAI, 
                                             fsnow = fsnow, is.wet = is_wet, 
                                             r.cut0 = r.cut0, rgs = rgs, rgo = rgo, 
                                             co2_scale = CO2_scale_flag)
                        
                    }
                    
                    
                }
                
                ####################################################################
                # Start of the crop module
                # Calculations of carbon-vegetation dynamic
                if (biogeochem_flag) {
                    coarseroot_cn_ratio = liveWood_cn
                    grain_cn_ratio = grain_cn
                    # Change of plant C:N ratio at different phenological stages for crops
                    if (!crop_flag || (crop_flag && !grain_fill_flag)) {
                        # non-crop, and crops before the reproductive stage
                        leaf_cn_ratio = leaf_cn
                        fineroot_cn_ratio = froot_cn
                        stem_cn_ratio = liveWood_cn
                    } else if (crop_flag && grain_fill_flag) {
                        # crops after the reproductive stage
                        leaf_cn_ratio = leaf_cn_final
                        fineroot_cn_ratio = froot_cn_final
                        stem_cn_ratio = stem_cn_final
                    }

                    # Maintenance respiration
                    root_frac_Tsoil_input = if (single_site_flag && use_site_obs_flag && using_site_met_flag && replaced_map_TS_flag) {
                        # MR root fraction weight calculated with specified depth from site TS measurement
                        root_frac_site_Tsoil_pft
                    } else {
                        # MR root fraction weights for the selected mapped soil temperatures
                        root_frac_map_Tsoil_pft
                    }

                    if (main_resp_scheme == 'CLM4.5') {
                        mr_fluxes = f_maintenance_respiration_fluxes_CLM45(root_frac_array = root_frac_Tsoil_input, 
                                                                           T_soil_array = T_soil_array_input, 
                                                                           T_2M = T_2m, 
                                                                           leaf_N = leaf_C / leaf_cn_ratio, 
                                                                           # special case for JULES-crop: livestemC = livestemC + livestemC_resv
                                                                           livestem_N = if (managed_crop_flag && crop_C_partit_scheme == 'JULES') {(livestem_C + livestem_resv_C)/ stem_cn_ratio} else {livestem_C / stem_cn_ratio}, 
                                                                           livecoarseroot_N = livecoarseroot_C / coarseroot_cn_ratio, 
                                                                           fineroot_N = fineroot_C / fineroot_cn_ratio, 
                                                                           grain_N = grain_C / grain_cn_ratio)
                    } else if (main_resp_scheme == 'custom') {
                        # mr_fluxes = f_maintenance_respiration_fluxes_custom(...)
                    }
                    
                    An_timestep = canopy_photosyn$A_can
                    mr_timestep = mr_fluxes$mr_total
                    if (h == 1) {
                        An_daily = 0
                        mr_daily = 0
                    }
                    An_daily = An_daily + An_timestep
                    mr_daily = mr_daily + mr_timestep
                    if (h == 24/dt_hr) {
                        # Daily gross primary productivity (umolCO2 m^-2 s^-1) and maintenance respiration (gC m^-2 s^-1)
                        An_daily = An_daily / (24/dt_hr)
                        mr_daily = mr_daily / (24/dt_hr)
                    }
                    
                    # Plant phonology, allocation of assimilated carbon, plant-carbon budgets, and plant physiological changes 
                    # Time step: 1 day
                    if (h == 24/dt_hr) {
                        
                        # Plant phenology and allocation of assimilated carbon
                        if (evergreen_flag) {
                            evergreen_phenology = f_evergreen_phenology()
                            evergreen_allocation_fluxes = f_evergreen_allocation_fluxes()
                        } else if (stress_decid_flag) {
                            stress_deciduous_phenology = f_stress_deciduous_phenology()
                            stress_deciduous_allocation_fluxes = f_stress_deciduous_allocation_fluxes()
                        } else if (season_decid_flag) {
                            seasonal_deciduous_phenology = f_seasonal_deciduous_phenology()
                            seasonal_deciduous_allocation = f_seasonal_deciduous_allocation_fluxes()
                        } else if (managed_crop_flag) {
                            # prescribed_planting_date_readin are required if get_planting_date_option == 'prescribed-map' or 'prescribed-site'
                            # GDDx_20yr are required if get_GDDmat_method == 'CLM4.5'
                            
                            # Phenology for crop-type PFT (excluding generic crops 'c3_crop' and 'c3_irrigated')
                            crop_phenology = f_crop_phenology(T_10_d = T_10d, T_min_10_d = Tmin_10d, T_soil = T_soil_daily, T2m = T_daily,
                                                              is_maize = maize_flag, is_springwheat = springwheat_flag, is_winterwheat = winterwheat_flag, is_soybean = soybean_flag, is_rice = rice_flag,
                                                              leafC = leaf_C, livestemC = livestem_C, livestemresvC = livestem_resv_C, finerootC = fineroot_C, grainC = grain_C, LAI = LAI, SAI = SAI,
                                                              GDD_T2m = GDDT2m, GDD_Tsoil = GDDTsoil, GDDmat = GDD_mat, GDDrepr = GDD_repr, GDDemer = GDD_emer,
                                                              crop_living_flag = crop_live_flag, crop_planting_flag = crop_plant_flag, leaf_emer_flag = leaf_emergence_flag, grain_filling_flag = grain_fill_flag, harvesting_flag = harvest_flag,
                                                              prescribed_planting_date_readin = if (crop_planting_date_method != 'CLM4.5') {prescribed_planting_date} else {NULL}, planting_jday = day_of_planting, grain_filling_jday = day_of_grain_filling, harvest_jday = day_of_harvest, day_since_crop_senescence = day_since_crop_senes,
                                                              GDD0_20yr = ifelse(exists("GDD0"), yes = GDD0, no = NULL), GDD8_20yr = ifelse(exists("GDD8"), yes = GDD8, no = 10), GDD10_20yr = ifelse(exists("GDD10"), yes = GDD10, no = NULL),
                                                              GDDmat_map_value = GDDmat_map_value, GDDrepr_map_value = GDDrepr_map_value, GDDemer_map_value = GDDemer_map_value,
                                                              hybgdd = GDDmat_max, GDD_baseT = GDD_base_T, GDD_maxIncrease = GDDT2m_change_max, max_growing_season_length = crop_season_length_max, leaf_longevity = leaflong, T_plant_req = avg_T_planting_req, T_min_plant_req = min_T_planting_req, repr_GDDfrac = repr_GDDfraction, emer_GDDfrac = emer_GDDfraction,
                                                              prescribed_min_plant_jday = ifelse(test = at_NH_flag, yes = earliest_planting_doy_NH, no = earliest_planting_doy_SH), prescribed_max_plant_jday = ifelse(test = at_NH_flag, yes = latest_planting_doy_NH, no = latest_planting_doy_SH),
                                                              at_NH_flag = at_NH_flag,
                                                              diagnostic_location = sprintf('PFT %d at %.1f E, %.1f N', pftnum[ipft], lon[i], lat[j]),
                                                              winter_state = if (winterwheat_flag) winter_state else NULL,
                                                              T_min_daily = Tmin_daily,
                                                              T_soil_subdaily = if (winterwheat_flag) as.numeric(TSOIL1[i,j,]) else NULL,
                                                              # Snow affects only optional snow-stress RATER,
                                                              # never the soil-based crown temperature.
                                                              snow_depth = if (single_site_flag && use_site_obs_flag && FLUXNET_flag) NULL else
                                                                  if (exists('SNODP') && all(is.finite(SNODP[i,j,]))) as.numeric(SNODP[i,j,]) else NULL,
                                                              winter_parameters = if (exists('winter_wheat_parameters')) winter_wheat_parameters else list())
                            if (winterwheat_flag) {
                                winter_state = crop_phenology$winter_state
                                winter_wheat_state_next[[ipft]] = winter_state
                            }
                            

                            simulateIJ_crop_phenology_variable_name = c("crop_emergence_flux", "leaf_C_loss_flux", "grain_C_loss_flux", "livestem_C_loss_flux", "livestem_resv_C_loss_flux", "fineroot_C_loss_flux",
                                                                        "crop_live_flag", "crop_plant_flag", "leaf_emergence_flag", "grain_fill_flag", "harvest_flag", "day_since_crop_senes",
                                                                        "day_of_planting", "day_of_grain_filling", "day_of_harvest",
                                                                        "GDDT2m", "GDDTsoil", "GDD_mat", "GDD_repr", "GDD_emer", "DVI",
                                                                        "leaf_C", "grain_C", "fineroot_C", "livestem_C", "livestem_resv_C",
                                                                        "LAI","SAI")
                            f_crop_phenology_output_listvariable_name = c("seedC_to_leafC_flux", "leafC_loss_flux", "grainC_loss_flux", "livestemC_loss_flux", "livestem_resvC_loss_flux", "finerootC_loss_flux",
                                                                          "croplive_flag", "cropplant_flag", "leafemergence_flag", "grainfill_flag", "har_flag", "day_since_crop_senescence",
                                                                          "planting_julianday", "grain_filling_julianday", "harvesting_julianday",
                                                                          "GDD_T2m", "GDD_Tsoil", "GDDmat", "GDDrepr", "GDDemer", "DVI",
                                                                          "leafC", "grainC", "finerootC", "livestemC", "livestemresvC",
                                                                          "LAI_out","SAI_out")
                            
                            if (length(simulateIJ_crop_phenology_variable_name) != length(f_crop_phenology_output_listvariable_name)) {stop("[simulate_ij.R f_crop_phenology] length(simulateIJ_crop_phenology_variable_name) != length(f_crop_phenology_output_listvariable_name)")}
                            for (z in seq(simulateIJ_crop_phenology_variable_name)) {assign(x = simulateIJ_crop_phenology_variable_name[z], value = crop_phenology[[f_crop_phenology_output_listvariable_name[z]]])}
                            rm(z, simulateIJ_crop_phenology_variable_name, f_crop_phenology_output_listvariable_name)
                            
                            # Fluxes of the allocation of assimilated carbon
                            crop_allocation_fluxes = f_crop_allocation_fluxes(A_can_umolm2s1 = An_daily, mr_total = mr_daily, gr_fraction = if (managed_crop_flag) 0.25 else 0.3, 
                                                                              is_maize = maize_flag, is_springwheat = springwheat_flag, is_winterwheat = winterwheat_flag, is_soybean = soybean_flag, is_rice = rice_flag,
                                                                              GDDmat = GDD_mat, GDD_T2m = GDDT2m, GDD_Tsoil = GDDTsoil, GDDemer = GDD_emer, GDDrepr = GDD_repr, DVI_JULES = DVI, 
                                                                              crop_living_flag = crop_live_flag, peak_lai_flag = peak_LAI_flag, grain_filling_flag = grain_fill_flag,
                                                                              astem_leafem = a_stem_leafem, aleaf_leafem = a_leaf_leafem, aleaf = a_leaf, astem = a_stem,
                                                                              bfact = b_factor, arooti = a_root_initial, arootf = a_root_final, astemf = a_stem_final, declfact = GDD_decline_factor, allconss = a_stem_alloc_power, aleaff = a_leaf_final, allconsl = a_leaf_alloc_power, lfemerg = emer_GDDfraction, fleafi = a_leaf_base,
                                                                              vernalization_factor = if (winterwheat_flag) crop_phenology$vernalization_factor else 1,
                                                                              winter_parameters = if (exists('winter_wheat_parameters')) winter_wheat_parameters else list())
                            
                            simulateIJ_crop_allocation_variable_name = c("leaf_C_alloc_flux","fineroot_C_alloc_flux","livestem_C_alloc_flux","livestem_resv_C_alloc_flux","deadstem_C_alloc_flux","livecoarseroot_C_alloc_flux","deadcoarseroot_C_alloc_flux","grain_C_alloc_flux",
                                                                         "a_stem","a_leaf","a_root","a_repr","a_stem_leafem","a_leaf_leafem")
                            f_crop_allocation_output_listvariable_name = c("leaf_carbon_partitioning_flux_gCm2s1","fineroot_carbon_partitioning_flux_gCm2s1","livestem_carbon_partitioning_flux_gCm2s1","livestem_resv_carbon_partitioning_flux_gCm2s1","deadstem_carbon_partitioning_flux_gCm2s1","livecoarseroot_carbon_partitioning_flux_gCm2s1","deadcoarseroot_carbon_partitioning_flux_gCm2s1","grain_carbon_partitioning_flux_gCm2s1",
                                                                           "astem","aleaf","aroot","arepr","astem_em","aleaf_em")
                            if (length(simulateIJ_crop_allocation_variable_name) != length(f_crop_allocation_output_listvariable_name)) {stop("[simulate_ij.R f_crop_phenology] length(simulateIJ_crop_allocation_variable_name) != length(f_crop_allocation_output_listvariable_name)")}
                            for (z in seq(simulateIJ_crop_allocation_variable_name)) {assign(x = simulateIJ_crop_allocation_variable_name[z], value = crop_allocation_fluxes[[f_crop_allocation_output_listvariable_name[z]]])}
                            rm(z, simulateIJ_crop_allocation_variable_name, f_crop_allocation_output_listvariable_name)
                        } # End of the calculation of phenological C fluxes
                        
                        # Updating carbon pool budgets
                        # Some of the C pools are always zero: reserved for natural vegetation
                        plant_Cpool_budgets = f_Cpool_budgets(is_crop = managed_crop_flag, is_evergreen = evergreen_flag, is_stress_decid = stress_decid_flag, is_season_decid = season_decid_flag, 
                                                              is_maize = maize_flag, is_soybean = soybean_flag, is_springwheat = springwheat_flag, is_winterwheat = winterwheat_flag, is_rice = rice_flag,
                                                              grain_filling_flag = if (managed_crop_flag) crop_phenology$grainfill_flag else NA, 
                                                              harvesting_flag = if (managed_crop_flag) crop_phenology$har_flag else NA, 
                                                              DVI = if (managed_crop_flag) crop_phenology$DVI else NA,
                                                              astem = if (managed_crop_flag && crop_transloc_scheme == 'JULES') {crop_allocation_fluxes$astem} else {NA},
                                                              leaf_C_prev = leaf_C, leaf_C_biomass_partitioning_flux_gCm2s1 = leaf_C_alloc_flux, leaf_C_loss_flux_gCm2s1 = leaf_C_loss_flux, seedC_to_leafC_flux_gCm2s1 = crop_emergence_flux,
                                                              livestem_C_prev = livestem_C, livestem_C_biomass_partitioning_flux_gCm2s1 = livestem_C_alloc_flux, livestem_C_loss_flux_gCm2s1 = livestem_C_loss_flux, 
                                                              livestem_resv_C_prev = livestem_resv_C, livestem_resv_C_biomass_partitioning_flux_gCm2s1 = livestem_resv_C_alloc_flux, livestem_resv_C_loss_flux_gCm2s1 = livestem_resv_C_loss_flux,
                                                              deadstem_C_prev = 0, deadstem_C_biomass_partitioning_flux_gCm2s1 = deadstem_C_alloc_flux, deadstem_C_loss_flux_gCm2s1 = 0,
                                                              livecoarseroot_C_prev = 0, livecoarseroot_C_biomass_partitioning_flux_gCm2s1 = livecoarseroot_C_alloc_flux, livecoarseroot_C_loss_flux_gCm2s1 = 0,
                                                              deadcoarseroot_C_prev = 0, deadcoarseroot_C_biomass_partitioning_flux_gCm2s1 = deadcoarseroot_C_alloc_flux, deadcoarseroot_C_loss_flux_gCm2s1 = 0,
                                                              fineroot_C_prev = fineroot_C, fineroot_C_biomass_partitioning_flux_gCm2s1 = fineroot_C_alloc_flux, fineroot_C_loss_flux_gCm2s1 = fineroot_C_loss_flux,
                                                              grain_C_prev = grain_C, grain_C_biomass_partitioning_flux_gCm2s1 = grain_C_alloc_flux, grain_C_loss_flux_gCm2s1 = grain_C_loss_flux,
                                                              leaf_frost_loss_flux_gCm2s1 = if (winterwheat_flag) crop_phenology$leaf_frost_loss_flux else 0,
                                                              winter_carbon_state = if (winterwheat_flag) winter_state$carbon else NULL)
                        if (winterwheat_flag) {
                            winter_state$carbon = plant_Cpool_budgets$winter_carbon_state
                            winter_wheat_state_next[[ipft]] = winter_state
                        }
                        
                        leaf_C = plant_Cpool_budgets$leaf_C_new
                        # fineroot_C = plant_Cpool_budgets$fineroot_C_new
                        livestem_C = plant_Cpool_budgets$livestem_C_new
                        livestem_resv_C = plant_Cpool_budgets$livestem_resv_C_new
                        deadstem_C = plant_Cpool_budgets$deadstem_C_new
                        # livecoarseroot_C = plant_Cpool_budgets$livecoarseroot_C_new
                        # deadcoarseroot_C = plant_Cpool_budgets$deadcoarseroot_C_new
                        # grain_C = plant_Cpool_budgets$grain_C_new
                        
                        # Updating the change of vegetation structure
                        vegetation_structure = f_vegetation_structure(is_crop = crop_flag, is_shrub = shrub_flag, is_evergreen = evergreen_flag, is_stress_decid = stress_decid_flag, is_season_decid = season_decid_flag, is_woody = woody_flag,
                                                                      is_managed_crop = managed_crop_flag, is_maize = maize_flag, is_soybean = soybean_flag, is_rice = rice_flag,
                                                                      slatop = sla_top, dsladlai = dsla_dlai, laimx = LAI_max, ztopmx = ztopmax,
                                                                      leafC = leaf_C, deadstemC = deadstem_C, 
                                                                      livestemC = if (managed_crop_flag && crop_C_partit_scheme == 'JULES') {livestem_C + livestem_resv_C} else {livestem_C},
                                                                      h_top = htop, tlai = LAI, tsai = SAI, 
                                                                      peak_lai_flag = peak_LAI_flag, harvesting_flag = harvest_flag, crop_living_flag = crop_live_flag, crop_DVI = if (managed_crop_flag) {crop_phenology$DVI} else {NA})
                        
                    } # End of the simulation of daily vegetation carbon fluxes and budgets.
                } # End of the simulation of vegetation fluxes and budgets including maintenance respiration.
                
                
                # Outputs (i.e., history data):
                output_assign_df = `colnames<-`(rbind.data.frame(
                    # Canopy-integrated variables:
                    c('A_can_PFT_hist_ijd', 'canopy_photosyn$A_can'),
                    c('R_can_PFT_hist_ijd', 'canopy_photosyn$R_can'),
                    c('g_can_PFT_hist_ijd', 'canopy_photosyn$g_can'),
                    c('CUO_can_PFT_hist_ijd', 'canopy_photosyn$CUO_can'),
                    # Variables for sunlit and shaded leaves separately:
                    c('LAI_sun_PFT_hist_ijd', 'LAI_sun'),
                    c('LAI_sha_PFT_hist_ijd', 'LAI_sha'),
                    c('A_nsun_PFT_hist_ijd', 'canopy_photosyn$A_nsun'),
                    c('A_nsha_PFT_hist_ijd', 'canopy_photosyn$A_nsha'),
                    c('R_dsun_PFT_hist_ijd', 'canopy_photosyn$R_dsun'),
                    c('R_dsha_PFT_hist_ijd', 'canopy_photosyn$R_dsha'),
                    c('g_ssun_PFT_hist_ijd', 'canopy_photosyn$g_ssun'),
                    c('g_ssha_PFT_hist_ijd', 'canopy_photosyn$g_ssha'),
                    c('g_s_PFT_hist_ijd', 'canopy_photosyn$g_s'),
                    c('CUO_sun_PFT_hist_ijd', 'canopy_photosyn$CUO_sun'),
                    c('CUO_sha_PFT_hist_ijd', 'canopy_photosyn$CUO_sha'),
                    # Canopy radiative transfer variables:
                    c('K_b_PFT_hist_ijd', 'K_b'),
                    c('phi_sun_PFT_hist_ijd', 'phi_sun'),
                    c('phi_sha_PFT_hist_ijd', 'phi_sha'),
                    c('I_beam_sun_PFT_hist_ijd', 'I_beam_sun'),
                    c('I_beam_sha_PFT_hist_ijd', 'I_beam_sha'),
                    c('I_diff_sun_PFT_hist_ijd', 'I_diff_sun'),
                    c('I_diff_sha_PFT_hist_ijd', 'I_diff_sha'),
                    c('surf_alb_beam_PFT_hist_ijd', 'surf_alb_beam'),
                    c('surf_alb_diff_PFT_hist_ijd', 'surf_alb_diff'),
                    # Water stress and dynamic soil water bucket variables:
                    c('beta_t_PFT_hist_ijd', 'beta_t'),
                    c('theta_top_PFT_hist_ijd', 'bucket_theta_top_cur'),
                    c('theta_bot_PFT_hist_ijd', 'bucket_theta_bot_cur'),
                    c('theta_root_PFT_hist_ijd', 'bucket_theta_root_cur'),
                    c('GWETTOP_PFT_hist_ijd', 'bucket_sw_top_cur'),
                    c('GWETROOT_PFT_hist_ijd', 'bucket_sw_root_cur'),
                    c('soil_wetness_top_bucket_PFT_hist_ijd', 'bucket_sw_top_cur'),
                    c('soil_wetness_bot_bucket_PFT_hist_ijd', 'bucket_sw_bot_cur'),
                    c('SWE_PFT_hist_ijd', 'bucket_SWE_cur'),
                    c('ET_transp_PFT_hist_ijd', 'bucket_ET_transp_cur'),
                    c('ET_evap_PFT_hist_ijd', 'bucket_ET_evap_cur'),
                    c('surf_runoff_PFT_hist_ijd', 'bucket_surf_runoff_cur'),
                    c('deep_drain_PFT_hist_ijd', 'bucket_deep_drain_cur'),
                    # Variables related to dry deposition:
                    c('v_d_PFT_hist_ijd', 'v_d$v_d'),
                    c('r_a_PFT_hist_ijd', 'v_d$r_a'),
                    c('r_b_PFT_hist_ijd', 'v_d$r_b'),
                    c('r_s_PFT_hist_ijd', 'v_d$r_s'),
                    c('r_cut_PFT_hist_ijd', 'v_d$r_cut'),
                    c('ra_lower_canopy_PFT_hist_ijd', 'v_d$ra_dc'),
                    c('rc_ground_PFT_hist_ijd', 'v_d$rgx'),
                    c('ra_ground_PFT_hist_ijd', 'v_d$ra_g'),
                    c('rc_lower_canopy_PFT_hist_ijd', 'v_d$rclx'),
                    c('is_wet_hist_ijd', 'is_wet'),
                    c('g_par_hist_PFT_ijd', 'v_d$g_par'),
                    c('g_t_hist_PFT_ijd', 'v_d$g_t'),
                    c('g_w_hist_PFT_ijd', 'v_d$g_w'),
                    c('g_vpd_hist_PFT_ijd', 'v_d$g_vpd'),
                    c('f_snow_hist_PFT_ijd', 'v_d$fsnow'),
                    # Canopy air micrometeorological variables:
                    c('T_a_hist_ijd', 'T_a'),
                    c('q_a_hist_ijd', 'q_a'),
                    # Dataframe settings
                    stringsAsFactors = FALSE), c('output_hist_name', 'assign_string'))
                
                # Additional outputs in the crop model
                if (biogeochem_flag) {
                    if (evergreen_flag) {
                        alloc_prefix = 'evergreen_allocation_fluxes'
                    } else if (season_decid_flag) {
                        alloc_prefix = 'seasonal_deciduous_allocation_fluxes'
                    } else if (stress_decid_flag) {
                        alloc_prefix = 'stress_deciduous_allocation_fluxes'
                    } else if (managed_crop_flag) {
                        alloc_prefix = 'crop_allocation_fluxes'
                    }
                    
                    output_assign_df = rbind.data.frame(output_assign_df,
                                                        # Maintenance respirations
                                                        c('mr_leaf_PFT_hist_ijd','mr_fluxes$mr_leaf'),
                                                        c('mr_fineroot_PFT_hist_ijd','mr_fluxes$mr_fineroot'),
                                                        c('mr_livestem_PFT_hist_ijd','mr_fluxes$mr_livestem'),
                                                        c('mr_livecoarseroot_PFT_hist_ijd','mr_fluxes$mr_coarseroot'),
                                                        c('mr_grain_PFT_hist_ijd','mr_fluxes$mr_grain'),
                                                        c('mr_total_PFT_hist_ijd','mr_fluxes$mr_total'),
                                                        # Vegetation physiology
                                                        c('LAI_PFT_hist_ijd',if (!using_site_LAI_flag) {'vegetation_structure$tlai'} else {'LAI_today'}),
                                                        c('SAI_PFT_hist_ijd','vegetation_structure$tsai'),
                                                        c('htop_PFT_hist_ijd','vegetation_structure$canopy_top'),
                                                        c('hbot_PFT_hist_ijd','vegetation_structure$canopy_bottom'),
                                                        # Carbon pools
                                                        c('leafC_PFT_hist_ijd', 'plant_Cpool_budgets$leaf_C_new'),
                                                        c('finerootC_PFT_hist_ijd', 'plant_Cpool_budgets$fineroot_C_new'),
                                                        c('livestemC_PFT_hist_ijd', 'plant_Cpool_budgets$livestem_C_new'),
                                                        c('livestemC_resv_PFT_hist_ijd', 'plant_Cpool_budgets$livestem_resv_C_new'),
                                                        c('deadstemC_PFT_hist_ijd', 'plant_Cpool_budgets$deadstem_C_new'),
                                                        c('livecoarserootC_PFT_hist_ijd', 'plant_Cpool_budgets$livecoarseroot_C_new'),
                                                        c('deadcoarserootC_PFT_hist_ijd', 'plant_Cpool_budgets$deadcoarseroot_C_new'),
                                                        c('grainC_PFT_hist_ijd', 'plant_Cpool_budgets$grain_C_new'),
                                                        # GPP, NPP, biomass partitioning fluxes
                                                        c('GPP_PFT_hist_ijd', paste0(alloc_prefix,'$daily_mean_GPP')),
                                                        c('NPP_PFT_hist_ijd', paste0(alloc_prefix,'$daily_mean_NPP')),
                                                        c('leafC_alloc_PFT_hist_ijd', paste0(alloc_prefix,'$leaf_carbon_partitioning_flux_gCm2s1')),
                                                        c('finerootC_alloc_PFT_hist_ijd', paste0(alloc_prefix,'$fineroot_carbon_partitioning_flux_gCm2s1')),
                                                        c('livestemC_alloc_PFT_hist_ijd', paste0(alloc_prefix,'$livestem_carbon_partitioning_flux_gCm2s1')),
                                                        c('deadstemC_alloc_PFT_hist_ijd', paste0(alloc_prefix,'$deadstem_carbon_partitioning_flux_gCm2s1')),
                                                        c('livecoarserootC_alloc_PFT_hist_ijd', paste0(alloc_prefix,'$livecoarseroot_carbon_partitioning_flux_gCm2s1')),
                                                        c('deadcoarserootC_alloc_PFT_hist_ijd', paste0(alloc_prefix,'$deadcoarseroot_carbon_partitioning_flux_gCm2s1')),
                                                        c('grainC_alloc_PFT_hist_ijd', paste0(alloc_prefix,'$grain_carbon_partitioning_flux_gCm2s1')),
                                                        # Crop phenology
                                                        c('winter_Tcrown_PFT_hist_ijd', if (winterwheat_flag) 'crop_phenology$crown_temperature_C' else 'NA_real_'),
                                                        c('winter_LT50_PFT_hist_ijd', if (winterwheat_flag) 'crop_phenology$LT50' else 'NA_real_'),
                                                        c('winter_VD_PFT_hist_ijd', if (winterwheat_flag) 'crop_phenology$vernalization_days' else 'NA_real_'),
                                                        c('winter_VF_PFT_hist_ijd', if (winterwheat_flag) 'crop_phenology$vernalization_factor' else 'NA_real_'),
                                                        c('winter_WDD_PFT_hist_ijd', if (winterwheat_flag) 'crop_phenology$WDD' else 'NA_real_'),
                                                        c('winter_survival_PFT_hist_ijd', if (winterwheat_flag) 'crop_phenology$survival_probability' else 'NA_real_'),
                                                        c('winter_snow_stress_available_PFT_hist_ijd', if (winterwheat_flag) 'crop_phenology$cold_snow_stress_available' else 'NA_real_'),
                                                        c('leafC_frost_to_litter_PFT_hist_ijd', if (winterwheat_flag) 'plant_Cpool_budgets$leaf_frost_to_litter_flux' else '0'),
                                                        c('winter_litter_C_PFT_hist_ijd', if (winterwheat_flag) 'plant_Cpool_budgets$litter_C_new' else 'NA_real_'),
                                                        c('winter_harvested_C_PFT_hist_ijd', if (winterwheat_flag) 'plant_Cpool_budgets$harvested_C_total' else 'NA_real_'),
                                                        c('winter_C_balance_error_PFT_hist_ijd', if (winterwheat_flag) 'plant_Cpool_budgets$carbon_balance_error' else 'NA_real_'),
                                                        c('GDDT2m_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$GDD_T2m')),
                                                        c('GDDTsoil_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$GDD_Tsoil')),
                                                        c('GDDmat_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$GDDmat')),
                                                        c('GDDrepr_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$GDDrepr')),
                                                        c('GDDemer_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$GDDemer')),
                                                        c('crop_live_flag_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(FALSE), no = 'crop_phenology$croplive_flag')),
                                                        c('crop_plant_flag_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(FALSE), no = 'crop_phenology$cropplant_flag')),
                                                        c('leaf_emergence_flag_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(FALSE), no = 'crop_phenology$leafemergence_flag')),
                                                        c('grain_fill_flag_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(FALSE), no = 'crop_phenology$grainfill_flag')),
                                                        c('harvest_flag_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(FALSE), no = 'crop_phenology$har_flag')),
                                                        c('peak_LAI_flag_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(FALSE), no = 'vegetation_structure$peak_lai_flag')),
                                                        c('day_of_planting_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$planting_julianday')),
                                                        c('day_of_grain_filling_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$grain_filling_julianday')),
                                                        c('day_of_harvesting_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$harvesting_julianday')),
                                                        c('day_since_crop_senescence_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$day_since_crop_senescence')),
                                                        # Carbon allocation coefficients (CLM4.5)
                                                        c('aleaf_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_allocation_fluxes$aleaf')),
                                                        c('aleaf_leafem_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_allocation_fluxes$aleaf_em')),
                                                        c('astem_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_allocation_fluxes$astem')),
                                                        c('astem_leafem_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_allocation_fluxes$astem_em')),
                                                        c('aroot_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_allocation_fluxes$aroot')),
                                                        c('arepr_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_allocation_fluxes$arepr'))
                    )
                    
                    # if (O3_damage_flag & O3_damage_scheme == 'Lombardozzi' & O3_sensitivity == 'custom') {
                    #     output_assign_df = rbind.data.frame(output_assign_df,
                    #                                         c('CUO_grainfill_PFT_hist_ijd', ifelse(test = ipft < 18, yes = as.character(NA), no = 'crop_phenology$CUO_grainfill')))
                    # } else {
                    #     output_assign_df = rbind.data.frame(output_assign_df,
                    #                                         c('CUO_grainfill_PFT_hist_ijd', 'NA'))
                    # }
                }
                
                # Assign outputs: 
                for (ivar in seq_along(var_name$variable_name)) {
                    output_var =  paste0(var_name$variable_name[ivar], if (any(var_name$res_level[ivar] == c('PFT', 'PFT_daily'))) '_PFT_hist_ijd' else if (var_name$res_level[ivar] == 'grid') '_hist_ijd')
                    
                    # Assigning PFT_daily variables only at the last time step of a simulation day, hourly variable types are not affected
                    if (var_name$res_level[ivar] != 'PFT_daily' || h == 24/dt_hr) {
                        current_assign = output_assign_df[match(output_var, output_assign_df$output_hist_name),]
                        temp_var = get(current_assign$output_hist_name)
                        if (var_name$res_level[ivar] == 'PFT') {
                            temp_var[ipft,h] = eval(parse(text = current_assign$assign_string))
                        } else if (var_name$res_level[ivar] == 'grid') {
                            temp_var[h] = eval(parse(text = current_assign$assign_string))
                        } else if (var_name$res_level[ivar] == 'PFT_daily') {
                            temp_var[ipft] = eval(parse(text = current_assign$assign_string))
                        }    
                        assign(x = current_assign$output_hist_name, value = temp_var)
                    }
                } ; rm(ivar, output_var, current_assign)
                
                # Assign missing essential outputs needed for next time step:
                # Cumulative ozone uptake:
                if (O3_damage_flag) {
                    for (out_var in c('CUO_sun_PFT_hist_ijd', 'CUO_sha_PFT_hist_ijd')) {
                        current_assign = output_assign_df[match(out_var, output_assign_df$output_hist_name),]
                        temp_var = get(current_assign$output_hist_name)
                        temp_var[ipft,h] = eval(parse(text = current_assign$assign_string))
                        assign(x = current_assign$output_hist_name, value = temp_var)
                    }
                    rm(out_var, current_assign)
                }
                
                # Essential outputs needed for the next time step in the crop model
                if (biogeochem_flag && h == 24/dt_hr) {
                    BGC_temp_var_vec = c('LAI_PFT_hist_ijd', 'SAI_PFT_hist_ijd', 'htop_PFT_hist_ijd',
                                         'leafC_PFT_hist_ijd', 'finerootC_PFT_hist_ijd', 'livestemC_PFT_hist_ijd', 'livestemC_resv_PFT_hist_ijd', 'deadstemC_PFT_hist_ijd', 'livecoarserootC_PFT_hist_ijd', 'deadcoarserootC_PFT_hist_ijd', 'grainC_PFT_hist_ijd',
                                         'GDDT2m_PFT_hist_ijd', 'GDDTsoil_PFT_hist_ijd', 'GDDmat_PFT_hist_ijd', 'GDDemer_PFT_hist_ijd', 'GDDrepr_PFT_hist_ijd',
                                         'crop_live_flag_PFT_hist_ijd', 'crop_plant_flag_PFT_hist_ijd', 'leaf_emergence_flag_PFT_hist_ijd', 'grain_fill_flag_PFT_hist_ijd', 'harvest_flag_PFT_hist_ijd', 'peak_LAI_flag_PFT_hist_ijd',
                                         'day_of_planting_PFT_hist_ijd', 'day_of_grain_filling_PFT_hist_ijd', 'day_of_harvesting_PFT_hist_ijd', 'day_since_crop_senescence_PFT_hist_ijd',
                                         'astem_PFT_hist_ijd', 'aleaf_PFT_hist_ijd', 'astem_leafem_PFT_hist_ijd', 'aleaf_leafem_PFT_hist_ijd')
                    for (out_var in BGC_temp_var_vec) {
                        current_assign = output_assign_df[match(out_var, output_assign_df$output_hist_name),]
                        temp_var = get(current_assign$output_hist_name)
                        temp_var[ipft] = eval(parse(text = current_assign$assign_string))
                        assign(x = current_assign$output_hist_name, value = temp_var)
                    }
                    
                    # if (O3_damage_flag & O3_damage_scheme == 'Lombardozzi' & O3_sensitivity == 'custom') {
                    #     BGC_ozone_temp_var_vec = c('CUO_grainfill_PFT_hist_ijd')
                    #     
                    #     for (out_var in BGC_ozone_temp_var_vec) {
                    #         current_assign = output_assign_df[match(out_var, output_assign_df$output_hist_name),]
                    #         temp_var = get(current_assign$output_hist_name)
                    #         temp_var[ipft] = eval(parse(text = current_assign$assign_string))
                    #         assign(x = current_assign$output_hist_name, value = temp_var)
                    #     }
                    #     rm(BGC_ozone_temp_var_vec)
                    # }
                    
                    rm(out_var, current_assign, BGC_temp_var_vec)
                }
            } # End of simulation for a hour.
            if (bucket_active_flag) {
                if (pft_bucket_col_type == 'isolated_crop') {
                    bucket_crop_state_next[[ipft]] = pft_bucket_state
                } else if (pft_bucket_col_type == 'shared_natural') {
                    if (length(candidate_nat_ipfts) == 1L) {
                        bucket_nat_state_next = pft_bucket_state
                    } else {
                        nat_rec[[as.character(ipft)]] = pft_nat_rec
                    }
                }
            }
        }  # else (!low_PFT_frac)
    } # End of simulation for a PFT.

    # Update shared natural soil column across multiple active natural PFTs using
    # fraction-weighted average canopy conductance, LAI, SAI, and root water uptake:
    if (bucket_active_flag && length(candidate_nat_ipfts) >= 2L && length(active_nat_ipfts) > 0L) {
        nat_fracs = pmax(0.0, PFT_frac[i, j, active_nat_ipfts])
        nat_weights = if (sum(nat_fracs) > 0) {
            nat_fracs / sum(nat_fracs)
        } else {
            rep(1.0 / length(active_nat_ipfts), length(active_nat_ipfts))
        }
        n_hr_nat = 24 / dt_hr
        nat_state_cur = bucket_nat_state_start
        nat_ET_day = list(T1 = numeric(n_hr_nat), T2 = numeric(n_hr_nat), E = numeric(n_hr_nat))
        ref_rec = nat_rec[[as.character(active_nat_ipfts[1L])]]

        for (hh in seq_len(n_hr_nat)) {
            b_step = f_bucket_step(
                state = nat_state_cur,
                prec_tot_kgm2s = cell_prec_tot_vec[hh],
                prec_sno_kgm2s = cell_prec_sno_vec[hh],
                T_2m = cell_T2m_vec[hh], dt = dt,
                runoff_frac_day = nat_f_ro_day,
                soil_params = cell_bucket_soil_params,
                snow_flag = bucket_snow_on, snow_melt_factor = bucket_melt_fac
            )
            nat_state_cur = b_step$state

            g_can_bar = sum(vapply(seq_along(active_nat_ipfts), function(k) {
                nat_weights[k] * nat_rec[[as.character(active_nat_ipfts[k])]]$g_can[hh]
            }, numeric(1)))
            LAI_bar = sum(vapply(seq_along(active_nat_ipfts), function(k) {
                nat_weights[k] * nat_rec[[as.character(active_nat_ipfts[k])]]$LAI[hh]
            }, numeric(1)))
            SAI_bar = sum(vapply(seq_along(active_nat_ipfts), function(k) {
                nat_weights[k] * nat_rec[[as.character(active_nat_ipfts[k])]]$SAI[hh]
            }, numeric(1)))
            albedo_bar = sum(vapply(seq_along(active_nat_ipfts), function(k) {
                nat_weights[k] * nat_rec[[as.character(active_nat_ipfts[k])]]$albedo[hh]
            }, numeric(1)))
            w1_bar = sum(vapply(seq_along(active_nat_ipfts), function(k) {
                nat_weights[k] * nat_rec[[as.character(active_nat_ipfts[k])]]$w1[hh]
            }, numeric(1)))
            w2_bar = sum(vapply(seq_along(active_nat_ipfts), function(k) {
                nat_weights[k] * nat_rec[[as.character(active_nat_ipfts[k])]]$w2[hh]
            }, numeric(1)))

            b_et = f_bucket_ET(
                g_can = g_can_bar, g_ah = ref_rec$g_ah[hh],
                LAI = LAI_bar, SAI = SAI_bar,
                swgdn = ref_rec$swr[hh], T_a = ref_rec$T_a[hh], e_a = ref_rec$e_a[hh],
                P_atm = ref_rec$P_atm[hh], rho_atm = ref_rec$rho_atm[hh],
                cldtot = ref_rec$cldtot[hh], albedo = albedo_bar,
                theta_top = nat_state_cur$theta_top, SWE_mm = nat_state_cur$SWE,
                soil_params = cell_bucket_soil_params, dt = dt,
                w_root1_override = w1_bar, w_root2_override = w2_bar
            )
            nat_state_cur$T1_prev = b_et$T1_mm
            nat_state_cur$T2_prev = b_et$T2_mm
            nat_state_cur$E_prev = b_et$E_soil_mm
            nat_ET_day$T1[hh] = b_et$T1_mm
            nat_ET_day$T2[hh] = b_et$T2_mm
            nat_ET_day$E[hh] = b_et$E_soil_mm

            nat_theta_root_hh = (nat_state_cur$theta_top * cell_bucket_soil_params$top$dz_mm +
                                 nat_state_cur$theta_bot * cell_bucket_soil_params$bot$dz_mm) /
                                cell_bucket_soil_params$dz_tot_mm
            nat_sw_top_hh = nat_state_cur$theta_top / cell_bucket_soil_params$top$theta_sat
            nat_sw_bot_hh = nat_state_cur$theta_bot / cell_bucket_soil_params$bot$theta_sat
            nat_sw_root_hh = nat_theta_root_hh / cell_bucket_soil_params$theta_sat_bulk

            if (exists('theta_top_PFT_hist_ijd')) theta_top_PFT_hist_ijd[active_nat_ipfts, hh] = nat_state_cur$theta_top
            if (exists('theta_bot_PFT_hist_ijd')) theta_bot_PFT_hist_ijd[active_nat_ipfts, hh] = nat_state_cur$theta_bot
            if (exists('theta_root_PFT_hist_ijd')) theta_root_PFT_hist_ijd[active_nat_ipfts, hh] = nat_theta_root_hh
            if (exists('GWETTOP_PFT_hist_ijd')) GWETTOP_PFT_hist_ijd[active_nat_ipfts, hh] = nat_sw_top_hh
            if (exists('GWETROOT_PFT_hist_ijd')) GWETROOT_PFT_hist_ijd[active_nat_ipfts, hh] = nat_sw_root_hh
            if (exists('soil_wetness_top_bucket_PFT_hist_ijd')) {
                soil_wetness_top_bucket_PFT_hist_ijd[active_nat_ipfts, hh] = nat_sw_top_hh
            }
            if (exists('soil_wetness_bot_bucket_PFT_hist_ijd')) {
                soil_wetness_bot_bucket_PFT_hist_ijd[active_nat_ipfts, hh] = nat_sw_bot_hh
            }
            if (exists('SWE_PFT_hist_ijd')) SWE_PFT_hist_ijd[active_nat_ipfts, hh] = nat_state_cur$SWE
            if (exists('ET_transp_PFT_hist_ijd')) ET_transp_PFT_hist_ijd[active_nat_ipfts, hh] = b_et$T_tot_mm / dt_hr
            if (exists('ET_evap_PFT_hist_ijd')) ET_evap_PFT_hist_ijd[active_nat_ipfts, hh] = b_et$E_soil_mm / dt_hr
            if (exists('surf_runoff_PFT_hist_ijd')) surf_runoff_PFT_hist_ijd[active_nat_ipfts, hh] = b_step$Q_surf_mm / dt_hr
            if (exists('deep_drain_PFT_hist_ijd')) deep_drain_PFT_hist_ijd[active_nat_ipfts, hh] = b_step$D2_mm / dt_hr
        }
        bucket_nat_state_next = nat_state_cur
        bucket_nat_ET_next_day = nat_ET_day
    }
    
    # End of simulation for all PFTs for a single lon/lat.
    success = TRUE
    
    # Save temporary data needed for next time step:
    temp_env = new.env()
    temp_env$T_daily_ijd = T_daily
    temp_env$T_dailymin_ijd = Tmin_daily
    if (O3_damage_flag) {
        temp_env$CUO_sun_PFT_lasthd_ijd = CUO_sun_PFT_hist_ijd[,24/dt_hr]
        temp_env$CUO_sha_PFT_lasthd_ijd = CUO_sha_PFT_hist_ijd[,24/dt_hr]
        temp_env$CUO_can_PFT_lasthd_ijd = CUO_can_PFT_hist_ijd[,24/dt_hr]
    }
    if (bucket_active_flag) {
        temp_env$bucket_nat_state_lasthd_ijd = bucket_nat_state_next
        temp_env$bucket_nat_ET_day_lasthd_ijd = bucket_nat_ET_next_day
        temp_env$bucket_crop_state_PFT_lasthd_ijd = bucket_crop_state_next
    }
    
    # Temporary data needed in the crop model
    if (biogeochem_flag) {
        # Physiology
        # Saved as a list so each PFT retains dates, raw GDD, vernalization,
        # emergence latch and five-day planting-temperature history.
        temp_env$winter_wheat_state_PFT_lasthd_ijd = winter_wheat_state_next
        temp_env$tlai_PFT_lasthd_ijd = LAI_PFT_hist_ijd
        temp_env$tsai_PFT_lasthd_ijd = SAI_PFT_hist_ijd
        temp_env$htop_PFT_lasthd_ijd = htop_PFT_hist_ijd
        # Carbon pools
        temp_env$leafC_PFT_lasthd_ijd = leafC_PFT_hist_ijd
        temp_env$frootC_PFT_lasthd_ijd = finerootC_PFT_hist_ijd
        temp_env$livestemC_PFT_lasthd_ijd = livestemC_PFT_hist_ijd
        temp_env$livestemC_resv_PFT_lasthd_ijd = livestemC_resv_PFT_hist_ijd
        temp_env$deadstemC_PFT_lasthd_ijd = deadstemC_PFT_hist_ijd
        temp_env$livecrootC_PFT_lasthd_ijd = livecoarserootC_PFT_hist_ijd
        temp_env$deadcrootC_PFT_lasthd_ijd = deadcoarserootC_PFT_hist_ijd
        temp_env$grainC_PFT_lasthd_ijd = grainC_PFT_hist_ijd
        # GDD, phenology and day of planting/harvesting
        temp_env$GDDT2m_PFT_lasthd_ijd = GDDT2m_PFT_hist_ijd
        temp_env$GDDTsoil_PFT_lasthd_ijd = GDDTsoil_PFT_hist_ijd
        temp_env$GDDmat_PFT_lasthd_ijd = GDDmat_PFT_hist_ijd
        temp_env$GDDemer_PFT_lasthd_ijd = GDDemer_PFT_hist_ijd
        temp_env$GDDrepr_PFT_lasthd_ijd = GDDrepr_PFT_hist_ijd
        temp_env$crop_live_flag_PFT_lasthd_ijd = crop_live_flag_PFT_hist_ijd
        temp_env$crop_plant_flag_PFT_lasthd_ijd = crop_plant_flag_PFT_hist_ijd
        temp_env$leaf_emergence_flag_lasthd_ijd = leaf_emergence_flag_PFT_hist_ijd
        temp_env$grain_fill_flag_lasthd_ijd = grain_fill_flag_PFT_hist_ijd
        temp_env$harvest_flag_lasthd_ijd = harvest_flag_PFT_hist_ijd
        temp_env$peak_LAI_flag_lasthd_ijd = peak_LAI_flag_PFT_hist_ijd
        temp_env$planting_jday_lasthd_ijd = day_of_planting_PFT_hist_ijd
        temp_env$grain_filling_jday_lasthd_ijd = day_of_grain_filling_PFT_hist_ijd
        temp_env$harvesting_jday_lasthd_ijd = day_of_harvesting_PFT_hist_ijd
        temp_env$day_since_crop_senescence_lasthd_ijd = day_since_crop_senescence_PFT_hist_ijd
        # Biomass allocation coefficients
        temp_env$astem_PFT_lasthd_ijd = astem_PFT_hist_ijd
        temp_env$aleaf_PFT_lasthd_ijd = aleaf_PFT_hist_ijd
        temp_env$astem_leafem_PFT_lasthd_ijd = astem_leafem_PFT_hist_ijd
        temp_env$aleaf_leafem_PFT_lasthd_ijd = aleaf_leafem_PFT_hist_ijd
        
        # if (O3_damage_flag & O3_damage_scheme == 'Lombardozzi' & O3_sensitivity == 'custom') {
        #     temp_env$CUO_grainfill_PFT_lasthd_ijd = CUO_grainfill_PFT_hist_ijd
        # }
    }
    filename = paste0(simulation_dir, 'temp_data/temp_', YYYY, MM, DD, '/temp_i', i_str, '_j', j_str, '.RData')
    save(list = ls(temp_env), envir = temp_env, file = filename)
    
    # Save output history data as a list for all c(i, j) for each d:
    # Note that there is an additional output "success" at the end that is not defined in "var_list".
    
    output = `names<-`(x = as.list(rep_len(x = NA, length = length(paste(var_name$variable_name)))), value = paste(var_name$variable_name))
    output_list_name = c()
    for (ivar in seq_along(var_name$variable_name)) {
        current_var = var_name$variable_name[ivar]
        output[[var_name$variable_name[ivar]]] = get(paste0(current_var, ifelse(any(var_name$res_level[ivar] == c('PFT', 'PFT_daily')), '_PFT', ''), '_hist_ijd'))
        output_list_name = c(output_list_name, paste0(current_var, ifelse(any(var_name$res_level[ivar] ==  c('PFT', 'PFT_daily')), '_PFT', ''), '_hist'))
    }
    names(output) = output_list_name
    output[["success"]] = success
    rm(current_var, ivar, output_list_name)
    
    # # Save output history data externally for each c(i, j, d):
    # filename = paste0(hist_data_dir, hist_name, '/hist_', YYYY, MM, DD, '/hist_i', i_str, '_j', j_str, '.RData')
    # save(list=c(ls(pattern='_hist_ijd'), 'lon', 'lat', 'i', 'j', 'current_date'), file=filename)
    # output = success
    return(output)
    
}

###############################################################################

# Function to check and reshape a list of hourly history data into lon-lat gridded format for each simulation day:

f_hist_reshape = function(ij, hist_ij, err_check_only=FALSE) {
    
    # "ij" and "hist_ij" are list objects defined in "execution.R" and returned by function "f_simulate_ij", respectively.
    # It requires variables and parameters defined in the global environment.
    # It includes error checking.
    
    err_num = 0
    err_hist_ij = list()
    err_msg = NULL
    
    if (!err_check_only) hist_grid = array(NaN, dim = c(length(ind_lon), length(ind_lat), length(pftname), 24/dt_hr, nrow(var_name)))
    
    # Put in values of variables:
    for (n in 1:length(ij)) {
        
        i = ij[[n]][1]
        j = ij[[n]][2]
        ind_i = i - (ind_lon[1] - 1)
        ind_j = j - (ind_lat[1] - 1)
        if (nchar(i) > 3) stop('Max i >= 1000!')
        i_str = paste0(paste0(rep(0, 3-nchar(i)), collapse = ''), i)
        if (nchar(j) > 3) stop('Max j >= 1000!')
        j_str = paste0(paste0(rep(0, 3-nchar(j)), collapse = ''), j)
        
        if (is.atomic(hist_ij[[n]])) {
            
            # Record error message in "hist_ij":
            err_num = err_num + 1
            err_hist_ij[[err_num]] = hist_ij[[n]]
            
            # Error happened in simulation for this c(i, j, d). Mark down:
            new_msg = paste0('Error on ', YYYY, '/', MM, '/', DD, ': i = ', i_str, '; j = ', j_str, '; n = ', as.character(n))
            # print(new_msg, quote=FALSE)
            err_msg = c(err_msg, new_msg)
            
        } else {
            if (!err_check_only) {
                for (v in 1:nrow(var_name)) {
                    if (var_name[v,4] == 'grid') {
                        hist_grid[ind_i,ind_j,1,,v] = hist_ij[[n]][[v]] 
                    } else if (var_name[v,4] == 'PFT') {
                        hist_grid[ind_i,ind_j,,,v] = hist_ij[[n]][[v]]
                    } else if (var_name[v,4] == 'PFT_daily') {
                        hist_grid[ind_i,ind_j,,24,v] = hist_ij[[n]][[v]]
                    }
                }
            }
        }
        
    }
    # Done with all ij.
    # Return output:
    output = list(hist_grid = hist_grid, err_hist_ij = err_hist_ij, err_msg = err_msg)
    return(output)
    
}

###############################################################################

# Function to reshape hourly data array that consists of data for multiple days (applicable only for the debugging mode):

f_hourly_reshape = function(hist_grid, dim_day=3, dim_hr=5) {
    
    # This function reshapes the default hourly data output in the debugging mode by combining the two temporal dimensions (days and hours) into one single dimension of consecutive hours.
    # For this function to work, "dim_day" has to be 3 and "dim_hr" has to be either 4 or 5.
    
    dim_hist = dim(hist_grid)
    dim_hist_new = dim_hist[-dim_day]
    if (dim_day < dim_hr) dim_hr_new = dim_hr - 1 else stop('Dimensions are not correct!')
    dim_hist_new[dim_hr_new] = dim_hist[dim_day]*dim_hist[dim_hr]
    hist_new = array(NaN, dim = dim_hist_new)
    
    # Looping over simulation days:
    for (d in 1:dim_hist[dim_day]) {
        ind_hr = ((d - 1)*dim_hist[dim_hr] + 1):((d - 1)*dim_hist[dim_hr] + dim_hist[dim_hr])
        if (dim_day == 3 & dim_hr_new == 4) {
            hist_new[,,,ind_hr,] = hist_grid[,,d,,,]
        } else if (dim_day == 3 & dim_hr_new == 3) {
            hist_new[,,ind_hr,] = hist_grid[,,d,,]
        } else {
            stop('Dimensions are not correct!')
        }
    }
    
    return(hist_new)
    
}

###############################################################################
### End of module
###############################################################################
