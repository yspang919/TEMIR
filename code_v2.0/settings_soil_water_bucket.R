################################################################################
### Soil water bucket model settings for TEMIR v2.0
################################################################################

# Copy this script into each simulation folder via initialize_TEMIR_v2.0.R.
# Execution loads this file only when soil_water_model == 'bucket' in input_TEMIR.R.
#
# Column architecture (automatic, no manual PFT toggle needed):
#   1. Irrigated PFTs (irrigated == 1, e.g., c3_irrigated, irrigated_corn,
#      irrigated_soybean, irrigated cereals): hydrology is skipped and beta_t = 1
#      (theoretical unstressed yield). For deficit / partial irrigation where
#      applied irrigation amounts are known, run the rainfed crop PFT and add
#      the irrigation flux into PRECTOT.
#   2. Managed rainfed crop PFTs (PFT_number >= 17, plus imported rainfed crops):
#      each crop PFT automatically gets its own isolated 2-layer soil column.
#   3. Natural / unmanaged rainfed vegetation PFTs (PFT_number 1..15):
#      share one common 2-layer natural soil column per grid cell, with canopy
#      conductance (g_can), LAI, SAI, and root water uptake weighted by each
#      active natural PFT's area fraction.

# ------------------------------------------------------------------------------
# 1. Initial soil moisture on start_date (when continue_flag == FALSE)
# ------------------------------------------------------------------------------
# Options for bucket_init_method:
#   - 'fc'     : Start both layers at field capacity (theta_fc, ~ -33 kPa).
#                Recommended when SWC is unavailable (e.g., AgMIP Phase 2);
#                pair with a 1-6 month pre-planting spin-up when possible.
#   - 'MERRA2' : Initialize at Hour 1 of Day 1 from the background meteorological
#                map's GWETTOP and GWETROOT (also accepts 'map' as an alias),
#                then evolve freely from precipitation and ET thereafter.
#   - numeric  : A number in (0, 1] (or length-2 vector c(top, bottom)) giving
#                initial relative soil wetness (theta / theta_sat).
bucket_init_method = 'fc'

# ------------------------------------------------------------------------------
# 2. Surface runoff parameterization
# ------------------------------------------------------------------------------
# Options for bucket_runoff_method:
#   - 'SCS_CN'     : USDA Soil Conservation Service Curve Number method applied
#                    to daily liquid water input, adjusted for topsoil antecedent
#                    wetness (USDA-NRCS, 2004, NEH Part 630 Ch. 9-10; continuous
#                    AMC-I/III scaling following EPIC/SWAT: Williams et al., 1984;
#                    Neitsch et al., 2011), plus saturation-excess overflow.
#                    Recommended default: captures storm runoff on clay/loam soils
#                    and behaves consistently even when daily rainfall is split
#                    uniformly across 24 hours (hourly = daily / 24, e.g. AgMIP).
#   - 'sat_excess' : Saturation-excess ("overflowing cup") runoff only; all water
#                    infiltrates until topsoil exceeds porosity (theta_sat).
bucket_runoff_method = 'SCS_CN'

# Optional site-specific override for AMC-II Curve Number CN2 (range 30 to 98).
# Leave NA_real_ to derive CN2 automatically from soil hydraulic properties
# (mapped across USDA TR-55 Hydrologic Soil Groups A-D; USDA-NRCS, 1986).
bucket_CN2_override = NA_real_

# ------------------------------------------------------------------------------
# 3. Snow accumulation and degree-day snowmelt
# ------------------------------------------------------------------------------
# If TRUE, snowfall (from PRECSNO when available and not overridden by site rain
# gauges, otherwise PRECTOT when T2M <= 273.15 K) accumulates in snowpack SWE
# (mm), melts above 0 degC, and suppresses bare-soil evaporation while snow cover
# persists.
bucket_snow_flag = TRUE

# Degree-day snowmelt factor (mm K^-1 day^-1):
# Typical range for snowmelt over open / agricultural terrain is 2.5-5.0 mm K^-1 d^-1
# (Hock, 2003, J. Hydrol., 282, 104-115, Table 1; USDA-NRCS, 2004, NEH Part 630 Ch. 11).
# Default 3.5 mm K^-1 d^-1 represents a mid-range open-field value.
bucket_snow_melt_factor = 3.5

# ------------------------------------------------------------------------------
# 4. Gravity drainage and retention potentials
# ------------------------------------------------------------------------------
# Soil matric potentials defining field capacity and wilting point (mm H2O),
# converted to texture-dependent volumetric water contents (theta_fc, theta_wp)
# via Clapp & Hornberger (1978, Water Resour. Res., 14, 601-604):
#   -33 kPa   ~ -3365 mm   (standard field capacity for loam/clay-loam soils;
#                           Richards & Weaver, 1944; Allen et al., 1998, FAO-56;
#                           Saxton & Rawls, 2006, SSSAJ, 70, 1569-1578.
#                           For very coarse sandy soils, ~ -10 kPa [-1020 mm]
#                           may be more representative; Romano & Santini, 2002.)
#   -1500 kPa ~ -153000 mm (standard permanent wilting point; Richards & Weaver,
#                           1943; Allen et al., 1998, FAO-56; Saxton & Rawls, 2006.)
bucket_psi_fc_mm = -3365
bucket_psi_wp_mm = -153000

# Optional hourly gravity drainage fraction (0 to 1) for water above theta_fc.
# Leave NA_real_ to derive drainage rate automatically from soil texture
# following the Ritchie / DSSAT daily profile drainage coefficient SWCON
# (0.15-0.85 day^-1 from clay to sand; Ritchie, 1998; Jones et al., 2003, Eur. J. Agron.).
bucket_drain_frac_hr = NA_real_

# Validation checks:
if (!(is.character(bucket_init_method) && length(bucket_init_method) == 1L &&
      bucket_init_method %in% c('fc', 'MERRA2', 'map')) &&
    !(is.numeric(bucket_init_method) && length(bucket_init_method) %in% c(1L, 2L) &&
      all(is.finite(bucket_init_method) & bucket_init_method > 0 & bucket_init_method <= 1))) {
    stop("bucket_init_method must be 'fc', 'MERRA2' ('map'), or numeric wetness in (0, 1]")
}
if (!is.character(bucket_runoff_method) || length(bucket_runoff_method) != 1L ||
    !bucket_runoff_method %in% c('SCS_CN', 'sat_excess')) {
    stop("bucket_runoff_method must be 'SCS_CN' or 'sat_excess'")
}
if (!is.na(bucket_CN2_override) &&
    (!is.numeric(bucket_CN2_override) || length(bucket_CN2_override) != 1L ||
     bucket_CN2_override <= 30 || bucket_CN2_override >= 99)) {
    stop('bucket_CN2_override must be NA_real_ or a number between 30 and 99')
}
if (!is.logical(bucket_snow_flag) || length(bucket_snow_flag) != 1L || is.na(bucket_snow_flag)) {
    stop('bucket_snow_flag must be TRUE or FALSE')
}
if (!is.numeric(bucket_snow_melt_factor) || length(bucket_snow_melt_factor) != 1L ||
    !is.finite(bucket_snow_melt_factor) || bucket_snow_melt_factor < 0) {
    stop('bucket_snow_melt_factor must be a non-negative finite number')
}
if (!is.na(bucket_drain_frac_hr) &&
    (!is.numeric(bucket_drain_frac_hr) || length(bucket_drain_frac_hr) != 1L ||
     bucket_drain_frac_hr <= 0 || bucket_drain_frac_hr > 1)) {
    stop('bucket_drain_frac_hr must be NA_real_ or a number in (0, 1]')
}
