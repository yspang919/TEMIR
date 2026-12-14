################################################################################
### Terrestrial Ecosystem Model in R (TEMIR)
### Input setting script for plant-ecophysiological simulations
################################################################################

# Computing environment:

# R library location
# If it is not provided (NA), packages will be installed and read from the default R library path.
# Set a writable library path if needed; NA uses R's default library paths.
r_library_loc = NA_character_

# Run in cluster environment (i.e., not on personal computer)?
cluster_flag = FALSE

# Number of cores to use:
# This will be overwritten by system-dependent setting if "cluster_flag=TRUE".
# Use parallel::detectCores() for all available cores
# Set "n_core = 1" for single-site simulations. If "single_site_flag=TRUE", "n_core=1" will be turned on automatically.
n_core = parallel::detectCores()

# Debugging mode?
# If turned on, no output data will be saved externally. Debugging mode should be run only in an R console environment (i.e., not via a UNIX command line), and is convenient for single-site simulation.
debug_flag = FALSE

################################################################################
### Directories:
################################################################################

# Required directories:

# Initialized cases live under TEMIR_run/<case>/ by default. Set TEMIR_DIR
# when running a case elsewhere or using another TEMIR checkout.
TEMIR_root = Sys.getenv('TEMIR_DIR', unset = '')
if (!nzchar(TEMIR_root)) TEMIR_root = file.path(getwd(), '..', '..')
TEMIR_dir = paste0(normalizePath(TEMIR_root, winslash = '/', mustWork = TRUE), '/')
# Set source code directory:
code_dir = paste0(TEMIR_dir, 'code_v2.0/')
# Set meteorological data directory:
met_data_dir = paste0(TEMIR_dir, 'TEMIR_inputs/met_data/GEOS_2x2.5/')
# Set PFT and surface data directory:
external_TEMIR_inputs_dir = paste0(TEMIR_dir, 'TEMIR_inputs/')
surf_data_dir = paste0(external_TEMIR_inputs_dir, 'surf_data/clm2/')
# Set processed PFT and surface output directory:
processed_surf_data_dir = paste0(external_TEMIR_inputs_dir, 'processed_surf_data/')

################################################################################
### Model configuration:
################################################################################

# Choice of meteorological fields:
# It should be "GEOSFP", "MERRA2", or "CUSTOM".
# CUSTOM reads prepared meteorological maps configured in settings_custom_met_inputs.R.
# met_name = 'GEOSFP'
met_name = 'CUSTOM'

# For single site simulations, users could provide site measurements data (e.g., FLUXNET2015, other site-measurements) stored in .RData to drive TEMIR instead of mapped inputs (e.g., ozone, meteorology).
# A complete meteorological map source is required regardless of site observations.
# Refer to 'settings_1site_inputs.R' for additional settings.
use_site_obs_flag = FALSE

# Model dimensions:
# Time step (hr):
dt_hr = 1
# Global longitude and latitude grid:
# Coordinates must match the prepared meteorological fields exactly. Land surface
# and prescribed LAI data are regridded to these coordinates and cached by grid.
dlon = 0.5
# lon = seq(-180, 177.5, by=dlon)
lon = seq(73.5, 135, by=dlon)
dlat = 0.5
# lat = seq(-90, 90, by=dlat)
lat = seq(18, 53.5, by=dlat)

# Model run dates:
start_date = 20150101  # 20100401
end_date = 20150102  # 20100930

# Continue from previous run?
# If set true, temporary data within 10 days before the start date are needed.
continue_flag = FALSE

################################################################################


### Simulation site / region ###
# Running a single-site simulation?
# If users want to drive TEMIR with single-site meteorological/land surface data (including FLUXNET), please modify settings_1site_inputs.R.
single_site_flag = FALSE

# Specify lon/lat for a single site or a given region (including global), or specify site ID if simulation is for a FLUXNET site.
if (single_site_flag) {
   # Update: FLUXNET options are now moved to settings_1site_inputs.R
   # Specify location (lon, lat) of local site of interest:
   # crop simulation example: Maize at southern France
   lon_sim = 0.0
   lat_sim = 46.0
} else {
   # Specify range of lon/lat of a given region of interest:
   lon_sim = c(73.5, 135)
   lat_sim = c(18, 53.5)
}

################################################################################

### Simulation vegetation type ###

# Which plant function type (PFT) to simulate?
# Default PFTs follow the classification used in Community Land Model version 4.5 (CLM4.5) shown in PFT_df below
# Please refer to each PFT by its PFT number quote in the first column of PFT_df (i.e., not_vegetated = 0)
sim_PFT = c(18, 20, 24)  # maize, wheat, soybean

# Enable optional PFT definitions in custom_PFT_config/user_custom_PFT.R.
import_new_PFT = FALSE
# Initialization copies user_custom_PFT.R into each case; prefer that copy.
custom_PFT_config_file = if (file.exists('user_custom_PFT.R')) {
   file.path(getwd(), 'user_custom_PFT.R')
} else {
   file.path(code_dir, 'custom_PFT_config', 'user_custom_PFT.R')
}

# Default CLM4.5 PFT dataframe:
# 1st col = PFT number; 2nd col = PFT description
PFT_df = `colnames<-`(rbind.data.frame(
   # PFT information
   c(0, 'not_vegetated'),
   c(1, 'needleleaf_evergreen_temperate_tree'),
   c(2, 'needleleaf_evergreen_boreal_tree'),
   c(3, 'needleleaf_deciduous_boreal_tree'),
   c(4, 'broadleaf_evergreen_tropical_tree'),
   c(5, 'broadleaf_evergreen_temperate_tree'),
   c(6, 'broadleaf_deciduous_tropical_tree'),
   c(7, 'broadleaf_deciduous_temperate_tree'),
   c(8, 'broadleaf_deciduous_boreal_tree'),
   c(9, 'broadleaf_evergreen_shrub'),
   c(10, 'broadleaf_deciduous_temperate_shrub'),
   c(11, 'broadleaf_deciduous_boreal_shrub'),
   c(12, 'c3_arctic_grass'),
   c(13, 'c3_non-arctic_grass'),
   c(14, 'c4_grass'),
   c(15, 'c3_crop'),
   c(16, 'c3_irrigated'),
   c(17, 'corn'),
   c(18, 'irrigated_corn'),
   c(19, 'spring_temperate_cereal'),
   c(20, 'irrigated_spring_temperate_cereal'),
   c(21, 'winter_temperate_cereal'),
   c(22, 'irrigated_winter_temperate_cereal'),
   c(23, 'soybean'),
   c(24, 'irrigated_soybean'),
   # Add new PFTs through custom_PFT_config/user_custom_PFT.R; see that script for configuration.
   # Dataframe settings
   stringsAsFactors = FALSE), c('PFT_number', 'PFT_description'))

################################################################################

### Basic ecosystem model parameters ###

# Ambient CO2 concentration (ppm):
CO2_conc = 400

# Fixed photosynthetic parameters:
# Nitrogen extinction coefficient:
K_n = 0.30
# Quantum yield of photosystem II (mol mol^-1):
Phi_PSII = 0.85
# Curvature parameter:
Theta_PSII = 0.70

# Stomatal conductance scheme: Farquhar-Ball-Berry model ('FBB') or Medlyn model ('Medlyn')
gs_scheme = 'FBB'

# Which radiative transfer model? ('two-stream', 'Beer')
# 'two-stream': the default model with two-stream approximation and light extinction by both leaves and stems will be used to calculate variables "phi_sun", "phi_sha", "LAI_sun",  "LAI_sha" and "K_b", among others.
# 'Beer': these five variables will be replaced by values from a simplified model assuming spherical leaf orientation and extinction by leaves only, to be consistent with Zhang et al. [2003] dry deposition scheme.
radiative_scheme = 'two-stream'

# Use Monin-Obukhov theory to infer temperature and humidity in canopy air?
# If not, temperature and humidity at 2 m above displacement height will be used as proxies for temperature and humidity in canopy air.
# NOTE: if FLUXNET_flag=TRUE (so FLUXNET data are used for simulation), infer_canopy_met_flag=FALSE by default, and what is set here will be ignored.
# NOTE: This method always uses the default TEMIR aerodynamic conductance scheme, never the scheme used in "drydep_toolbox.R", please see dry deposition section below if concerned.
infer_canopy_met_flag = FALSE

# Soil layer option for computing soil water stress: ('bulk' or 'two-layer')
soil_layer_scheme = 'two-layer'

# Soil water source for computing soil water stress: ('prescribed' or 'bucket')
# 'prescribed': read soil wetness from meteorological maps (MERRA2/GEOS-FP) or site observations
# 'bucket': dynamically simulate soil water content from precipitation and evapotranspiration
#           (configure hydrological options in settings_soil_water_bucket.R)
soil_water_model = 'prescribed'

################################################################################

### Dry deposition parameters ###

# Which dry deposition scheme to use (either 'Wesely', 'Zhang', or NULL)?
# Set drydep_scheme=NULL if dry deposition computation is to be turned off.
drydep_scheme = NULL

# Which aerodynamic conductance for scalars? ('CLM4.5' or 'Zhang')
# 'CLM4.5' : default method in "Monin_Obukhov.R", as used in Community Land Model v4.5 (CLM4.5)
# 'Zhang' : method of "drydep_toolbox.R" that is consistent with GEOS-Chem (Wesely) and Zhang et al. [2003] dry deposition schemes
# NOTE that this flag will be used for calculating ozone damage as well.
# If infer_canopy_met_flag = TRUE, ga_scheme must be 'CLM4.5'
ga_scheme = 'CLM4.5'

# Which stomatal conductance? ('ecophysiological' or 'semi-empirical')
# 'ecophysiological' : default method in "Farquhar_Ball_Berry.R", including both "FBB" and "Medlyn"
# 'semi-empirical' : stomatal conductance calculated using GEOS-Chem (Wesely) or Zhang et al. [2003] methods depending on 'drydep_scheme' set above
gs_scheme_type = 'ecophysiological'

# Which water stress to scale stomatal resistance for Zhang dry deposition scheme if set above? ('CLM4.5' or 'Zhang')
# 'CLM4.5' : default method in "Farquhar_Ball_Berry.R" for water stress, used in CLM4.5 but adopted to a two-layer soil model
# 'Zhang' : water stress following Zhang et al. [2003] method
gs_water_stress_scheme = 'CLM4.5'

# CO2 scaling function for dry deposition velocity calculations:
CO2_scale_flag = FALSE

################################################################################

### Ozone damage scheme ###

# Turn on ozone damage?
O3_damage_flag = FALSE

# Ozone damage scheme ('Lombardozzi' or 'Sitch'):
O3_damage_scheme = 'Lombardozzi'
# Ozone sensitivity:
# For "Lombardozzi" scheme: "high", "average" or "low"
# For "Sitch" scheme: "high", "low", or "custom-rice" (mean rice coefficients)
O3_sensitivity = "average"

# Which aerodynamic conductance for scalars to calculate O3 flux?
# Set by ga_scheme in the dry deposition menu above.

# Fixed ozone concentration?
O3_fixed_flag = FALSE
# If ozone damage scheme is turned off, fixing ozone concentration can save computational time, and no hourly ozone fields need to be provided:
if (!O3_damage_flag) O3_fixed_flag = TRUE

# Set fixed ozone concentration (ppb) if "O3_fixed_flag=TRUE":
if (O3_fixed_flag) O3_conc = 40

if (O3_damage_flag && !O3_fixed_flag) {
   
   # Set ozone data directory that contains the hourly O3 nc files:
   # O3_data_dir will be overwritten by the one declared in settings_1site_inputs.R if both 'using_site_o3_flag' and 'use_site_obs_flag' are TRUE.
   O3_data_dir = paste0(TEMIR_dir, 'TEMIR_inputs/o3_input/')
   
   # Set ozone nc filename:
   # Dimensions of ozone concentration array must be:
   # [longitude, latitude, hours of calendar year] in ppbv, beginning at
   # January 1 00:00 UTC. The reader checks the 8760/8784-hour length;
   # users must ensure the values are hourly and in chronological UTC order.
   # Supply one file for each simulation year.
   # E.g., if naming convention is "CTRL_hourlyO3_2010.nc", the following subnames should be specified as:
   # O3_subn1 = 'CTRL_hourlyO3_'
   # O3_subn2 = '.nc'
   # Leaving the year out which is to be replaced by the simulation year.
   O3_subn1 = 'CTRL_hourlyO3_'
   O3_subn2 = '.nc'
   
   # Set ozone array name in the nc file:
   O3_array_name = 'houro3'
   # Set ozone dimensions in a named vector:
   O3_dim_vec = c(longitude = 'lon', latitude = 'lat', time = 'time')
   
   # If a simulation year is missing, TEMIR uses the closest available year
   # with the same number of calendar hours and reports the substitution.
   
}

################################################################################

### PFT fractions ###

# 'CLM' uses the regridded CLM surface fractions.
# 'custom-map' reads an RDS list with lon, lat, and a [lon, lat, layer]
# custom_PFT_frac array (the 2015 crop file calls this array 'fraction').
# Its coordinates must cover the full model lon/lat grid, not just lon_sim/lat_sim.
# Map each file layer to one or more existing 1-based model PFT indices (ipft).
# This changes fractions for PFTs already in the model; sim_PFT still chooses
# which PFTs run, and the map does not supply their LAI or physiological inputs.
PFT_frac_method = 'custom-map'

if (PFT_frac_method == 'custom-map') {
   custom_PFT_frac_file =
      file.path(TEMIR_dir, 'TEMIR_inputs', 'custom_crop_distribution',
                'china2015_staplecrops_distribution.rds')
   # Example: maize layer 1 -> rainfed/irrigated ipft 18/19; spring wheat
   # layer 2 -> 20/21; soybean layer 3 -> 24/25. Any existing PFT may be used.
   custom_PFT_frac_layer_to_ipft = data.frame(
      layer = c(1L, 1L, 2L, 2L, 3L, 3L),
      ipft = c(18L, 19L, 20L, 21L, 24L, 25L)
   )
   # Mapped PFTs simulate wherever their overlaid fraction is positive.
   # Unmapped PFTs retain TEMIR's usual minimum-fraction setting.
   # 'CLM' keeps original CLM fractions in LAI scaling and aerodynamic
   # calculations. Use 'custom-map' for a physically consistent replacement
   # of tree/grass/other land-cover fractions across these calculations.
   # The paired 2015 crop fractions are for separate per-area simulations,
   # so this example retains the CLM fractions for surface calculations.
   custom_PFT_frac_surface_method = 'CLM'
   if (!custom_PFT_frac_surface_method %in% c('CLM', 'custom-map')) {
      stop('custom_PFT_frac_surface_method must be CLM or custom-map')
   }
}

if (!PFT_frac_method %in% c('CLM', 'custom-map')) {
   stop('PFT_frac_method must be CLM or custom-map')
}

################################################################################

### Leaf area index ###

# Use interannually varying user-defined LAI data as input?
# If not (LAI_data_flag=FALSE), default LAI used would be satellite phenology (SP) LAI from the Community Land Model (CLM) for year 2000.
# If so (LAI_data_flag=TRUE), the default PFT-level LAI from CLM-SP would be scaled to the user-defined (total, grid-level) LAI so that, when weighted by PFT fractions and summed to obtain grid-level LAI, it would match the user-defined LAI.
LAI_data_flag = FALSE

if (LAI_data_flag) {
   
   # Set monthly LAI data directory that contains the LAI nc files:
   LAI_data_dir = paste0(TEMIR_dir, 'TEMIR_inputs/LAI_data/MODIS_LAI_201707/For_Olson_2001/')
   
   # LAI nc file naming convention:
   # Dimensions of LAI array must be: [longitude, latitude, months of simulation year]
   # Thus, each nc file is assumed to contain all monthly data in a given year.
   # E.g., if naming convention is "MODIS.LAIv.V5.generic.025x025.2010.nc", the following subnames should be specified as:
   # LAI_subn1 = 'MODIS.LAIv.V5.generic.025x025.'
   # LAI_subn2 = '.nc'
   # Leaving the year out which is to be replaced by the simulation year.
   LAI_subn1 = 'MODIS.LAIv.V5.generic.025x025.'
   LAI_subn2 = '.nc'
   
   # Set LAI array name in the nc file:
   LAI_array_name = 'MODIS'
   # Set LAI dimensions in a named vector:
   LAI_dim_vec = c(longitude = 'lon', latitude = 'lat', time = 'time')
   # Time indices to extract the twelve months of data in case LAI file contains extra data in their time dimension:
   ind_LAI_time = 1:12
   
   # Please note that if the LAI file for the simulation year is not available, the model would not stop, but would look for an available year that is the closest to the simulation year.
   
}

################################################################################

# Output/history data archiving:

# Data format to archive history data:
# No data will be archived if debugging mode is on.
# Only two options: "RData" or "nc"
archive_format = 'nc'

# Variables to archive:
# Variable names must match the variable name given in available_outputs below
# output_variables = c('A_can', 'R_can', 'g_can',
#  		     'LAI_sun', 'LAI_sha', 'A_nsun', 'A_nsha',
# 		     'beta_t')

output_variables = c()

# Recommended outputs:
if (TRUE) output_variables = c(output_variables, 
                               'A_can', 'R_can', 'g_can', 
                               # 'L_sun', 'L_sha', 'A_nsun', 'A_nsha',
                               'LAI_sun', 'LAI_sha', 'A_nsun', 'A_nsha',
                               'R_dsun', 'R_dsha', 'g_ssun', 'g_ssha', 'g_s',
                               'K_b', 'phi_sun', 'phi_sha',
                               'surf_alb_beam', 'surf_alb_diff',
                               'beta_t', 'T_a', 'q_a'
)

# Additional outputs for ozone simulations
if (O3_damage_flag) {
	output_variables = c(output_variables, 'CUO_can', 'CUO_sun', 'CUO_sha')
}

# Additional outputs for dynamic soil water bucket simulations
if (soil_water_model == 'bucket') {
   output_variables = c(output_variables, 'theta_top', 'theta_bot', 'theta_root',
                        'GWETTOP', 'GWETROOT',
                        'ET_transp', 'ET_evap', 'surf_runoff', 'deep_drain')
}

# If new variables are added, both "available_outputs_df" here and "output_assign_df" in "simulate_ij.R" have to be modified.
# All available outputs are shown below:
# Additional outputs shown in the section following are also available when selected scheme is active.
# 1st col = variable name; 2nd col = unit; 3rd col = long name; 4th col = whether variable is resolved at PFT-level ('PFT' if yes, 'grid' if not)
available_outputs_df = `colnames<-`(rbind.data.frame(
   # Canopy-integrated ecophysiological outputs
   c('A_can', 'umol CO2 m^-2 s^-1', 'Canopy photosynthesis', 'PFT'),
   c('R_can', 'umol CO2 m^-2 s^-1', 'Canopy respiration', 'PFT'),
   c('g_can', 'm s^-1', 'Canopy conductance', 'PFT'),
   # Partitioned sun-lit / shaded outputs
   # c('L_sun', 'm^2 m^-2', 'Total sunlit leaf area index', 'PFT'),
   # c('L_sha', 'm^2 m^-2', 'Total shaded leaf area index', 'PFT'),
   c('LAI_sun', 'm^2 m^-2', 'Total sunlit leaf area index', 'PFT'),
   c('LAI_sha', 'm^2 m^-2', 'Total shaded leaf area index', 'PFT'),
   c('A_nsun', 'umol CO2 m^-2 s^-1', 'Sunlit leaf net photosynthesis', 'PFT'),
   c('A_nsha', 'umol CO2 m^-2 s^-1', 'Shaded leaf net photosynthesis', 'PFT'),
   c('R_dsun', 'umol CO2 m^-2 s^-1', 'Sunlit leaf mitochondrial respiration', 'PFT'),
   c('R_dsha', 'umol CO2 m^-2 s^-1', 'Shaded leaf mitochondrial respiration', 'PFT'),
   c('g_ssun', 'm s^-1', 'Sunlit leaf stomatal conductance', 'PFT'),
   c('g_ssha', 'm s^-1', 'Shaded leaf stomatal conductance', 'PFT'),
   c('g_s', 'm s^-1', 'Leaf stomatal conductance weighted by sunlit & shaded fractions', 'PFT'),
   # Canopy radiative transfer variables
   c('K_b', 'unitless', 'Canopy light extinction coefficient', 'PFT'),
   c('phi_sun', 'W m^-2', 'Absorbed photosynthetically active radiation by sunlit leaves', 'PFT'),
   c('phi_sha', 'W m^-2', 'Absorbed photosynthetically active radiation by shaded leaves', 'PFT'),
   c('surf_alb_beam', '0-1', 'Surface albedo for direct beam visible light', 'PFT'),
   c('surf_alb_diff', '0-1', 'Surface albedo for diffuse visible light', 'PFT'),
   # Water stress variable
   c('beta_t', '0-1', 'Soil water stress function', 'PFT'),
   # Canopy micrometeorological variables
   c('T_a', 'K', 'Canopy air temperature', 'grid'),
   c('q_a', 'kg kg^-1', 'Canopy air specific humidity', 'grid'),
   # Dataframe settings
   stringsAsFactors = FALSE), c('variable_name', 'unit', 'long_name', 'res_level'))

# Conditional outputs:
# Additional ozone damage outputs:
if (O3_damage_flag) {
   available_outputs_df = rbind.data.frame(
      available_outputs_df,
      # Canopy ozone uptake
      c('CUO_can', 'mmol m^-2', 'Cumulative O3 uptake for canopy', 'PFT'),
      # # Partitioned sun-lit / shaded ozone uptake
      c('CUO_sun', 'mmol m^-2', 'Cumulative O3 uptake for sunlit leaves', 'PFT'),
      c('CUO_sha', 'mmol m^-2', 'Cumulative O3 uptake for shaded leaves', 'PFT')
   )
}

# Additional soil water bucket outputs:
if (soil_water_model == 'bucket') {
   available_outputs_df = rbind.data.frame(
      available_outputs_df,
      c('theta_top', 'm^3 m^-3', 'Topsoil (0-0.05 m) volumetric water content', 'PFT'),
      c('theta_bot', 'm^3 m^-3', 'Subsoil (0.05-1.0 m) volumetric water content', 'PFT'),
      c('theta_root', 'm^3 m^-3', 'Root-zone (0-1.0 m) depth-weighted volumetric water content', 'PFT'),
      c('GWETTOP', '0-1', 'Simulated topsoil relative wetness (MERRA-2 GWETTOP equivalent)', 'PFT'),
      c('GWETROOT', '0-1', 'Simulated root-zone relative wetness (MERRA-2 GWETROOT equivalent)', 'PFT'),
      c('soil_wetness_top_bucket', '0-1', 'Simulated topsoil relative wetness', 'PFT'),
      c('soil_wetness_bot_bucket', '0-1', 'Simulated subsoil relative wetness', 'PFT'),
      c('SWE', 'mm', 'Snow water equivalent', 'PFT'),
      c('ET_transp', 'mm hr^-1', 'Canopy transpiration rate', 'PFT'),
      c('ET_evap', 'mm hr^-1', 'Bare-soil evaporation rate', 'PFT'),
      c('surf_runoff', 'mm hr^-1', 'Surface runoff rate', 'PFT'),
      c('deep_drain', 'mm hr^-1', 'Subsurface drainage (deep percolation) rate', 'PFT')
   )
}

# Additional dry deposition outputs:
if (!is.null(drydep_scheme)) {
   available_outputs_df = rbind.data.frame(
      available_outputs_df,
      # Ozone dry deposition velocity
      c('v_d','m s^-1','Dry deposition velocity','PFT'),
      # Resistances
      c('r_a','s m^-1', 'Aerodynamic resistance','PFT'),
      c('r_b','s m^-1', 'Leaf boundary layer resistance','PFT'),
      c('r_s','s m^-1', 'Stomatal  resistance','PFT'),
      c('r_cut','s m^-1', 'Cuticular resistance','PFT'),
      c('ra_lower_canopy','s m^-1', 'Lower canopy aerodynamic resistance','PFT'),
      c('rc_ground','s m^-1', 'Ground surface resistance','PFT')
   )
   
   # Outputs for Wesely dry deposition scheme:
   if (drydep_scheme == 'Wesely') {
      available_outputs_df = rbind.data.frame(
         available_outputs_df,
         c('rc_lower_canopy','s m^-1', 'Lower canopy surface resistance','PFT'),
         c('ra_ground','s m^-1', 'Ground aerodynamic resistance','PFT')
      )
   }
   
   # Outputs for Zhang dry deposition scheme:
   if (drydep_scheme == 'Zhang') {
      available_outputs_df = rbind.data.frame(
         available_outputs_df,
         c('is_wet','', 'Wet or dry canopy','grid'),
         c('g_par','s m^-1', 'Unstressed canopy stomatal conductance','PFT'),
         c('g_t','0-1', 'Temperature factor','PFT'),
         c('g_w','0-1', 'Water stress factor','PFT'),
         c('g_vpd','0-1', 'Water vapour presssure deficit factor','PFT'),
         c('w_st','0-0.5', 'Stomatal blocking factor','PFT'),
         c('f_snow','0-1', 'Snow cover fraction','PFT')
      )
   }
} 

################################################################################
### End of input specification
################################################################################
