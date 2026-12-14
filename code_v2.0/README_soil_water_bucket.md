# Two-Layer Cascading Soil Water Bucket Model (`soil_water_bucket.R`)

## Overview

When `soil_water_model = 'bucket'` is selected in `input_TEMIR.R`, TEMIR dynamically simulates volumetric soil water content ($\theta$, $\text{m}^3\text{ m}^{-3}$) and snowpack ($\text{SWE}$, $\text{mm}$) from precipitation and meteorological forcing instead of reading prescribed soil wetness (`GWETTOP` / `GWETROOT`) every hour. Both `settings_soil_water_bucket.R` and `soil_water_bucket.R` are loaded conditionally only when `soil_water_model == 'bucket'`.

## Automatic Soil-Column Separation

No manual PFT filter flag is required (`f_bucket_column_type()`):

1. **Irrigated PFTs (`irrigated == 1`, e.g., `c3_irrigated`, `irrigated_corn`, `irrigated_soybean`, irrigated cereals):**
   - Hydrology calculations are skipped completely and $\beta_t = 1$ (theoretical unstressed yield). Bucket diagnostic history variables record `NA`.
   - **Deficit / partial irrigation:** To evaluate whether a known irrigation schedule prevents water stress, simulate the **rainfed** crop PFT (`corn` PFT 17, `soybean` PFT 23, etc.) and add the applied irrigation rate ($\text{kg m}^{-2}\text{ s}^{-1}$) to `PRECTOT`.
2. **Managed rainfed crop PFTs (`PFT_number >= 17` and non-irrigated, plus imported rainfed crops with `crop_type != 'none'`):**
   - Each crop PFT automatically owns an **isolated 2-layer soil column** (Layer 1: $0\text{–}0.05\text{ m}$, $\Delta z_1 = 50\text{ mm}$; Layer 2: $0.05\text{–}1.0\text{ m}$, $\Delta z_2 = 950\text{ mm}$), preventing cross-crop or forest–crop interference.
3. **Natural / unmanaged rainfed vegetation PFTs (`PFT_number 1..15`):**
   - Share **one common 2-layer natural soil column** per grid cell. Canopy conductance ($g_{\text{can}}$), $\text{LAI}$, $\text{SAI}$, and layer root water-uptake weights are computed as the area-fraction-weighted average across active natural PFTs in that grid cell.

## Process Formulations

### 1. Soil Hydraulic Limits
Derived directly from TEMIR's Clapp–Hornberger parameters ($\theta_{\text{sat}}, \psi_{\text{sat}}, B$):
$$\theta_{\text{fc}} = \theta_{\text{sat}}\left(\frac{\psi_{\text{fc}}}{\psi_{\text{sat}}}\right)^{-1/B}, \qquad \theta_{\text{wp}} = \theta_{\text{sat}}\left(\frac{\psi_{\text{wp}}}{\psi_{\text{sat}}}\right)^{-1/B}$$
with $\psi_{\text{fc}} = -3365\text{ mm}$ ($-33\text{ kPa}$) and $\psi_{\text{wp}} = -153{,}000\text{ mm}$ ($-1500\text{ kPa}$).

### 2. Snow Accumulation and Melt (`bucket_snow_flag = TRUE`)
Snowfall ($P_{\text{snow}}$, from `PRECSNO` when available and not overridden by site rain gauges, otherwise `PRECTOT` when $T_{2\text{m}} \le 273.15\text{ K}$) accumulates in $\text{SWE}$ ($\text{mm}$) and melts via a degree-day factor ($k_{\text{melt}} = 3.5\text{ mm K}^{-1}\text{ d}^{-1}$):
$$M_{\text{snow}} = \min\!\left(\text{SWE} + P_{\text{snow}},\; k_{\text{melt}} \max(0, T_{2\text{m}} - 273.15)\frac{\Delta t}{86400}\right)$$
Liquid water supply to the ground surface is $W_{\text{in}} = P_{\text{rain}} + M_{\text{snow}}$.

### 3. Surface Runoff (`bucket_runoff_method`)
- **`'SCS_CN'` (default):** Computes a daily runoff fraction $f_{\text{ro}} = Q_{\text{CN}} / W_{\text{in,day}}$ using the USDA Curve Number method adjusted continuously for topsoil antecedent moisture between AMC-I and AMC-III. Because $Q_{\text{CN}}$ depends on the daily water total, uniform disaggregation of daily rainfall (`hourly = daily / 24`, e.g., AgMIP Phase 2) yields the same storm runoff as hourly forcing.
- **`'sat_excess'`:** All liquid water infiltrates until Layer 1 exceeds $\theta_{\text{sat},1}$, after which excess water overflows as surface runoff.

### 4. Split Evapotranspiration Coupled to `g_can`
- **Net radiation ($R_n$):** Estimated via FAO-56 (Allen et al., 1998) from `SWGDN`, $T_a$, $e_a$, cloud fraction, and albedo, then partitioned via Beer's law ($f_{\text{can}} = 1 - e^{-0.5(\text{LAI}+\text{SAI})}$) into $R_{n,\text{can}}$ and $R_{n,\text{soil}}$.
- **Canopy transpiration ($T$):** Computed via Penman–Monteith using TEMIR's ecophysiological $g_{\text{can}}$ (which incorporates $\text{CO}_2$, $\text{O}_3$, and $\beta_t$ responses) and aerodynamic conductance $g_{ah}$, partitioned between Layer 1 and Layer 2 by water-weighted root availability ($w_k = f_{\text{root},k}\,\beta_{t,k}$).
- **Bare-soil evaporation ($E_{\text{soil}}$):** Extracted from Layer 1 ($0\text{–}0.05\text{ m}$) using Priestley–Taylor potential evaporation on $R_{n,\text{soil}}$ throttled linearly by topsoil wetness $(\theta_1 - \theta_{\text{res},1})/(\theta_{\text{fc},1} - \theta_{\text{res},1})$, and suppressed when $\text{SWE} > 0.5\text{ mm}$.

### 5. Cascading Two-Layer Budget & Mass Balance
At each hourly step (right before `f_water_stress()`), Layer 1 receives infiltration minus previous-step $T_1$ and $E_{\text{soil}}$; water above $\theta_{\text{fc},1}$ drains to Layer 2 at a texture-dependent Ritchie/DSSAT rate ($D_1$, capped by $K_{\text{sat},1}$ and Layer 2 pore capacity), any residual above $\theta_{\text{sat},1}$ overflows to surface runoff, and Layer 2 water above $\theta_{\text{fc},2}$ drains as deep percolation ($D_2$). Every step satisfies exact water conservation:
$$\Delta(\text{SWE} + \theta_1\Delta z_1 + \theta_2\Delta z_2) = P_{\text{tot}} - Q_{\text{surf}} - E_{\text{soil}} - (T_1 + T_2) - D_2$$
