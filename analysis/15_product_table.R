# ============================================================
# 15_product_table.R — new Supporting Material table listing every
# satellite / satellite-derived product: source, sensors, native spatial
# resolution, temporal resolution and overpass, period used, and how
# clouds, aerosols/dust and water vapour affect it (Reviewer 2).
# Edit the text here; the script writes CSV + Word versions.
# Output: <tab_dir>/Table_S6_products_resolution_sensitivity.csv / .docx
# Items marked [verify] should be checked against the product documentation.
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")

products <- rbindlist(list(
  list("Surface PM2.5", "ACAG V5.GL.06 (van Donkelaar/Shen et al.; satpm.org)",
       "AOD from MODIS (Terra, Aqua), MISR, SeaWiFS, combined with GEOS-Chem and geographically weighted regression to ground monitors",
       "0.01° (effective resolution coarser)", "Monthly; AOD from ~10:30 and ~13:30 local overpasses", "Jan 2000 – Dec 2024",
       "AOD is retrieved only for cloud-free pixels; cloudy periods are filled by the model, so monthly means lean on clear-sky days (fewest in winter).",
       "Bright desert surfaces and dust raise AOD retrieval error; the AOD-to-PM2.5 conversion depends on simulated aerosol vertical profile and composition. Dust events can dominate monthly PM2.5.",
       "Humidity swells particles and raises AOD; the GEOS-Chem conversion accounts for hygroscopic growth and PM2.5 is reported at a fixed relative humidity [verify: 35%]."),
  list("Tropospheric NO2", "HSTCM-NO2 (Qin et al. 2024)",
       "OMI (Aura) and GOME-2 (MetOp) merged; gaps filled with XGBoost and DINEOF",
       "0.25° (OMI pixel 13 × 24 km at nadir)", "Daily; OMI ~13:45, GOME-2 ~09:30 local", "Jan 2011 – Dec 2022",
       "Retrievals are cloud-screened; cloudy days are reconstructed by the gap-filling model rather than observed. Coverage also reduced by the OMI row anomaly.",
       "Aerosol and smoke layers change the air-mass factor (shielding or enhancing sensitivity to near-surface NO2).",
       "Minor: water vapour absorption is fitted in the retrieval window."),
  list("Fire-attributable PM2.5", "Hu et al. (2025)",
       "GEOS-Chem driven by GFED4.1s and QFED2.5 fire emissions (both built on MODIS fire observations), bias-corrected with XGBoost to >9,000 monitors",
       "0.25°", "Daily", "Mar 2011 – Dec 2023 (interpreted to 2019)",
       "Fires hidden by cloud at the MODIS overpass are missing or under-estimated in the emission inventories.",
       "QFED emissions are scaled to MODIS AOD, so dust can affect the scaling; GFED- and QFED-based estimates differ several-fold in Syria (reported separately in the revision).",
       "Handled in model meteorology; no direct retrieval sensitivity."),
  list("Surface O3 (MDA8)", "Wang et al. (2025)",
       "LightGBM using surface observations, chemical-transport model output, meteorological reanalysis and satellite inputs",
       "0.1°", "Daily maximum 8-h average", "Jan 2013 – Dec 2022",
       "Clouds reduce photochemical ozone production (represented through meteorological inputs); satellite inputs are gap-filled.",
       "Aerosols reduce photolysis rates; not observed directly.",
       "Water vapour affects ozone chemistry (OH production); represented through reanalysis inputs."),
  list("Active fires and FRP (gridded)", "MODIS MOD14A1 / MYD14A1 C6.1; VIIRS VNP14A1 (via Google Earth Engine)",
       "MODIS Terra, MODIS Aqua, VIIRS Suomi-NPP",
       "1 km grids", "Daily; Terra ~10:30/22:30, Aqua and S-NPP ~13:30/01:30 local",
       "Terra from Feb 2000, Aqua from Jul 2002, VIIRS from Jan 2012; used Mar 2011 – Dec 2024",
       "No detection through opaque cloud; fires burning only between overpasses are missed.",
       "Thin smoke is largely transparent at 4 µm; thick plumes and heavy dust can obscure small fires. Persistent industrial heat sources (e.g. gas flares in oil fields) are also detected.",
       "Minor at the 4 µm and 11 µm bands used."),
  list("Active-fire points (revision)", "NASA FIRMS archive",
       "VIIRS 375 m (S-NPP, from Jan 2012) and MODIS C6.1 1 km",
       "375 m and 1 km pixel centres", "Each overpass (day and night)", "Event windows (±7 days)",
       "As above.", "As above; FIRMS flags static land sources (type 2), which are excluded.", "As above."),
  list("Trace-gas columns", "Sentinel-5P TROPOMI, OFFL L3 (Google Earth Engine)",
       "TROPOMI: NO2 (tropospheric), CO (total), SO2 (total), HCHO (tropospheric)",
       "3.5 × 7 km² to Aug 2019, then 3.5 × 5.5 km² (CO 7 × 7 then 5.5 × 7 km²); extracted at 10 km scale",
       "Daily; ~13:30 local", "NO2 and CO from Jul 2018; SO2 and HCHO from Dec 2018; to Dec 2024",
       "We masked pixels with cloud fraction ≥ 0.3 for NO2, SO2 and HCHO; CO (shortwave-infrared) was not cloud-masked. The L3 product also applies the provider's quality filter [verify qa_value threshold].",
       "Aerosols and dust alter the UV-visible air-mass factors for NO2, SO2 and HCHO; SO2 and HCHO are noisy and near detection limits away from large sources.",
       "The CO retrieval fits water vapour and methane simultaneously; little residual sensitivity.")
))
setnames(products, c("Quantity", "Product", "Sensors / method", "Native spatial resolution",
                     "Temporal resolution / overpass", "Period used", "Clouds", "Aerosols and dust", "Water vapour / humidity"))
fwrite(products, file.path(tab_dir, "Table_S6_products_resolution_sensitivity.csv"))
if (requireNamespace("flextable", quietly = TRUE) && requireNamespace("officer", quietly = TRUE)) {
  ft <- flextable::fontsize(flextable::flextable(products), size = 7, part = "all")
  ft <- flextable::width(ft, width = c(0.8, 1.1, 1.3, 0.9, 0.9, 0.9, 1.3, 1.3, 1.1))
  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, officer::prop_section(page_size = officer::page_size(orient = "landscape")))
  doc <- flextable::body_add_flextable(doc, ft)
  print(doc, target = file.path(tab_dir, "Table_S6_products_resolution_sensitivity.docx"))
}
