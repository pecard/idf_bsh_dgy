##
## PBR analysis settings -- BSH & DGY, Lesser Kestrel (Falco naumanni)
##
## Sourced by run_pbr_lesser_kestrel_report.R via R/pbr_lesser_kestrel_analysis.R.
## Mirrors the convention used for the Parti-coloured bat PBR technical note
## (pbr_frick/inputs/pbrSettings_BSH_DGY.R): every literal the analysis needs
## lives here, so the analysis/report code does not need touching for a
## revised scenario.
##

facility_labels <- c("Bash WPP (500+52MW)", "Djangeldy WPP")
project_ref      <- paste(facility_labels, collapse = " & ")
species_name        <- "Falco naumanni"
species_common_name <- "Lesser Kestrel"

## ---- Current, documented PBR methodology (5 Capitals, Nov 2023) ----------
## Unlike the bat case, no reverse-engineering is needed here: the derivation
## is fully documented in "Potential Biological Removal (PBR) Analysis for
## the Bash 500MW & Bash 52MW Wind Farms, Uzbekistan" (Nov 2023) and restated
## identically in both facilities' Collision Risk Management Plans.
current_rmax <- 0.29   # borrowed from a congener / Tafila Wind Region
                        # Cumulative Effects Analysis (IFC 2017), not derived
                        # from Falco naumanni's own demography
current_nmin <- 1000    # national (Uzbekistan) minimum population estimate
current_fr   <- 0.5
wind_energy_allocation_fraction <- 0.5  # national PBR "allocated" to wind energy

pbr_thresholds <- tibble::tibble(
  facility  = facility_labels,
  threshold = c(3, 3)  # current, operative "PBR Project" (fatalities/year)
)

## Capacity basis used to partition the national wind-energy PBR among
## projects -- two competing bases are live in the Lender correspondence
## (ACWA/5 Capitals <-> ADB/EBRD/DEG, Aug-Nov 2026):
project_capacity_mw <- c(552, 500)              # Bash (500+52), Djangeldy
national_wind_capacity_nominal_mw     <- 5100    # installed + under development
                                                  # (original Nov 2023 PBR analysis)
national_wind_capacity_commissioned_mw <- 1672   # actually commissioned, per
                                                  # gov.uz, as of July 2026 --
                                                  # ACWA's proposed revised basis

## ---- Literature-derived demographic parameters (this review) -------------
## Adult survival: Mihoub et al. (2010, Biol. Conserv. 143:839-847, France,
## multistate CMR) s=0.718(0.013); Serrano, Oro, Ursua & Tella (2005, Am.
## Nat. 166:E22-E31, Spain, multistate CMR) s=0.72(0.015) in large colonies.
s_range <- c(0.70, 0.72)

## Age at first breeding: genuinely uncertain for this species. alpha=1
## (partial breeding from the first year) is consistent with the stage
## structure in Duriez et al. (2023, Animal Conservation) windfarm-impact
## model; alpha=2 (negligible first-year breeding) is the more conservative
## reading and happens to reproduce the current rmax=0.29 almost exactly
## (see analysis). No Central Asian demographic study was found to settle
## this; both scenarios are carried through the analysis.
alpha_scenarios <- c(1, 2)

## ---- Real mortality evidence (Bash/Bash-52; BioInsight, Oct-Nov 2026) -----
## Three carcasses recorded in 2025 PCFM Year 1 (18 Apr WTG49 -- initial
## clearing search, excluded from the statistical estimate per the 2023
## IFC/EBRD/KfW PCFM Good Practice Handbook; 26 Apr WTG49; 23 Sep BSH03).
## EoA (Evidence of Absence) bias-corrected estimate for PCFM Year 1
## (Apr 2025-Apr 2026), using the two post-clearing records: median 5,
## conditional 95% CI 2-10. No further Lesser Kestrel fatalities recorded in
## 2026 to date (as of 1 Nov 2026). Djangeldy: zero fatalities recorded to
## date, separate CRMP/threshold.
real_mortality <- tibble::tibble(
  facility = facility_labels,
  observed_carcasses_2025 = c(3, 0),
  eoa_median  = c(5, 0),
  eoa_ci_low  = c(2, 0),
  eoa_ci_high = c(10, 0)
)

## Reference document whose styles the rendered report reuses.
reference_docx_path <- "inputs/Mod.001.05_template_documentos_gerais.docx"
