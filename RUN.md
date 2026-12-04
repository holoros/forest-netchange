# Net forest land change, conterminous US

Gross loss, gross gain and net change in forest land use from US Forest Service FIA remeasured subplots (public tables, no coordinates). Preliminary; run December 4, 2026.

Input: state CSVs from the FIA DataMart (PLOT, COND, SUBP_COND_CHNG_MTRX, POP_EVAL, POP_EVAL_TYP, POP_PLOT_STRATUM_ASSGN, POP_STRATUM) in the directory named by FIA_DIR.

Run in order:

    FIA_DIR=/path/to/fia Rscript netchange.R
    python3 evalidator_check.py
    FIA_DIR=/path/to/fia Rscript west_check.R

The only edit from the code as run is the input directory, now read from FIA_DIR.

Limits: intervals use a simplified stratified variance; Wyoming has no published change evaluation, so it is estimated from plots remeasured 2021-2023 using the EXPCURR strata (99% of sampled area); western gross flows are mostly two way movement between forest and rangeland; destination classes were not part of the EVALIDator check. Units in netchange_region.csv are thousand acres per year (f1, forest at first measurement, is thousand acres); state and check files are acres (per year for flows).

Three-region summary and lead map (December 4, 2026): regions3.R then map3.R (run3.R runs netchange.R, gain_source.R, regions3.R and hexmap.R). Results in regions3.csv and forest_change_3region_DATA.csv. The Wyoming estimate is not part of the EVALIDator check.
