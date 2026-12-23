# conv_figs 2026-12-22

Figure scripts for the forest change article. Host firebreather, R version 4.5.1. Inputs: erl-by-region.csv (md5 a6f389fed607806f29ffdfba716c86ac), dash_region.csv (md5 0594454ef803fa21120b3b55b9ed921a). Public, approximate FIA locations only. Zenodo: not yet in draft 25522574.

## Figure 2 rebuild, 2026-12-23

fig2_gain_loss_net.py redraws Figure 2 (gained, lost and net change by region and for the lower 48 states) from ../regions3.csv in Python 3 with matplotlib, pandas and numpy. Run: python3 fig2_gain_loss_net.py forest-gained-lost-net-by-region.png. The red dashes are FAO's published U.S. net change from the Global Forest Resources Assessment 2025 (+437,000 ha a year for 2000 to 2015, -120,000 ha a year for 2015 to 2025), converted to acres. No plot data or coordinates are used.
