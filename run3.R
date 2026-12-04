for (f in c("netchange.R","gain_source.R","regions3.R","hexmap.R")) { cat("=== ",f,"\n"); if (system2("Rscript", f) != 0) stop(f) }
cat("ALLDONE\n")
