rm(list=ls())

comppath <- ""
source(paste0(comppath,"Functions.R"))
source(paste0(comppath,"DataFiles.R"))

# Windows working back from
max(annual_mns$MeanDate) #168

# Parturition date / Precipitation / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="P_Rsum_1_N"))

# Parturition date / Precipitation / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="P_Rsum_2_N"))

# Parturition date / Precipitation / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="P_Rsum_1_D"))

# Parturition date / Precipitation / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="P_Rsum_2_D"))

# Weight / Precipitation / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="W_Rsum_1_N"))

# Weight / Precipitation / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="W_Rsum_2_N"))

# Weight / Precipitation / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="W_Rsum_1_D"))

# Weight / Precipitation / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$PrecipGrid,
                         clim_metric="sum",
                         save_as="W_Rsum_2_D"))
