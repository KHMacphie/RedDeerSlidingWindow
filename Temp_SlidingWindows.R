rm(list=ls())

comppath <- ""
source(paste0(comppath,"Functions.R"))
source(paste0(comppath,"DataFiles.R"))

# Windows working back from
max(annual_mns$MeanDate) #168

# Parturition date / Temperature / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="P_T_1_N"))

# Parturition date / Temperature / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="P_T_2_N"))
#
# Parturition date / Temperature / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="P_T_1_D"))

# Parturition date / Temperature / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="P_T_2_D"))

# Weight / Temperature / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="W_T_1_N2"))

# Weight / Temperature / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168, 
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="W_T_2_N2"))

# Weight / Temperature / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168, 
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="W_T_1_D2"))

# Weight / Temperature / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168, 
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$TempGrid,
                         clim_metric="mean",
                         save_as="W_T_2_D2"))
