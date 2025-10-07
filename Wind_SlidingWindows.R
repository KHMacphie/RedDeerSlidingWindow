rm(list=ls())

comppath <- ""
source(paste0(comppath,"Functions.R"))
source(paste0(comppath,"DataFiles.R"))

# Windows working back from
max(annual_mns$MeanDate) #168

# Parturition date / Mean Wind / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="P_W_1_N"))

# Parturition date / Mean Wind / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="P_W_2_N"))

# Parturition date / Mean Wind / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="P_W_1_D"))

# Parturition date / Mean Wind / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="P_W_2_D"))

# Weight / Mean Wind / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="W_W_1_N"))

# Weight / Mean Wind / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="W_W_2_N"))

# Weight / Mean Wind / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="W_W_1_D"))

# Weight / Mean Wind / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="mean",
                         save_as="W_W_2_D"))

# Parturition date / Max Wind / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="P_Wmax_1_N"))

# Parturition date / Max Wind / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="P_Wmax_2_N"))
#
# Parturition date / Max Wind / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="P_Wmax_1_D"))

# Parturition date / Max Wind / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="OrdinalDate~MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_data,
                         trait_year=deer_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="P_Wmax_2_D"))

# Weight / Max Wind / 1 year / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="W_Wmax_1_N"))

# Weight / Wind / 2 years / No detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="W_Wmax_2_N"))

# Weight / Max Wind / 1 year / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=365,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="W_Wmax_1_D"))

# Weight / Max Wind / 2 years / Detrending
system.time(slidwin_full(rep=1000,
                         from=168,
                         ndays=730,
                         null_fixed="BirthWeight~Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                         null_random="(1|MumCode)+(1|BirthYear)",
                         trait_dat=deer_wt_data,
                         trait_year=deer_wt_data$BirthYear,
                         clim_year=clim_data$Year,
                         clim_orddate=clim_data$OrdinalDate,
                         clim_clim=clim_data$WindGrid,
                         clim_metric="max",
                         save_as="W_Wmax_2_D"))
