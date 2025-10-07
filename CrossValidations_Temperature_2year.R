rm(list=ls())

library(lme4)

comppath <- ""
source(paste0(comppath,"CrossValidations_Functions.R"))

############################################
#### Parturition-Temperature-Detrending ####
############################################

## Sliding window
L2YO_P_D <- LNYO_CV(n_remove=2,
                    trait_dat=deer_data,
                    clim=clim,
                    response="OrdinalDate",
                    null_fixed="MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                    null_random="(1|MumCode)+(1|BirthYear)",
                    clim_metric="mean",
                    df_sw=df)

saveRDS(L2YO_P_D, file = "L2YO_P_D_SW.RDS") 


## Permutation
L2YO_P_D_ran <- LNYO_CV_Ran(n_rep=500,
                            n_remove=2,
                            trait_dat=deer_data,
                            clim=clim,
                            response="OrdinalDate",
                            null_fixed="MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                            null_random="(1|MumCode)+(1|BirthYear)",
                            clim_metric="mean",
                            df_sw=df)
write.csv(L2YO_P_D_ran, "L2YO_P_D_ran.csv",row.names=F) 


###############################################
#### Parturition-Temperature-NotDetrending ####
###############################################

## Sliding window
L2YO_P_N <- LNYO_CV(n_remove=2,
                    trait_dat=deer_data,
                    clim=clim,
                    response="OrdinalDate",
                    null_fixed="MotherStatus+MumAge+I(MumAge^2)",
                    null_random="(1|MumCode)+(1|BirthYear)",
                    clim_metric="mean",
                    df_sw=df)

saveRDS(L2YO_P_N, file = "L2YO_P_N_SW.RDS") 


## Permutation
L2YO_P_N_ran <- LNYO_CV_Ran(n_rep=500,
                            n_remove=2,
                            trait_dat=deer_data,
                            clim=clim,
                            response="OrdinalDate",
                            null_fixed="MotherStatus+MumAge+I(MumAge^2)",
                            null_random="(1|MumCode)+(1|BirthYear)",
                            clim_metric="mean",
                            df_sw=df)
write.csv(L2YO_P_N_ran, "L2YO_P_N_ran.csv",row.names=F) 


############################################
#### BirthWeight-Temperature-Detrending ####
############################################

## Sliding window
L2YO_W_D <- LNYO_CV(n_remove=2,
                    trait=deer_wt_data, 
                    clim=clim, 
                    response="BirthWeight",
                    null_fixed="Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                    null_random="(1|MumCode)+(1|BirthYear)",
                    clim_metric="mean",
                    df_sw=df)

saveRDS(L2YO_W_D, file = "L2YO_W_D_SW.RDS") 


## Permutation
L2YO_W_D_ran <- LNYO_CV_Ran(n_rep=500,
                            n_remove=2,
                            trait=deer_wt_data, 
                            clim=clim, 
                            response="BirthWeight",
                            null_fixed="Sex+OrdinalDate+MotherStatus+BirthYear+MumAge+I(MumAge^2)",
                            null_random="(1|MumCode)+(1|BirthYear)",
                            clim_metric="mean",
                            df_sw=df)
write.csv(L2YO_W_D_ran, "L2YO_W_D_ran.csv",row.names=F) 


###############################################
#### BirthWeight-Temperature-NotDetrending ####
###############################################

## Sliding window
L2YO_W_N <- LNYO_CV(n_remove=2,
                    trait=deer_wt_data, 
                    clim=clim, 
                    response="BirthWeight",
                    null_fixed="Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                    null_random="(1|MumCode)+(1|BirthYear)",
                    clim_metric="mean",
                    df_sw=df)

saveRDS(L2YO_W_N, file = "L2YO_W_N_SW.RDS") 


## Permutation
L2YO_W_N_ran <- LNYO_CV_Ran(n_rep=500,
                            n_remove=2,
                            trait=deer_wt_data, 
                            clim=clim, 
                            response="BirthWeight",
                            null_fixed="Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)",
                            null_random="(1|MumCode)+(1|BirthYear)",
                            clim_metric="mean",
                            df_sw=df)
write.csv(L2YO_W_N_ran, "L2YO_W_N_ran.csv",row.names=F) 

