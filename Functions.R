library(lme4)

#### Sliding window ####

slidwin <- function(from, ndays, null_fixed, null_random, 
                    trait_dat, trait_year,clim_year, clim_orddate, 
                    clim_clim, clim_metric, save_as){
  
  # make temp data wide- row for each year, days backwards from the start date ("from")
  yrs <- min(trait_year):max(trait_year)
  clim <- data.frame(matrix(NA,nrow=length(yrs),ncol=ndays))
  
  for(i in 1:length(yrs)){
    X <- which((clim_year==yrs[i])&(clim_orddate==from)==T)
    clim[i,] <- clim_clim[X:(X-ndays+1)]
    rm(X)
  }
  
  clim$yr <- yrs
  store <- pmatch(trait_year,clim$yr,duplicates.ok = T)
  
  ## null model for comparison
  null_mod <- lmer(paste0(null_fixed,"+",null_random),data=trait_dat, REML=FALSE)
  null_AIC <- AIC(null_mod)
  
  ## dataframe of windows based on column number
  df <- data.frame(start = rep(seq(1,ndays,14),1,each=length(seq(13,ndays,14))))
  plus <- rep(seq(13,ndays,14),length(seq(1,ndays,14)))
  df$end <- df$start+plus
  df <- df[-which((df$end>ndays)==T),]
  df$start_ord_ref <- from-df$start+1
  df$duration <- df$end-df$start+1
  df$wndw_ID <- paste0("day_",df$start_ord_ref,"_for_",df$duration)
  
  ## progress bar
  pb <- txtProgressBar(min = 0,      # Minimum value of the progress bar
                       max = nrow(df), # Maximum value of the progress bar
                       style = 3,    # Progress bar style (also available style = 1 and style = 2)
                       width = 50,   # Progress bar width. Defaults to getOption("width")
                       char = "|")   # Character used to create the bar
  
  ## sliding window  
  for(i in 1:nrow(df)){
    clim_var <- apply(clim[,(df$start[i]:df$end[i])],1,clim_metric)
    trait_dat$clim_var <- clim_var[store]
    
    mod <- lmer(paste0(null_fixed,"+ clim_var +",null_random),data=trait_dat, REML=FALSE)
    
    df$AIC[i] <- AIC(mod)
    df$deltaAIC[i] <- AIC(mod)-null_AIC
    df[i,(8:(7+length(fixef(mod))))] <- unname(fixef(mod))
    df[i,((8+length(fixef(mod))):(7+length(fixef(mod))+nrow(as.data.frame(VarCorr(mod)))))] <- as.data.frame(VarCorr(mod))[,4]
    df$clim_var_sd[i] <- summary(mod)$coef["clim_var","Std. Error"]
    df$temporal_cor[i] <- cor.test(clim$yr,clim_var)$estimate
    df$temporal_cor_p[i] <- cor.test(clim$yr,clim_var)$p.value
    
    setTxtProgressBar(pb, i)
  }
  
  colnames(df)[(8:(7+length(fixef(mod))))] <- names(fixef(mod))
  colnames(df)[((8+length(fixef(mod))):(7+length(fixef(mod))+nrow(as.data.frame(VarCorr(mod)))))] <- as.data.frame(VarCorr(mod))[,1]
  
  write.csv(df, file=paste0(comppath,"Results/",save_as,".csv"),row.names = F)
  
  return(df)
  
}


#### Sliding window permutation ####

slidwin_rand <- function(rep, from, ndays, null_fixed, null_random, 
                         trait_dat, trait_year, clim_year, clim_orddate,
                         clim_clim, clim_metric, save_as){
  
  # make temp data wide- row for each year, days backwards from the start date
  yrs <- min(trait_year):max(trait_year)
  clim <- data.frame(matrix(NA,nrow=length(yrs),ncol=ndays))
  
  for(i in 1:length(yrs)){
    X <- which((clim_year==yrs[i])&(clim_orddate==from)==T)
    clim[i,] <- clim_clim[X:(X-ndays+1)]
    rm(X)
  }
  clim$yr <- yrs
  
  # null model for comparison
  null_mod <- lmer(paste0(null_fixed,"+",null_random),data=trait_dat, REML=FALSE)
  null_AIC <- AIC(null_mod)
  
  df_ran <- data.frame(matrix(NA, nrow=rep,ncol=7))
  
  for(j in 1:rep){
    ## dataframe of windows based on column number
    df <- data.frame(start = rep(seq(1,ndays,14),1,each=length(seq(13,ndays,14))))
    plus <- rep(seq(13,ndays,14),length(seq(1,ndays,14)))
    df$end <- df$start+plus
    df <- df[-which((df$end>ndays)==T),]
    df$start_ord_ref <- from-df$start+1
    df$duration <- df$end-df$start+1
    df$wndw_ID <- paste0("day_",df$start_ord_ref,"_for_",df$duration)
    
    ## progress bar
    pb <- txtProgressBar(min = 0,      # Minimum value of the progress bar
                         max = nrow(df), # Maximum value of the progress bar
                         style = 3,    # Progress bar style (also available style = 1 and style = 2)
                         width = 50,   # Progress bar width. Defaults to getOption("width")
                         char = "|")   # Character used to create the bar
    
    ## randomise years and link to trait
    clim$ran_yr <- sample(clim$yr, nrow(clim))
    store_ran <- pmatch(trait_year,clim$ran_yr,duplicates.ok = T)
    
    ## sliding window    
    for(i in 1:nrow(df)){
      clim_var <- apply(clim[,(df$start[i]:df$end[i])],1,clim_metric)
      trait_dat$clim_var <- clim_var[store_ran]
      
      mod <- lmer(paste0(null_fixed,"+ clim_var +",null_random),data=trait_dat, REML=FALSE)
      
      df$AIC[i] <- AIC(mod)
      df$deltaAIC[i] <- AIC(mod)-null_AIC
      
      setTxtProgressBar(pb, i)
    }
    
    colnames(df_ran) <- colnames(df)
    df_ran[j,] <- df[which(df$deltaAIC==min(df$deltaAIC)),]
    
    rm(df)
    clim$ran_yr <- NULL
    print(paste("rep",j,"of",rep))
  }
  
  write.csv(df_ran, file=paste0(comppath,"Results/",save_as,"_ran.csv"),row.names=F)
  
  return(df_ran)
}


#### Sliding window and Permutation ####

slidwin_full <- function(rep, from, ndays, null_fixed, null_random,  
                         trait_dat, trait_year, clim_year, clim_orddate, 
                         clim_clim, clim_metric, save_as){
  
  slid <- slidwin(from=from, 
                  ndays=ndays, 
                  null_fixed=null_fixed, 
                  null_random=null_random, 
                  trait_dat=trait_dat, 
                  trait_year=trait_year,
                  clim_year=clim_year, 
                  clim_orddate=clim_orddate, 
                  clim_clim=clim_clim,
                  clim_metric=clim_metric,
                  save_as=save_as)
  
  rand <- slidwin_rand(from=from, 
                       ndays=ndays, 
                       null_fixed=null_fixed,
                       null_random=null_random,  
                       trait_dat=trait_dat, 
                       trait_year=trait_year,
                       clim_year=clim_year, 
                       clim_orddate=clim_orddate, 
                       clim_clim=clim_clim,
                       clim_metric=clim_metric,
                       save_as=save_as,
                       rep=rep)
  
  
  return(list(slid,rand))
}
