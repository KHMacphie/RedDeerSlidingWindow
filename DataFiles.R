deer_data <- read.csv("deer_data.csv")

# Correct characters in Naïve if needed
deer_data$MotherStatus <- ifelse(deer_data$MotherStatus=="Na\xefve", "Naïve", deer_data$MotherStatus)

# Calculate annual mean timing and weight
annual_mns <- summarise(group_by(deer_data,BirthYear),
                        MeanDate=mean(OrdinalDate),
                        MeanWeight=mean(BirthWeight, na.rm=T))

# Weight data set- removing NAs
deer_wt_data <- deer_data[-which(is.na(deer_data$BirthWeight)==T),]
