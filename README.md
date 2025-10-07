# RedDeerSlidingWindow
Data and code for "Addressing biases in sliding window analysis gives new insight into the response of parturition date to weather in a wild mammal"

clim_data.csv (Data) Weather variable data
deer_data.csv (Data) Deer reproduction data
SlidingWindows.csv (Data) Table of the different sliding window compositions run
Datafiles.R (Code) Datafile manipulation
Functions.R (Code) Functions for running sliding windows and permutations
Temp_SlidingWindows.R (Code) Sliding windows run with temperature as the weather variable
Precip_SlidingWindows.R (Code) Sliding windows run with precipitation as the weather variable
Wind_SlidingWindows.R (Code) Sliding windows run with wind speed as the weather variable
Results.R (Code) Organising and plotting main results
CrossValidations_Functions.R (Code) Function for running sliding windows and permutations that uses cross validation
CrossValidations_Temperature_2year.R (Code) Cross validation sliding windows run with temperature as the weather variable
CrossValidations_Results.R (Code) Organising and plotting cross validation sliding window results
