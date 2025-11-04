library(readr)
 Fars_clean_data <- read_csv("data/processed/Fars_clean data.csv")
View(Fars_clean_data)
 fars= Fars_clean_data
 persons = as.numeric(fars$persons); persons = persons[!is.na(persons)]
 fatals  = as.numeric(fars$fatals);  fatals  = fatals[!is.na(fatals)]
#center of spread
 Center_Spread = data.frame(
        variable = c("persons","fatals"),
       mean  = c(mean(persons),  mean(fatals)),
        median = c(median(persons),median(fatals)),
      variance = c(var(persons),   var(fatals)),
        sd= c(sd(persons),    sd(fatals)) )
  print(center_spread)
  
  # center of spread result 
  # variable  /   mean median  variance        sd
  #1)  persons    2.214166      2 3.1837020   1.7842931
  #2)   fatals     1.084344    1 0.1221536    0.3495048
  #milestone 5 explanations
  # mean ≈ 2.21, median 2 means that most crashes are small and only a few big ones sit out,
  #mean 1.08, median 1, SD 0.35 for fatals means that mos accidents have 1 death and only a few have more than that(trimmed mean would be better because there are only a few are large crashes)
  fatals_tmean10  = mean(fatals,  trim = 0.10) #= 1
  persons_tmean10 = mean(persons, trim = 0.10) #= 1.90
  #With a 10% trim, the average number of people per crash drops from about 2.21 to about 1.90, so a few large crashes were inflating the regular mean. thats why i choose the trimmed means
  
  #scatterplot and correlation
  plot(fars$persons, fars$fatals,
       main = "Persons vs Fatalities", xlab = "Persons", ylab = "Fatalities")
  abline(lm(fatals ~ persons, data = fars))
  cor(fars$persons, fars$fatals, use = "complete.obs")
  # cor = 0.28879
  #data analysis of milstone  6
 #correlation is around 0.29, is a weak positive relationship. Crashes with more people tend to have slightly more fatalities but not strongly enough to predict deaths per crsash