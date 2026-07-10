install.packages("readxl")
install.packages("lubridate")
install.packages("dplyr")
install.packages("ROSE")
library(readxl) # load read xl library
library(rpart) # load r part library
library(rpart.plot) # load rpart.plot library
library(dplyr) # load dplyr library
library(lubridate) # load lubridate library
library(ROSE) # load ROSE library
library(ROCR) # load ROCR library
library(nnet) # load nnet library
# Produce lift chart 
# input y=binary target, p=Prob{Y=1}
# use add=T if add lift Chart to existing plot
# color=col (default='black')
lift<-function(y,p,add=F,col='black') {
  ysort<-y[order(p,decreasing=T)]		# sort y according to p
  n<-length(y)				# get legnth of y
  ny<-sum(y)				# compute no. of 1 in y
  p0<-ny/n				# unconditional pr(Y=1)
  prop<-(1:n)/n				# x-coordinates
  cp<-cumsum(ysort)/(1:n)		# cumulative proportion
  cp<-cp/p0				# lift value
  if (add==F) {				# add=F, create a new plot
    # lift plot
    plot(prop,cp,type='l',col=col,main='Lift chart')
    abline(h=1,lty=3) 			# reference line lift value=1
  } else 					# add to existing plot
    lines(prop,cp,type='l',col=col) 
}
# function to compute area of curve
# input x,y coordinates
auc<-function(x,y) {
  n<-length(x)			# obtain no of points
  h<-(y[1:(n-1)]+y[2:n])/2		# compute the height
  area<-0			# initialize area to 0
  for (i in 1:(n-1)) {
    area<-area+h[i]/n		# accumulate area of rectangle
  }
  area				# output
}
# Produce cumulative gain chart and using auc() to compute area under curve 
# input y=binary target, p=Prob{Y=1} 
# use add=T if add gain Chart to existing plot
# color=col (default='black')
gain<-function(y,p,add=F,col='black') {
  ysort<-y[order(p,decreasing=T)]		# sort y according to p
  n<-length(y)				# get legnth of y
  ny<-sum(y)				# compute no. of 1 in y
  p0<-ny/n				# unconditional pr(Y=1)
  prop<-(1:n)/n				# x-coordinates
  cp<-cumsum(ysort)/ny			# cumulative gain
  if (add==F) {							# add=F, create a new plot
    plot(prop,cp,type='l',col=col,main='Cumulative Gain chart')	# lift chart
    abline(a=0,b=1,lty=3) 						# reference line
  } else 								# add to existing plot
    lines(prop,cp,type='l',col=col)
  
  area<-auc(prop,cp)			# compute area under curve
  cat('area under curve',area,'\n')		# output are under curve
}
# Load data
df_accident <- read_excel("24pubdb.xls", sheet = "accident2024")
df_extra <- read_excel("Attachment2024.xls", sheet = "accident2024")
df_vehicle <- read_excel("24pubdb.xls", sheet = "vehicle2024")
# Merge datasets
df <- df_accident %>%
  left_join(
    df_extra %>% select(-`District Council District`),
    by = "Serial"
  )
# Rename df columns
colnames(df) <- c(
  "serial",
  "severity",
  "district",
  "hit_and_run",
  "weather",
  "rain",
  "natural_light",
  "junction_control",
  "road_classification",
  "vehicle_movements",
  "type_of_collision",
  "num_vehicles_involved",
  "num_casualties",
  "date",
  "time",
  "accident_easting",
  "accident_northing",
  "street_name"
)
# Convert date + time to datetime
df <- df %>%
  mutate(
    date = as.Date(date),
    datetime = date + minutes(time)
  )
# Time slot
df <- df %>%
  mutate(
    time_slot = case_when(
      hour(datetime) >= 0 & hour(datetime) < 6  ~ 0,  # Late Night
      hour(datetime) >= 6 & hour(datetime) < 12 ~ 1,  # Morning
      hour(datetime) >= 12 & hour(datetime) < 18 ~ 2, # Afternoon
      TRUE ~ 3                                      # Evening
    )
  )
# Holiday
holiday_dates <- as.Date(c(
  "2024-01-01",
  "2024-02-10",
  "2024-02-12",
  "2024-02-13",
  "2024-03-29",
  "2024-03-30",
  "2024-04-01",
  "2024-04-04",
  "2024-05-01",
  "2024-05-15",
  "2024-06-10",
  "2024-07-01",
  "2024-09-18",
  "2024-10-01",
  "2024-10-11",
  "2024-12-25",
  "2024-12-26"
))
# Holiday = 1 if that day is Sunday or HK public holiday
df <- df %>%
  mutate(
    is_holiday = as.integer(
      date %in% holiday_dates |
        weekdays(date) == "Sunday"
    )
  )
# combine fatal and serious case and convert to binary
df$severity<-ifelse(df$severity==3, 0, 1)
df$severity<-factor(df$severity)
# Rename df_vehicle columns
colnames(df_vehicle) <- c(
  "serial",
  "driver_age",
  "driver_sex",
  "year_of_manufacture",
  "severity",
  "vehicle_class"
)
df_vehicle <- df_vehicle %>%
  mutate(
    vehicle_class = recode(as.character(vehicle_class),
                           "1" = "motorcycle",
                           "2" = "private_car",
                           "3" = "public_light_bus",
                           "4" = "light_goods_vehicle",
                           "5" = "medium_goods_vehicle",
                           "6" = "heavy_goods_vehicle",
                           "7" = "franchised_public_bus",
                           "8" = "non_franchised_public_bus",
                           "9" = "taxi",
                           "10" = "bicycle",
                           "11" = "tram",
                           "12" = "light_rail_vehicle",
                           "13" = "others"
    )
  )
df_vehicle$severity<-NULL # remove severity to avoid duplicate in df
sum(is.na(df_vehicle$year_of_manufacture)) # check no. of na
df_vehicle$year_of_manufacture <- as.numeric(df_vehicle$year_of_manufacture) # convert year to numeric
sum(is.na(df_vehicle$year_of_manufacture)) # check no. of na again
df_vehicle <- df_vehicle %>%
  mutate(
    # clean invalid values
    driver_age = ifelse(driver_age == 999, NA, driver_age)
  ) %>%
  group_by(vehicle_class) %>%
  mutate(
    # replace NA with group median
    driver_age = ifelse(
      is.na(driver_age),
      median(driver_age, na.rm = TRUE),
      driver_age
    ),
    year_of_manufacture = ifelse(
      is.na(year_of_manufacture),
      median(year_of_manufacture, na.rm = TRUE),
      year_of_manufacture
    )
  ) %>%
  ungroup()
# calculate age of vehicle
df_vehicle <- df_vehicle %>%
  mutate(
    vehicle_age = 2024 - year_of_manufacture
  )
df_vehicle$year_of_manufacture <- NULL # drop year_of_manufacture
# convert to dummy variable
df_vehicle <- df_vehicle %>%
  mutate(
    is_young_driver = as.integer(driver_age < 25),
    is_old_driver   = as.integer(driver_age > 65),
    is_old_vehicle  = as.integer(vehicle_age > 10)
  )
# Convert vehicle class to dummies such that 0 = vehicle type did not involve in the accident and 1 = vehicle type involved in the accident
df_vehicle_agg <- df_vehicle %>%
  group_by(serial) %>%
  summarise(
    has_motorcycle = as.integer(any(vehicle_class == "motorcycle")),
    has_private_car = as.integer(any(vehicle_class == "private_car")),
    has_taxi = as.integer(any(vehicle_class == "taxi")),
    # buses
    has_public_light_bus = as.integer(any(vehicle_class == "public_light_bus")),
    has_bus = as.integer(any(vehicle_class %in% c(
      "franchised_public_bus",
      "non_franchised_public_bus"
    ))),
    # goods vehicles
    has_goods_vehicle = as.integer(any(vehicle_class %in% c(
      "light_goods_vehicle",
      "medium_goods_vehicle",
      "heavy_goods_vehicle"
    ))),
    # others
    has_bicycle = as.integer(any(vehicle_class == "bicycle")),
    has_tram = as.integer(any(vehicle_class == "tram")),
    has_light_rail = as.integer(any(vehicle_class == "light_rail_vehicle")),
    has_others = as.integer(any(vehicle_class == "others")),
    # age
    has_young_driver = as.integer(any(is_young_driver == 1)),
    has_old_driver   = as.integer(any(is_old_driver == 1)),
    has_old_vehicle  = as.integer(any(is_old_vehicle == 1)),
    .groups = "drop"
  )
# join data
df <- df %>%
  left_join(df_vehicle_agg, by = "serial")
# create count of total vehicle type
df <- df %>%
  mutate(
    total_vehicle_types = 
      has_motorcycle +
      has_private_car +
      has_taxi +
      has_public_light_bus +
      has_bus +
      has_goods_vehicle +
      has_bicycle
  )
# Remove cases which only contains bicycles
df <- df %>%
  filter(!(has_bicycle == 1 & total_vehicle_types == 1))
# remove cases which has tram, light rail and others due to small presence
df <- df %>%
  filter(!(has_tram == 1 | has_light_rail == 1 | has_others == 1))
# impute missing value by date and time slot
df <- df %>%
  mutate(
    weather = na_if(weather, 9),
    rain = na_if(rain, 9),
    natural_light = na_if(natural_light, 9)
  )
# mode function
get_mode<-function(x) {
  ux<-na.omit(x)
  if(length(ux)==0) return(NA)
  ux[which.max(tabulate(match(ux, ux)))]
}
# impute weather and rain by date and timeslot
df <- df %>%
  group_by(date, time_slot) %>%
  mutate(
    weather = ifelse(is.na(weather), get_mode(weather), weather),
    rain = ifelse(is.na(rain), get_mode(rain), rain)
  ) %>%
  ungroup()
# impute natural light by timeslot
df <- df %>%
  group_by(time_slot) %>%
  mutate(
    natural_light = ifelse(
      is.na(natural_light),
      get_mode(natural_light),
      natural_light
    )
  ) %>%
  ungroup()
# drop useless columns
df$serial<-NULL # irrelevant
df$hit_and_run<-NULL # imbalance
df$road_classification<-NULL # imbalance
df$date<-NULL # use timeslot
df$time<-NULL # use timeslot
df$accident_easting<-NULL # use district
df$accident_northing<-NULL # use district
df$street_name<-NULL # use district
df$datetime<-NULL # use timeslot
df$total_vehicle_types<-NULL # for data cleaning only
df$has_tram<-NULL # sample size too small
df$has_light_rail<-NULL # sample size too small
df$has_others<-NULL # sample size too small
summary(df)
# Check imbalance
table(df$severity)
prop.table(table(df$severity))
# convert to factor
df <- df %>%
  mutate(
    district = as.factor(district),
    weather = as.factor(weather),
    rain = as.factor(rain),
    natural_light = as.factor(natural_light),
    junction_control = as.factor(junction_control),
    vehicle_movements = as.factor(vehicle_movements),
    type_of_collision = as.factor(type_of_collision),
    time_slot = as.factor(time_slot)
  )
# train test split
ransub<-function(df,r,seed=42) { 
  set.seed(seed) # set random seed
  n<-nrow(df) # get row size of df
  id<-sample(1:n,size=round(n*r),replace=F) # generate id 
  train<-df[id,] # training data 
  test<-df[-id,] # testing data 
  out<-list(id,train,test) # create output list 
  names(out)<-c('id','train','test') # apply names to out   
  out # output  
} 
out<-ransub(df,0.7) # random partition with r=0.7
d0<-out$train # training dataset 
d1<-out$test # testing dataset 
n0<-nrow(d0) # get sample size of d0
n1<-nrow(d1) # get sample size of d1
# random oversampling
os<-ovun.sample(
  severity ~ ., 
  data=d0,
  method="over",
  N=max(table(d0$severity)) * 2  # balance classes
)$data
nos<-nrow(os) # get sample size of os
x0<-os[,2:22]
x1<-d1[,2:22]
y0<-os$severity
y1<-d1$severity
# classification tree
ctree <- rpart(severity ~ ., data=os)
print(ctree)
rpart.plot(ctree,extra=101)
# random forest
ns<-100 # set no. of tree in random tree
pred<-matrix(0,nrow=n1,ncol=ns) # initialize the prediction results to zero
pred_0<-matrix(0, nrow = nos, ncol=ns)
for (i in 1:ns) {
  id<-sample(1:nos,replace=T) # draw n0 random integers with replacement 
  ds<-os[id,] # draw random sample 
  ctree<-rpart(severity~.,data=ds,method="class")  
  pr1 <- predict(ctree,d1,type='prob')
  pred[, i]<-pr1[, 2] # probability of class "1"
  pr0<-predict(ctree,os,type='prob')
  pred_0[, i]<-pr0[, 2] # probability of class "1"
}
pr<-apply(pred,1,mean)   # compute row mean of pred
pr_train<-apply(pred_0,1,mean)   # compute row mean of pred
pr1<-(pr>0.5)+0     # make final prediction 
(tab<-table(pr1,d1$severity))   # classification table for random forest 
erate<-function(tab) {1-sum(diag(tab))/sum(tab)} 
f1sc<-function(tab) { # assume the input tab is 2x2 with 1st row an column as negative 
  er<-erate(tab)
  prec<-tab[2,2]/(tab[2,2]+tab[2,1]) # compute precision
  recall<-tab[2,2]/(tab[2,2]+tab[1,2]) # compute recall
  f1<-2*prec*recall/(prec+recall) # compute F1 score
  cat('erate =',er, 'precision =', prec, ' recall =', recall, ' F1 score =', f1, '\n') 
} 
f1sc(tab)
y1<-d1$severity
roc_rf<-prediction(pr, y1)
perf_rf<-performance(roc_rf,"tpr","fpr") # performance of roc
plot(perf_rf,print.cutoffs.at=seq(0,1,0.1),text.adj=c(-0.2,0.5))  # plot with diff c 
abline(a=0,b=1) # add in reference line 
# Area under ROC curve 
as.numeric(performance(roc_rf,"auc")@y.values) # output area under curve
p1_rf<-apply(pred,1,mean)
p0_rf<-apply(pred_0,1,mean)
y1_num<-as.numeric(as.character(d1$severity))
y0_num<-as.numeric(as.character(os$severity))
# lift chart
lift(y1_num,p1_rf,col='red') # lift chart for d1 with red color 
lift(y0_num,p0_rf,add=T) # lift chart for d0
# gain chart
gain(y0_num,p0_rf)
gain(y1_num,p1_rf,add=T,col='red') # gain chart for d1 wjth red color 
# logistic regression
# backward elimination
fit_glm <- glm(severity ~ .,data = os,family=binomial)
summary(fit_glm)
backward_model <- step(fit_glm,direction="backward")
summary(backward_model)
pr_log<-predict(backward_model,newdata=d1,type="response")
roc_log<-prediction(pr_log, y1_num)
perf_log<-performance(roc_log,"tpr","fpr")
plot(perf_log,print.cutoffs.at=seq(0,1,0.1),text.adj=c(-0.2,0.5))
abline(a=0,b=1)# add in reference line 
auc_log<-as.numeric(performance(roc_log,"auc")@y.values)
cat("Logistic Regression AUC:",auc_log,"\n")
# Confusion table and F1 at 0.5 threshold
pr_log_class<-as.integer(pr_log>0.5)
tab_log<-table(pr_log_class, d1$severity)
f1sc(tab_log)
# lift chart
p0_log<-backward_model$fit
p1_log<-predict(backward_model,d1,type="response") # use predict() on the testing data d1
xb<-predict(backward_model,os) # get x'b in d0 
plot(sort(xb),y0_num, main="x'b vs pr(Y=1|x)")
lines(sort(xb),sort(p0_log),type='l',col='red')  # add in fitted logistic function 
lift(y1_num,p1_log,col='red') # lift chart for d1 with red color 
lift(y0_num,p0_log,add=T) # lift chart for d0
# gain chart
gain(y0_num,p0_log)
gain(y1_num,p1_log,add=T,col='red') # gain chart for d1 wjth red color 
# ANN function
ann_log<-function(x0,y0,x1,y1,size,maxit=100,trace=F,ntry=5) {
  y0<-factor(y0)			# make sure y0, y1 are factor
  y1<-factor(y1)
  ny<-length(levels(y0))		# get no. of levels in y0
  
  # run nnet() for the first time and save result
  ann0<-nnet(y0~.,data=x0,size=size,maxit=maxit,linout=F,trace=trace)
  
  v0<-ann0$value		# save value to v0
  pr<-ann0$fit			# in-sample prediction
  # check if y0 is binary
  if (ny==2) pred<-(pr>0.5)+0 else pred<-max.col(pr)
  
  tab0<-table(pred,y0)
  e0<-erate(tab0)			# training error rate
  ann1<-ann0			# initialize ann1
  
  pr<-predict(ann0,x1)		# out-sample prediciton
  # make prediction according to y0 is binary or not
  if (ny==2) pred<-(pr>0.5)+0 else pred<-max.col(pr)
  
  tab1<-table(pred,y1)
  e1<-erate(tab1)			# testing error rate
  
  for (i in 2:ntry) {		# run from 2 to ntry times
    ann<-nnet(y0~.,data=x0,size=size,maxit=maxit,linout=F,trace=trace)
    
    # compute training error rate
    if (ann$value<v0) {		# check if current result is better
      v0<-ann$value
      ann0<-ann			# save current net
      
      pr<-ann0$fit			# in-sample prediction
      # check if y0 is binary
      if (ny==2) pred<-(pr>0.5)+0 else pred<-max.col(pr)
      
      tab<-table(pred,y0)
      e0<-erate(tab)		# training error rate
      tab0<-tab			# save current table
    }
    
    # compute testing error rate
    pr<-predict(ann,x1)		# out-sample prediciton
    # make prediction according to y0 is binary or not
    if (ny==2) pred<-(pr>0.5)+0 else pred<-max.col(pr)
    
    tab<-table(pred,y1)
    err<-erate(tab)		# testing error rate
    
    if(err<e1) {			# check if current e1 is smaller
      e1<-err			# save current result
      ann1<-ann			# save current net
      tab1<-tab			# save current table
    }
  }				# end of for-loop	
  
  out<-list(e0,e1,tab0,tab1,ann0,ann1)	# output list
  names(out)<-c("err0","err1","tab0","tab1","net0","net1")
  out					# output
}  
# ann with log reg feature selection
d0_ann<-os # create copy of os
d1_ann<-d1 # create copy of d1
d0_ann$has_taxi<-NULL # remove taxi as it is removed in logistic regression
d1_ann$has_taxi<-NULL # remove taxi as it is removed in logistic regression
x0<-d0_ann[,2:21]
x1<-d1_ann[,2:21]
accident.nn3<-ann_log(x0,y0,x1,y1,size=3,ntry=20) # ann3
f1sc(accident.nn3$tab1)
accident.nn5<-ann_log(x0,y0,x1,y1,size=5,ntry=20) # ann5
f1sc(accident.nn5$tab1)
accident.nn10<-ann_log(x0,y0,x1,y1,size=10,ntry=20) # ann10
f1sc(accident.nn10$tab1)
accident.nn15<-ann_log(x0,y0,x1,y1,size=15,ntry=20) # ann15
f1sc(accident.nn15$tab1)
# use ann3 with highest f1 score
pr_ann<-predict(accident.nn3$net1,x1)
roc_ann<-prediction(pr_ann,y1)
perf_ann<-performance(roc_ann,"tpr","fpr") # performance of roc
plot(perf_ann,print.cutoffs.at=seq(0,1,0.1),text.adj=c(-0.2,0.5))
abline(a=0,b=1) # add in reference line
p1_ann<-predict(accident.nn3$net1,x1)
p0_ann<-predict(accident.nn3$net1,x0)
# ann15 with lowest error rate
pr_ann15<-predict(accident.nn15$net1,x1)
roc_ann15<-prediction(pr_ann15,y1)
perf_ann15<-performance(roc_ann15,"tpr","fpr") # performance of roc
plot(perf_ann15,print.cutoffs.at=seq(0,1,0.1),text.adj=c(-0.2,0.5))
abline(a=0,b=1) # add in reference line
p1_ann15<-predict(accident.nn15$net1,x1)
p0_ann15<-predict(accident.nn15$net1,x0)
# lift chart
lift(y1_num,p1_ann15,col='red') # lift chart for d1 with red color 
lift(y0_num,p0_ann15,add=T) # lift chart for d0
# gain chart
gain(y0_num,p0_ann15)
gain(y1_num,p1_ann15,add=T,col='red') # gain chart for d1 wjth red color
# final comparison
# auc
plot(perf_rf,col="red")
plot(perf_log,col="blue",add=TRUE)
plot(perf_ann,col="green",add=TRUE)
abline(a=0,b=1)# add in reference line 
# lift chart
lift(y1_num,p1_rf,col='red')
lift(y1_num,p1_log,add=TRUE,col='blue')
lift(y1_num,p1_ann,add=TRUE,col='green')
# gain chart
gain(y1_num,p1_rf,col='red')
gain(y1_num,p1_log,add=TRUE,col='blue')
gain(y1_num,p1_ann,add=TRUE,col='green')