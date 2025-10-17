# Load in all necessary packages
library(tidyverse)
library(table1)
library(gridExtra)
library(ggfortify)
library(mplot)
library(caret)

set.seed(202406)

#Data Preparation
data.raw = read.table("student-mat.csv",sep=";",header=TRUE)
factorcols = setdiff(colnames(data.raw),c('age','G1','G2','G3','absences')) #Get all the columns to be turned into factors
data.school = data.raw %>% mutate_at(factorcols, as.factor)
cols.non_predict = c('G1','G2')
cols.predict = c('G3','school','address','traveltime','studytime','paid','activities','internet','romantic','famrel','goout','health','absences','freetime')
data.school = select(data.school, all_of(cols.predict)) # Remove all the variables we decided against using.

# Basic Models

# Model Type 1a - Full Model
model.full = lm(G3 ~., data = data.school)

# Model Type 1b - Empty Model
model.empty = lm(G3~1, data = data.school)

# Model Type 2a - Step Back AIC
model.step_back_aic = step(model.full,
                     direction = "backward",
                     trace = FALSE)

# Model Type c - Optimal Model
model.optimal = lm(G3~romantic+internet+goout+address+freetime+paid, data = data.school)

# Model Stability
vis.full = mplot::vis(model.full, B=100, see = 1,nbest=5) #WARNING!!! this line takes a while to run. Run only if necessary

plot(vis.full,interactive=TRUE,which='vip')
plot(vis.full,interactive=TRUE,which='boot', highlight = 'romanticyes') #Strong separation in this plot, so this is important variable
#plot(vis.full,interactive=TRUE,which='boot', highlight = 'Walc3') #Not as important as it seemed, probably drop
plot(vis.full,interactive=TRUE,which='boot', highlight = 'internetyes') #Some Separation, worth keeping
plot(vis.full,interactive=TRUE,which='boot', highlight = 'goout2') #Less separation than Internet_yes

# Fix Parallel Computing
unregister_dopar <- function() { #Code below with cv sometimes causes issues about connection, run this function to solve it.
  env <- foreach:::.foreachGlobals
  rm(list=ls(name=env), pos=env)
}

# Model Evaluation
cv.empty = train(
  G3~romantic, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.bad = train(
  G3~school, 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.full = train(
  G3~., 
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.step_back = train(
  G3~address+paid+internet+romantic+goout,
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.optimal = train(
  G3~romantic+internet+goout+address+paid+freetime,
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv.opt_cont = train(
  G3~romantic+goout+internet+address+traveltime+studytime+paid+famrel+health,
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv_results = resamples(list(continuous=cv.opt_cont,simple=cv.empty, bad = cv.bad, step=cv.step_back,optimal=cv.optimal, full=cv.full))

plot.MAE = ggplot(cv_results, metric = 'MAE')+labs(y='MAE')+theme_bw()
plot.RMSE = ggplot(cv_results, metric = 'RMSE')+labs(y='RMSE')+theme_bw()
plot.Rsquared = ggplot(cv_results, metric = 'Rsquared')+labs(y='Rsquared')+theme_bw()
gridExtra::grid.arrange(plot.MAE,plot.RMSE,plot.Rsquared,nrow=3)

# Interaction effect

school.main = data.school[,c('romantic','internet','goout','address','paid','freetime')]
school.main$y = residuals(model.optimal)
model.optimal_interactions = lm(y~.*. - romantic-internet-goout-address-paid-freetime, data = school.main)

vis.optimal_interactions = vis(model.optimal_interactions, B= 5) #WARNING!!! this line takes a while to run. Run only if necessary
plot(vis.optimal_interactions,interactive=TRUE,which='vip')
# From the plot, include c(goout.paid, internet.goout, romantic.paid, address.paid, romantic.internet, goout.address)

model.final = lm(G3~romantic+internet+goout+address+paid+freetime+goout*paid+address*paid, data=data.school)

cv.final = train(
  G3~romantic+internet+goout+address+paid+freetime+goout*paid+address*paid,
  data.school,
  method = 'lm',
  trControl = trainControl(
    method = 'cv', number = 10,
    verboseIter = FALSE
  )
)

cv_results = resamples(list(full = cv.full, optimal = cv.optimal, optimal_w_int = cv.final, minimal = cv.empty))

plot.MAE = ggplot(cv_results, metric = 'MAE')+labs(y='MAE')+theme_bw()
plot.RMSE = ggplot(cv_results, metric = 'RMSE')+labs(y='RMSE')+theme_bw()
plot.Rsquared = ggplot(cv_results, metric = 'Rsquared')+labs(y='Rsquared')+theme_bw()
gridExtra::grid.arrange(plot.MAE,plot.RMSE,plot.Rsquared,nrow=3)