## Building a Regression Tree from Scratch

training = read.csv('BballData2024Clean.csv')
attach(training)
# Explore the data...

n = nrow(training)
library(tree)
tree.mod = tree(as.factor(y) ~ d + as.factor(oBall),
                control = tree.control(nobs=n, mindev=0.005),
                data=training)
plot(tree.mod)
text(tree.mod, pretty = 0)

###------------------------------------------------------------------
# TASK 1: Calculate the total RSS before any splitting.
# Hint: All data is in one node, predicted value is the mean y-value.
###------------------------------------------------------------------
total_rss = sum((???)^2) # calculate residual sum of squares
total_rss
# CHECK: If coded correctly, total_rss should be approx 79.747

###------------------------------------------------------------------
# TASK 2: Find the mean y-value in each oBall node, then find the RSS in each.
# Sum these two RSS values for the (total) RSS.
###------------------------------------------------------------------
mean(y[oBall=="Yes"]); mean(y[oBall=="No"])

rss_yes = # calculate RSS if oBall=="Yes"
rss_no = # calculate RSS if oBall=="No"
total_oBall_rss = rss_yes + rss_no
total_oBall_rss
# CHECK: If coded correctly, total_oBall_rss should be approx 78.369

###------------------------------------------------------------------
# TASK 3: Suppose the cutpoint is 17.5. Find the RSS.
###------------------------------------------------------------------
rss_left = sum((y[d < 17.5] - ???)^2)
rss_right = # calculate RSS for the right branch (i.e. d>=17.5)
total_d175_rss = rss_left + rss_right
total_d175_rss
# CHECK: If coded correctly, total_d175_rss should be approx 75.871

###------------------------------------------------------------------
# TASK 4: Write a function to automate calculating Deviance for any value of `d`.
###------------------------------------------------------------------
calc.dev = function(y, d, cutpoint){
  # Left Node
  node_L = which(d ??? cutpoint)
  ns_L = table(y[node_L])
  p_L = mean(y[node_L])
  ps_L = c(1-p_L, p_L)
  DL = -2 * sum(ns_L * log(ps_L))

  # Right Node
  node_R = which(d ??? cutpoint)
  ns_R = table(???)
  p_R = mean(???)
  ps_R = c(???, ???)
  DR =  # calculate deviance for the right banch

  return(DL + DR)
}

# Now we plot the deviance for every cutpoint in {0.5, 1.5, ..., 20.5}.
cutpts = seq(0.5, 20.5, by=1)
L = length(cutpts)
deviance = rep(NA, L)

for(i in 1:???){
  deviance[i] = calc.dev(???, ???, cutpts[???])
}
plot(cutpts, deviance)

# What cutpoint minimizes Deviance?
best_cutpoint_index = which.min(???)
cutpts[???]
min(deviance)
# CHECK: Minimum deviance should be approx 425.275
# Note: Any cutpoint between 10 and 15 achieves this minimum.

###------------------------------------------------------------------
# TASK 5: Function for the categorical predictor oBall.
###------------------------------------------------------------------
calc.dev.oBall = function(y, oBall){
  left = which(oBall == 'Yes')
  right = which(oBall == 'No')

  nL = table(y[left])
  nR = table(y[right])

  pL = c(1-mean(y[left]), mean(y[left]))
  pR = c(???, ???)

  value.for.oBall = -2 * sum(nL*log(pL) + nR*log(pR))
  return(value.for.oBall)
}

h = calc.dev.oBall(???, ???)
h
# CHECK: If coded correctly, oBall deviance should be approx 437.055

plot(cutpts, deviance)
abline(h=h)
text(mean(cutpts), h+0.5, "oBall")
text(cutpts[which.min(deviance)], min(deviance)+0.5, "d")

###------------------------------------------------------------------
# TASK 6: Repeat the process on the node created by the first split.
###------------------------------------------------------------------
#### LEFT:
index = which(d ??? 12.5)
ynew = y[index]
oBallnew = oBall[index]
dnew = d[index]

cutoffs = seq(0.5, 12.5, by=1)
L = length(cutoffs)
deviance = rep(NA, L)

for(i in 1:???){
  deviance[i] = calc.dev(???, ???, cutoffs[i])
}
plot(cutoffs, deviance, ylim=c(205,209))
# Continue evaluating oBall vs d...


## Building a Classification Tree from Scratch

tree.mod = tree(as.factor(y) ~ d + as.factor(oBall),
                control = tree.control(nobs=n, mindev=0.005),
                data=training)

###------------------------------------------------------------------
# TASK 1: Calculate the total Gini Index before any splitting.
# Gini = 1 - sum(p_k^2), where p_k is the proportion of classes
###------------------------------------------------------------------
p_total = table(y) / length(???)
gini_total = 1 - sum(???^2)
gini_total
# CHECK: If coded correctly, total Gini should be approx 0.4984

###------------------------------------------------------------------
# TASK 2: Find the Gini Index if we split on oBall.
# This must be a WEIGHTED sum based on how many observations go to each side.
###------------------------------------------------------------------
left = which(oBall == "Yes")
right = which(oBall == "???")

p_left = table(y[left]) / length(???)
gini_left = 1 - sum(???^2)

p_right = table(y[right]) / length(???)
gini_right = 1 - sum(???^2)

# Calculate the weighted Gini
gini_oBall = (length(left) * ??? + length(right) * ???) / length(y)
gini_oBall
# CHECK: If coded correctly, the oBall Gini should be approx 0.4898

###------------------------------------------------------------------
# TASK 3: Write a function to automate calculating the weighted Gini
# for any continuous cutpoint on distance `d`.
###------------------------------------------------------------------
calc.gini = function(y, d, cutpoint){

  left = which(d ??? cutpoint)
  right = which(d ??? cutpoint)

  get_gini = function(y_node) {
    if(length(y_node) == 0) return(0)
    p = table(y_node) / length(y_node)
    return(1 - sum(p^2))
  }

  g_left = get_gini(???)
  g_right = get_gini(???)

  total_gini = (length(left)*??? + length(right)*???) / length(y)
  return(total_gini)
}

###------------------------------------------------------------------
# TASK 4: Plot the Gini Index for every cutpoint in {0.5, 1.5, ..., 20.5}.
###------------------------------------------------------------------
cutpts = seq(0.5, 20.5, by=1)
L = length(cutpts)
gini_values = rep(NA, L)

for(i in 1:???){
  gini_values[i] = calc.gini(y, d, cutpts[???])
}
plot(cutpts, gini_values, ylab="Gini Index", xlab="Distance (d) Cutpoints")

best_cut_index = which.min(???)
cutpts[???]
min(gini_values)
# CHECK: Minimum Gini should be approx 0.4717
# Note: Any cutpoint between 10 and 15 achieves this minimum.

###------------------------------------------------------------------
# TASK 5: Compare the minimum continuous Gini to the categorical oBall Gini.
###------------------------------------------------------------------
calc.gini.oBall = function(y, oBall){
  left = which(oBall == 'Yes')
  right = which(oBall == 'No')

  get_gini = function(y_node) {
    if(length(y_node) == 0) return(0)
    p = table(y_node) / length(y_node)
    return(1 - sum(p^2))
  }

  return((length(left)*??? + length(right)*???) / length(y))
}

plot(cutpts, gini_values)
h = calc.gini.oBall(???, ???)
abline(h=h, col="red", lty=2)

###------------------------------------------------------------------
# TASK 6: Repeat the process on the newly created nodes.
###------------------------------------------------------------------
#### LEFT NODE (d < 12.5)
index = which(d ??? 12.5)
ynew = y[???]
oBallnew = oBall[???]
dnew = d[???]

cutoffs = seq(0.5, 12.5, by=1)
L = length(cutoffs)
gini_values = rep(NA, L)
for(i in 1:???){
  gini_values[i] = calc.gini(???, ???, ???[i])
}

plot(cutoffs, gini_values)
h = calc.gini.oBall(???, ???)
abline(h=h, col="red", lty=2)
