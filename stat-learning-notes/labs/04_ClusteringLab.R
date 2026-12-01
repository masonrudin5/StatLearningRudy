########################################
#### ***K*-means Clustering**      #####
########################################

#Create simulated data
set.seed(2) # why do we set a seed? This ensures that results are randomly assigned but the same
##*data set is made every time.
x=matrix(rnorm(50*2), ncol=2) # what distribution are observations being drawn from?
##*This is a normal distribution. This follows a bell curve. The n=100 mean is 0 sd is 1.
x[1:25,1]=x[1:25,1]+3 # what does "+3" do? This is adding 3 to the first 25 rows essentially moving a quarter of the data to the right 3
x[1:25,2]=x[1:25,2]-4 # what does"-4" This is subtracting 4 from the first 25 rows essentually movingn the same first quarter down 4.
km.out=kmeans(x,2,nstart=20) # what does the 2 mean? and why did we choose 2?
##* 2 is the number of clusters, we chose 2 randomly. In kmeans original cluster number is random
                             # what does the nstart argument do?
##* It tells how many random clustering/sets are created which in this case is 20


#What objects / values are returned (in the output)?
#Use help
##*Return the number of sets that are closest and have least sum of squares.

#Investigate output
km.out$cluster
plot(x, col=(km.out$cluster+1), main="K-Means Clustering Results with K=2",
     xlab="", ylab="", pch=20, cex=2)

#What do you notice about the cluster assignments?
#*They are even in weight and look to have the same amount of points. They are evenly shaped and
#*easy to point out their centroid.


#Use k=3 clusters
set.seed(4)
km.out=kmeans(x,3,nstart=20)
km.out
plot(x, col=(km.out$cluster+1), main="K-Means Clustering Results with K=3",
     xlab="", ylab="", pch=20, cex=2)

#What do you notice about the cluster assignments now?
##*It looks like the red cluster got much smaller and was replaced by the blue one. The green one
##*Stayed the same size.


#Compare the results of one initial assignment to many initial assignments.
km.out=kmeans(x,3,nstart=1)
km.out$tot.withinss
km.out=kmeans(x,3,nstart=20)
km.out$tot.withinss

#What does **tot.withinss** tell us?
##*Tells us the average euclidian distance to the centroid of the best clustering in that k means
##*ouput.

###############################################
###### **Hierarchical Clustering**   ##########
###############################################

##Use same data from K-means clustering
hc.complete=hclust(dist(x), method="complete")
hc.average=hclust(dist(x), method="average")
hc.single=hclust(dist(x), method="single")
help(hclust)

#What objects / values are returned (in the output)?
#Use help
##*The output is a clustering based on different distances farthest, average, closest.

#Plot dendrograms for different linkages
plot(hc.complete,main="Complete Linkage", xlab="", sub="", cex=.9)
plot(hc.average, main="Average Linkage", xlab="", sub="", cex=.9)
plot(hc.single, main="Single Linkage", xlab="", sub="", cex=.9)

#Use the cutree function to see the labels for each observation
#for the desired number of clusters we wish to obtain.
cutree(hc.complete, 2)
cutree(hc.average, 2)
cutree(hc.single, 2)

#How do these assignments compare to the actual groupings?
##*From the groupings in the graph their linkages are cut at the top and everything below
##*is put in a group.

#If we want more than two clusters, change the second argument


#As with other methods, scaling can effect the resulting dendrogram.
xsc=scale(x)
plot(hclust(dist(xsc), method="complete"),
     main="Hierarchical Clustering with Scaled Features")

#Dissimilarity measure also has a strong effect on the resulting dendrogram.
x=matrix(rnorm(30*3), ncol=3)
dd=as.dist(1-cor(t(x)))
plot(hclust(dd, method="complete"), xlab="", sub="",
     main="Complete Linkage with Correlation-Based Distance")
#What height would we cut for 5 clusters?
##*Anything above 0.5
#Add the cut line to the plot.
abline(h = 0.55, col = "red")



###############################################
######   Your turn using NCI60 data  ##########
###############################################

library(ISLR)
nci.labs=NCI60$labs
nci.data=NCI60$data

#scale the data
data_std=scale(nci.data)

#Perform hierarchical clustering using the complete, average,
#and single linkage with Euclidean distance as the dissimilarity measure.
#Provide a dendrogram for each linkage (be sure to add meaningful titles).
hc.complete=hclust(dist(data_std), method="complete")
hc.average=hclust(dist(data_std), method="average")
hc.single=hclust(dist(data_std), method="single")

plot(hc.complete,main="Complete Linkage", xlab="", sub="", cex=.9)
plot(hc.average, main="Average Linkage", xlab="", sub="", cex=.9)
plot(hc.single, main="Single Linkage", xlab="", sub="", cex=.9)

#What do you notice about the results obtained?
##* The complete linkage had the most clear clustering, the other two
##* did not look well clustered.

#Continue analysis using the complete linkage method.
#Create 4 clusters
completeCut_4 <- cutree(hc.complete, 4)

true_labels <- rownames(nci.data)
#Create a table to compare the clusters to the data labels (nci.labs)
comparison_table <- table(
  Cluster = completeCut_4,
  True_Label = true_labels
)

comparison_table
#What patterns do you see?
##*there is a lot in cluster 4 not a lot in cluster 2. The other clusters
##*are in the middle for density.

#Plot the cut line on the dendrogram that produces these four clusters
plot(hc.complete,main="Complete Linkage", xlab="", sub="", cex=.9)
abline(h = 140, col = "red")

#Compare hierarchical clustering to K-means clustering
#for the same number of clusters (4).
set.seed(2)
km_NCIdata = kmeans(nci.data,4,nstart=20)
plot(nci.data, col=(km_NCIdata$cluster), main="K-Means Clustering Results with K=4",
     xlab="", ylab="", pch=20, cex=2)

#save the cluster assignments

#create a table compare clusters from k-means and hierarchical clustering


##How do we read this "confusion" matrix?

#Combine clustering and principal component analysis
#Perform hierarchical clustering on the first few (three) principal component scores.
#This will take advantage of dimension reduction and clustering techniques.


#Plot the resulting dendrogram (be sure to add a meaningful title)

#Create table for the four clusters and data labels (nci.labs)


#Perform K-means clustering with four clusters
#on the first few principal component score vectors.


#Create table for the four clusters and data labels (nci.labs)


#Comment on similarities and differences in cluster assignments
#between hierarchical and k-means clustering for the first few
#principal components.
