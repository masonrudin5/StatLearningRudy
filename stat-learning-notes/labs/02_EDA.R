
#Pound signs indicate comments. These lines won't do anything if they are run in R.
#Try executing this line of code by highlighting it (or placing your cursor on it) and pressing *Ctrl+R*.

plot(cars)

##Let's explore the **Titanic** dataset. Import the Titanic dataset into R from the provided .csv file.

Titanic = read.csv(file.choose())
View(Titanic)

## Use the data dictionary (second tab of the .xlsx file) or simply use your good judgment to
## identify each variable as categorical or quantitative.

##**Answer:**
##*Categorical: Passenger ID, P Class, name, sex, ticket, cabin, embarked
##*Quantative is the rest

# Use the **ifelse** function to create a new variable **Titanic$Sex.num**
# that takes on the value 0 if a passenger is female and 1 if a passenger is male.

Titanic$Sex.num =
 ifelse(
    test = (Titanic$Sex == 'female'),
    yes = 0,
    no = 1
  )

#Note: you could also write/run this all in one line, but it's a little harder to read.

Titanic$Sex.num =  ifelse( test = (Titanic$Sex == 'female'), yes = 0, no = 1 )

#For categorical data, we often look at frequencies and visualize with bar plots or pie charts.

table(Titanic$Sex.num)
barplot(
  table(Titanic$Sex.num),
  main = "Titanic Passengers by Gender",
  xlab = "Gender (0=female, 1=male)",
  ylab = "Number of Passengers"
)

##What happens when you apply the functions **pie()** and **prop.table()** to "table(Titanic$Sex)"
##*Hint*: use the help or example functions if needed.

help(pie)
pie(table(Titanic$Sex.num), labels = names(table(Titanic$Sex.num)), edges = 200, radius = 0.8)

#We can also create what's called a contingency table to see the *joint distribution*
# of survived and female.

table(Titanic$Survived, Titanic$Sex)

#The variable listed first is represented by the rows and
# the variable listed second is represented by the columns.

#What is the marginal distribution of the variable **Survived**.

counts_table <- table(sex = Titanic$Sex, survived = Titanic$Survived )
marginal_survived_prop <- prop.table(margin.table(counts_table, margin = 2))
print(marginal_survived_prop)
#females more likely to survive and males more likely to die.


#Create a subset of the Titanic dataset called Titanic.FirstClass that contains only first class passengers.

Titanic.FirstClass =
  subset(
    x = Titanic,
    subset = (Titanic$Pclass == 1)
  )

##Create a table from the original dataset for how many passengers of each class were aboard the Titanic,
#and then check the dimensions of the new first class dataset and view the first six observations and last six observations
#to confirm that the previous code worked as intended.


View(Titanic.FirstClass)


# dim()  216x13
head(Titanic.FirstClass)
PassengerId Survived Pclass
2            2        1      1
4            4        1      1
7            7        0      1
12          12        1      1
24          24        1      1
28          28        0      1
Name    Sex Age SibSp Parch
2  Cumings, Mrs. John Bradley (Florence Briggs Thayer) female  38     1     0
4         Futrelle, Mrs. Jacques Heath (Lily May Peel) female  35     1     0
7                              McCarthy, Mr. Timothy J   male  54     0     0
12                            Bonnell, Miss. Elizabeth female  58     0     0
24                        Sloper, Mr. William Thompson   male  28     0     0
28                      Fortune, Mr. Charles Alexander   male  19     3     2
Ticket     Fare       Cabin Embarked Sex.num
2  PC 17599  71.2833         C85        C       0
4    113803  53.1000        C123        S       0
7     17463  51.8625         E46        S       1
12   113783  26.5500        C103        S       0
24   113788  35.5000          A6        S       1
28    19950 263.0000 C23 C25 C27        S       1
# tail()
tail(Titanic.FirstClass)

##**Answer**:
##*216x13 is the size of the first class data set and I could view both

# Quantitative data is often explored through the five number summary (min, 1st quartile, median, 3rd quartile, max),
# histograms, and boxplots. Let's use the **Age** variable to explore these functions.

fivenum(Titanic$Age)
summary(Titanic$Age) #another way to get the 5-number summary (also includes mean)
hist(  x = Titanic$Age,   main = "Passengers on the Titanic",   xlab = "Ages of Passengers")
boxplot(
  x = Titanic$Age,
  main = "Passengers on the Titanic",
  horizontal = TRUE,
  xlab = "Ages of Passengers"
)


##Create a subset of the Titanic dataset called Titanic.Children that only contains passengers under the age of 18.
##How many observations are in this subset.
Titanic.Children =
  subset(
    x = Titanic,
    subset = (Titanic$Age <= 17)
  )
View(Titanic.Children)

##113

