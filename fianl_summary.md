
1. Define and Print a Variable
- Assign the value 280 to a variable named x and then print its value.
```{r}
x < 280
print(x)
```

2. Create Vectors
- Create two vectors:
- population: The population (in thousands) of five counties in Central New York, in this order: Cayuga, Cortland, Madison, Onondaga, and Oswego with values 80, 49, 73, 467, 122.
- colleges: The corresponding number of colleges in each county with values 2, 2, 3, 9, 2.

```{r}
population <- c(80, 49, 73, 467, 122)
colleges <- c(2, 2, 3, 9, 2)
```

3. Find the Length of a Vector
- Determine the number of elements in the population vector using an appropriate function.

```{r}
length(population)
```
4. Calculate the Mean
- Calculate the average population from the population vector using a built-in function.
```{r}
mean(population)
```
5. Calculate the Sum
- Calculate the total number of colleges from the colleges vector using a built-in function.
```{r}
sum(colleges)
```
6. Calculate the Average Using Basic Arithmetic
- Using the sum and the length of the population vector, calculate the average population manually (i.e., use the formula: sum divided by length).
```{r}
sum(population) / length(population)
```

7. Find the Maximum Value
- Find the maximum number of colleges in any county from the colleges vector.
```{r}
max(colleges)
```
8. Find the Minimum Value and Range
- Retrieve the smallest population value from the population vector using an appropriate function and then display the range (minimum to maximum) of the population values.
```{r}
min(population)
range(min(population), max(population))
```
9. Vector Arithmetic: Adding a Constant
- Create a new vector called extraPop where each element is the corresponding element in population plus 50. Then calculate the average of extraPop.
```{r}
extraPop <- population + 50
mean(extraPop)
```
10. Subset a Vector by a Condition
- Create a new vector called bigCounties by extracting only those elements from the population vector that are greater than 120. Then, determine the number of elements in bigCounties.
```{r}
bigCounties <- population[population > 120]
length(bigCounties)
```

---
title: "week2_test"
output: html_document
date: "2025-06-01"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

1. Data Loading and Exploration
- Load the built-in dataset quakes into a new variable called myQuakes. Then, display both the summary statistics and the structure of the myQuakes dataset.
```{r}
myQuakes <- quakes
summary(myQuakes)
str(myQuakes)
```
2. Magnitude Analysis
- Using the myQuakes dataset, calculate the average earthquake magnitude. Also, determine and store the maximum magnitude in a variable called maxQuake and the minimum magnitude in a variable called minQuake.
```{r}
mean(myQuakes$mag)
maxQuake <- max(myQuakes$mag)
minQuake <- min(myQuakes$mag)
```
3. Row Extraction
- Write a command to print the third row of the myQuakes dataset.
```{r}
myQuakes[3, ]
```
4. Subsetting Rows
- Create a new data frame called strongQuakes that contains only the rows from myQuakes where the earthquake magnitude (mag) is greater than 4. Then, determine and print the number of rows in strongQuakes.
```{r}
stringQuakes <- myQuakes[myQuakes$mag > 4, ]
nrow(stringQuakes)
```

5. Sorting Data with Two Methods
- Sort the myQuakes dataset in ascending order by the magnitude (mag) using:
- (a) The arrange() function from dplyr (store the result in quakeSorted1).
- (b) The base R order() function (store the result in quakeSorted1_alt).

```{r}
library(tidyverse)
# (a)
quakeSorted1 <- arrange(myQuakes, mag)
# (b)
quakeSorted1_alt <- myQuakes[order(myQuakes$mag), ]

```
6. Finding Specific Observations
- For the myQuakes dataset, identify the earthquake that was recorded by the largest number of stations:
- Use which.max() on the stations column to obtain its row, and report its latitude (lat) and longitude (long).
- Also, do the same for the earthquake recorded by the fewest number of stations using which.min().
```{r}
maxStation <- myQuakes[which.max(myQuakes$stations), ]
maxStation$lat
maxStation$long

minStation <- myQuakes[which.min(myQuakes$station), ]
minStation$lat
minStation$long
```
7. Conditional Statement for Maximum Magnitude
- Write an if statement that checks whether maxQuake is greater than 7. The statement should output "yes" if it is, or "no" if it is not.
```{r}
if (maxQuake > 7) {
  "yes"
} else {
  "no"
}
```
8. Conditional Statement for Minimum Magnitude
- Write another if statement that checks whether minQuake is less than 3. Again, output "yes" if true, or "no" otherwise.
```{r}
if (minQuake < 3) {
  "yesr"
} else{
  "no"
}
```
9. Data Transformation with Pipes
- Using the built-in mtcars dataset, create a pipeline (using %>%) that filters the cars with mpg > 28 and then arranges the filtered cars in ascending order by horsepower (hp).
```{r}
mtcars %>%
  filter(mpg > 28) %>%
  arrange(hp)
```
10.  Grouping and Summarization
- Using the mtcars dataset, group the data by the number of cylinders (cyl) and then compute the average miles per gallon (mpg) for each group. Use the functions group_by() and summarize()
```{r}
mtcars %>%
  group_by(cyl) %>%
  summarize(average = mean(mpg))
```
11. Advanced Sorting with mtcars (Descending Order & Filtering)
- Using the built-in mtcars dataset, first filter the cars that have exactly 6 cylinders. Then sort this subset in descending order by horsepower (hp).
- Write two solutions: one using the dplyr function arrange() (with desc()) and one using base R with the order() function.
```{r}
mtcars %>%
  filter(cyl == 6) %>%
  arrange(desc(hp))

six_cyl_base <- mtcars[mtcars$cyl == 6, ]
six_cyl_sorted <- six_cyl_base[order(-six_cyl_base$hp), ]
six_cyl_sorted
```
12. Highest MPG Among High-Efficiency Cars
- From the mtcars dataset, identify the car (row) with the highest miles per gallon (mpg) among those with an mpg greater than 20. Use an appropriate combination of filtering and the which.max() function. Return both the car's name (rownames) and its mpg value.
```{r}

mpg20 <- mtcars[mtcars$mpg > 20, ]
mpg20_max <- mpg20[which.max(mpg20$mpg), ]

rownames(mpg20_max)
mpg20_max$mpg

```

13. Classifying Cars by MPG Levels
- Create a function that takes an mpg value from the mtcars dataset and returns "High" if mpg > 25, "Medium" if 20 <= mpg <= 25, and "Low" if mpg < 20.
- Then, apply this function to add a new column in mtcars called mpg_level and display the count of cars in each category.
```{r}

classify_mpgs <- function(mpg_value) {
  if (mpg_value >25) {
    return("High")
  } else if (mpg_value >= 20) {
    return("Medium")
  }
    else if (mpg_value <20) {
    return("Low")
  }
}

mpg_level <- sapply(mtcars$mpg, classify_mpgs)

```
14. Subset and Extract Specific Data
- In the mtcars dataset, filter the cars that have exactly 4 carburetors (carb == 4). From this subset, find the car with the maximum displacement (disp) and then extract the entire row (or car information) of that observation.

```{r}
mtcars_carb4 <- mtcars[mtcars$carb == 4, ]
mtcars_carb4[which.max(mtcars_carb4$disp), ]
```

15. Multi-Level Sorting with iris Using Base R
- Using the built-in iris dataset, sort the data first in ascending order by Sepal.Length and then in descending order by Petal.Length. Use the base R order() function to achieve this. Finally, display the first 5 rows of the sorted dataset.
```{r}
iris_sorted <- iris[order(iris$Sepal.Length, -iris$Petal.Length), ]
head(iris_sorted, 5)
```
16. Average MPG for High-Horsepower Cars
- In mtcars, calculate the 75th percentile of horsepower (hp). Then, filter out the cars with horsepower above that percentile and compute the average miles per gallon (mpg) for this group using dplyr. (Hint: use filter() and summarize())

```{r}
hp_75 <- quantile(mtcars$hp, 0.75)
avg_mpg_high_up <- mtcars %>%
  filter(hp > hp_75) %>%
  summarize(avg_mpg = mean(mpg))
```

17. Extracting Data for the Lightest Car
- Identify which car (using row names) in mtcars has the minimum weight (wt). Then, extract and display its horsepower (hp) and miles per gallon (mpg).
```{r}
lightestCar <- mtcars[which.min(mtcars$wt), ]
rownames(lightestCar)
lightestCar$hp
lightestCar$mpg
```

18. Deepest Earthquakes Analysis with quakes
- Using the quakes dataset, sort the data in descending order based on depth using dplyr’s arrange(). Then, extract the top 10 rows with the highest depths and calculate the average magnitude (mag) of these 10 deepest earthquakes.
```{r}
quakes_arrange <- arrange(quakes, desc(depth))
quakes_topten <- slice(quakes_arrange, 1:10)
mean(quakes_topten$mag)
```
19. Categorizing Earthquake Magnitudes
- Create a new column in the quakes dataset named mag_level that categorizes each earthquake’s magnitude into three levels:
- "Low" if mag < 4
- "Medium" if 4 <= mag < 6
- "High" if mag >= 6
- Then, count how many earthquakes fall into each category.
```{r}
aaa <- ifelse(quakes$mag < 4, "Low", ifelse(quakes$mag <6, "Medium", "High"))
table(aaa)
```
20. Pipes and New Performance Metric in mtcars
- Using the mtcars dataset and the pipe operator %>%, do the following in one workflow:
- Filter out cars with mpg < 20.
- Arrange the remaining cars in ascending order by horsepower (hp).
- Create a new column named performance defined as the ratio hp / wt.
- Display the top 5 rows with the highest performance scores.

```{r}
mtcars %>%
  filter(mpg >=20) %>%
  arrange(hp) %>%
  mutate(performance = hp / wt) %>%
  arrange(desc(performance)) %>%
  head(5)
```


---
title: "week3"
output: html_document
date: "2025-06-01"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

1. Loading CSV Data
- Load the dataset from "https://intro-datascience.s3.us-east-2.amazonaws.com/companies1.csv" into a variable named dfComps using read_csv().
- Display the first 6 rows of the dataset.

```{r}
library(readr)
dfComps <- read_csv("https://intro-datascience.s3.us-east-2.amazonaws.com/companies1.csv")
head(dfComps, 6)
```

2. Filtering Companies with a Homepage URL
- Filter out rows where homepage_url is missing (NA) or an empty string (""), and store the result in a new variable urlComps.
- Calculate and print how many companies do not have a homepage URL.

```{r}
urlComps <- dfComps[!is.na(dfComps$homepage_url) & dfComps$homepage_url != "", ]
nrow(dfComps) - nrow(urlComps)
```


3. Analyzing Numeric Variables
- Using the str() function, inspect the structure of urlComps to identify numeric variables.
- Compute and print:
- The average number of funding rounds (funding_rounds).
- The earliest founded year (founded_year), ignoring NA values.

```{r}
str(urlComps)
mean(urlComps$funding_rounds)
min(urlComps$founded_year, na.rm = TRUE)
```

4. String Transformation - Removing Parts of a URL
- Modify the permalink column in urlComps by removing the prefix "/organization/".
- Use str_replace() from the stringr package to achieve this transformation.

```{r}
library(stringr)
urlComps$permalink <- str_replace(urlComps$permalink, "/organization/", "")
```

5. Converting a Numeric Column Properly
- The column funding_total_usd contains funding amounts stored as strings.
- Convert it into numeric format by removing white spaces using stri_replace_all_charclass(), then apply as.numeric().
- Calculate the mean funding total after conversion.

```{r}
library(stringi)
urlComps$funding_new <- stri_replace_all_charclass(urlComps$funding_total_usd, "\\p{WHITE_SPACE}", "")
urlComps$funding_new <- as.numeric(urlComps$funding_new)
mean(urlComps$funding_new, na.rm=TRUE)
```
6. Sampling Data for Analysis
- Select 3 random values from the unique entries in the funding_rounds column and calculate their average.
- Write this as a one-liner using sample() and mean().

```{r}
mean(sample(urlComps$funding_rounds, 3))
```

7. Repeating Sampling for Stability
- Perform sampling 20 times, each time selecting 3 values from funding_rounds, and store the results in values.
- Create a histogram of values using hist().

```{r}

values <- replicate(20, mean(sample(urlComps$funding_rounds, 3)))
hist(values)
```

8. Increasing Sample Size & Observing Results
- Repeat the previous sampling operation 1000 times instead of 20 and generate a histogram.
- Then, perform the same operation with a sample size of 22, plot the histogram, and compare.

```{r}
sample_new1 <- replicate(1000, mean(sample(urlComps$funding_rounds, 3)))
hist(sample_new1)

sample_new2 <- replicate(1000, mean(sample(urlComps$funding_rounds, 22)))
hist(sample_new2)
```

9. Combining Multiple Sampling Steps
- Write a function named sample_mean_funding(n, reps) that takes two arguments:
- n: Number of values to sample per iteration.
- reps: Number of repetitions.
- The function should return the mean of repeated samples of funding_rounds.
- Test it by computing sample_mean_funding(3, 100).

```{r}
sample_mean_funding <- function(n, reps){
  replicate(reps, mean(sample(urlComps$funding_rounds, n)))
}
sample_mean_funding(3, 100)
```
1.  Conditional Filtering and Creating a New Column
- Using urlComps, create a new column named has_funding that contains "Funded" if funding_total_usd is greater than 10 million, and "Not Funded" otherwise.
- Count how many companies fall into each category.

```{r}

urlComps$funding_total_usd <- stri_replace_all_charclass(urlComps$funding_total_usd, "\\p{WHITE_SPACE}", "")
urlComps$funding_total_usd <- as.numeric(urlComps$funding_total_usd)

urlComps %>%
  mutate(has_funding = if_else(funding_total_usd > 10000000, "Funded", "Not Funded")) %>%
  filter(has_funding == "Funded") %>%
  summarize(n = n())
```

4. Finding the Top Funded Companies
- Identify the top 10 companies based on their total funding (funding_total_usd).
- Display only their name and funding_total_usd columns.
```{r}
arrange(urlComps, desc(funding_total_usd))[1:10, c("name", "funding_total_usd")]
```
5. Analyzing the Relationship Between Funding and Founding Year
- Use a scatter plot (ggplot2) to visualize the relationship between founded_year and funding_total_usd.
- Add a linear regression line (geom_smooth(method = "lm")) to observe trends.

```{r}
library(ggplot2)
ggplot(urlComps, aes(x = founded_year, y=funding_total_usd)) +
  geom_point() +
  geom_smooth(method ="lm", color = "red") + 
  labs(title = "Funding vs Founding Year", x = "Founded Year", y = "Total Funding ($)")
```

6. Creating a Sampling Function for Funding Analysis
- Write a function sample_funding(n, reps) that:
- Selects n random values from the funding_total_usd column.
- Repeats the sampling reps times.
- Returns the mean of the sampled values.

```{r}
sample_funding <- function(n, reps){
  replicate(reps, mean(sample(urlComps$funding_total_usd, n, replace = TRUE), na.rm =TRUE))
}
sample_funding(3, 100)
```


---
title: "week4"
output: html_document
date: "2025-06-01"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

1. Exploring Data Structure
- Use glimpse() and View() to explore the mtcars dataset.
- Check the number of rows and columns using dim().

```{r}
glimpse(mtcars)
view(mtcars)
dim(mtcars)
```

2. Renaming Columns for Better Readability
- Rename "mpg" to "Miles_per_Gallon" and "hp" to "Horsepower" using rename().

```{r}
mtcars <- rename(mtcars, Miles_per_Gallon = mpg)
mtcars <- rename(mtcars, Horsepower = hp)

mtcars <- mtcars %>%
  rename(Miles_per_Gallon = mpg, Horsepower = hp)
```

3. Filtering High-Performance Cars
- Select cars with Horsepower greater than 150 and Miles_per_Gallon greater than 20, storing them in fast_efficient_cars.
```{r}
library(tidyverse)

fast_efficient_cars <- mtcars %>%
  filter(Horsepower > 150, Miles_per_Gallon >20)

```

4. Creating a New Column Based on Weight
- Add a new column "Car_Category" that classifies cars as "Light" if wt < 3 and "Heavy" otherwise.

```{r}
mtcars$Car_Category <- if_else(mtcars$wt < 3, "Light", "Heavy")
```
5.  Summarizing Horsepower by Cylinders
- Compute the average horsepower (hp) for each cylinder group (cyl) using group_by() and summarise().

```{r}
mtcars %>%
  group_by(cyl) %>%
  summarise(avg_hp = mean(Horsepower))
```

6. Sorting Cars by Performance
- Arrange cars by Miles_per_Gallon in descending order.
- Then, sort by Horsepower in ascending order.

```{r}
mtcars %>%
  arrange(desc(Miles_per_Gallon), Horsepower)
```

7. Filtering Cars Based on Transmission Type
- Select only cars with automatic (am == 0) transmission and store them in auto_cars.
- Count how many cars have automatic transmission.

```{r}
colnames(mtcars)
auto_cars <- mtcars %>%
  filter(am == 0)
nrow(auto_cars)
```

8. Visualizing Weight vs Horsepower
- Use ggplot2 to plot wt on the x-axis and hp on the y-axis with geom_point().
- Color the points based on the number of cylinders (cyl).

```{r}
library(ggplot2)
ggplot(mtcars, aes(x = wt, y = Miles_per_Gallon)) +
  geom_point(color = mtcars$cyl) +
  labs(title = "Weight vs Horsepower", x = "Weight (wt)", y = "Miles per Gallon")
  theme_minimal()

```

9. Categorizing MPG into Levels
- Create a new column "MPG_Level":
- "Low" if mpg < 20,
- "Medium" if 20 ≤ mpg < 30,
- "High" if mpg ≥ 30.
- Count how many cars fall into each category.

```{r}
library(dplyr)

mtcars <- mtcars %>%
  mutate(MPG_Level = if_else(mpg < 20, "Low", 
                             if_else(mpg < 30, "Medium", "High")))

table(mtcars$MPG_Level)
```
10. Histogram of Miles per Gallon
- Create a histogram of "mpg" using ggplot2.
- Adjust bin sizes for better readability.

```{r}
hist(mtcars$Miles_per_Gallon,
     main = "Miles Per Gallon Distribution",
     xlab = "MPG",
     col = "lightblue",
     border = "black",
     breaks = 10) # 데이터를 10개의 구간으로 나눈다
```
---
title: "week5"
output: html_document
date: "2025-06-01"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

1. Import Data and Verify Yearly Records
- Use the read_csv() function from the readr package to load the CSV file from this URL:
https://intro-datascience.s3.us-east-2.amazonaws.com/who.csv
- Save the result in a data frame called tb.
- Then, using group_by() and summarise(), count the number of records per year to confirm that data exists for every year.

```{r}
library(readr)

tb <- read_csv("https://intro-datascience.s3.us-east-2.amazonaws.com/who.csv")
tb %>%
  group_by(year) %>%
  summarise(n = n())

```

2. Filter Out Missing Country Codes and Select Canadian Data
- Remove rows from tb where the column iso2 is NA.
- Next, filter tb so that only records with iso2 equal to "CA" (Canada) remain, and store this result in a new data frame called tbCan.

```{r}
tb <- tb[-is.na(tb$iso2), ]
tbCan <- tb[tb$iso2 == "CA", ]
```

3. Interpolate Missing Values
- Using the imputeTS package, perform interpolation on the following columns in tbCan to handle missing values:
- new_sp_m04
- new_sp_m014
- new_sp_f014
- new_sp_m65
- new_sp_f65
- Update each of these columns in tbCan with the interpolated values.

```{r}
library(imputeTS)
tbCan$new_sp_m04 <- na_interpolation(tbCan$new_sp_m04)
tbCan$new_sp_m014 <- na_interpolation(tbCan$new_sp_m014)
tbCan$new_sp_f014 <- na_interpolation(tbCan$new_sp_f014)
tbCan$new_sp_m65 <- na_interpolation(tbCan$new_sp_m65)
tbCan$new_sp_f65 <- na_interpolation(tbCan$new_sp_f65)
```

4. Create a Histogram for New Smear-Positive TB Cases in Males (0-14)
- With ggplot2, create a histogram for the new_sp_m014 column in tbCan.
- Set the number of bins to 20 using the appropriate option.
- Add a title with ggtitle(), an x-axis label using xlab(), and a y-axis label with ylab().

```{r}
library(ggplot2)
ggplot(tbCan, aes(x=new_sp_m014)) + 
  geom_histogram(bins = 20) + 
  ggtitle("New Smear-Positive TB Cases in Males (0-14)") +
  xlab("new_sp_m014") +
  ylab("Frequency")
```

5. Plot a Time Series Line Plot for Males Aged 0-14
- Using ggplot2, create a line plot with geom_line() that shows changes in new_sp_m014 over the years.
- Map year to the x-axis and new_sp_m014 to the y-axis.
```{r}
ggplot(tbCan, aes(x = year, y= new_sp_m014)) +
  geom_line()
```
6. Plot Time Series for Other Age Groups with Custom Colors
- Create separate line plots using geom_line() for:
- new_sp_f014 with the line colored green.
- new_sp_m65 with the line colored red.
- new_sp_f65 with the line colored blue.
- You can either create these as individual plots or combine them if you’re comfortable layering multiple geometries.

```{r}

ggplot(tbCan, aes(x = year, y = new_sp_f014)) + 
  geom_line(color = "green") +
  ggtitle("new_sp_f014") +
  xlab("Year") +
  ylab("new_sp_f014")

ggplot(tbCan, aes(x=year, y=new_sp_m65)) +
  geom_line(color = "red") +
  ggtitle("new_sp_m65") +
  xlab("Year") +
  ylab("new_sp_m65")

ggplot(tbCan, aes(x=year, y=new_sp_f65)) +
  geom_line(color="blue") +
  ggtitle("new_sp_f65") +
  xlab("Year") +
  ylab("new_sp_f65")

ggplot(tbCan, aes(x=year)) +
  geom_line(aes(y = new_sp_f014, color = "green")) +
  geom_line(aes(y = new_sp_m65, color = "red")) +
  geom_line(aes(y = new_sp_f65, color = "blue")) +
  labs(
    title = "New Smear-Positive TB Cases Over Years",
    x = "Year",
    y = "Number of Cases",
    color = "Group")
```
7. Create a Combined Variable for TB Cases in the 0-14 Age Group
- In tbCan, create a new column named new_sp_combined014 that represents the total number of smear-positive TB cases for 0-14 years by adding the values from new_sp_m014 and new_sp_f014.
```{r}
tbCan$new_sp_combined014 <- tbCan$new_sp_m014 + tbCan$new_sp_f014
```
8. Create a Combined Variable for TB Cases in the 65+ Age Group
- Likewise, create another new column named new_sp_combined65 that combines the values of new_sp_m65 and new_sp_f65.

```{r}
tbCan$new_sp_combined65 <- tbCan$new_sp_m65 + tbCan$new_sp_f65
```
9. Generate a Scatter Plot Using Combined Variables
- Produce a scatter plot using ggplot2 where:
- The x-axis is new_sp_combined014 and the y-axis is new_sp_combined65.
- Map the variable year to both the color and size aesthetics.
- Use geom_point() to display the points.

```{r}
ggplot(tbCan, aes(x = new_sp_combined014, y = new_sp_combined65, color = year, size = year)) +
  geom_point()
```
10. Explain the Key Components of ggplot2
- In your own words, describe the three main components of ggplot2 (following the Grammar of Graphics) and provide an example (or pseudo-code) for each of the following aspects:
- Data: What data you supply to ggplot.
- Aesthetics: How you map variables to visual properties like x, y, color, size, or shape.
- Geometry: What type of geometric object (e.g., point, line, histogram, boxplot) you use to represent the data.

```{r}

```


---
title: "week6"
output: html_document
date: "2025-06-02"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

1. Geographic Coordinate Systems
- Explain the difference between latitude and longitude. How do they affect geographic mapping?

-> logitude는 지도상에서 x 좌표를 의미하고, latitude는 지도상에서 y좌표를 의미한다.
-> Longitude means the x axis and latitude represents the y axis in the map

While longitude often aligns with the x-axis and latitude with the y-axis in a Cartesian coordinate system, it's important to note their geographic definitions:
- Latitude: Measures distance north or south of the equator (ranges from -90° to +90°).
- Longitude: Measures distance east or west from the prime meridian (ranges from -180° to +180°).
In a small-scale map (like a simple coordinate grid), longitude can resemble the x-axis and latitude the y-axis. However, at large scales (such as global mapping), the Earth's curvature introduces distortions, so latitude and longitude function differently than a pure Cartesian system.


2. Map Projections
- Why do map projections cause distortions? Describe one commonly used projection and its advantages and disadvantages.

Map projections cause distortions because they attempt to represent the curved, three-dimensional surface of the Earth on a flat, two-dimensional plane. Since the Earth is a sphere, flattening it into a map inevitably leads to distortions in shape, area, distance, or direction.

Example: Mercator Projection
✔ Advantages:
- Preserves direction and shape, making it useful for navigation.
- Straight lines on the map correspond to constant compass bearings.
✔ Disadvantages:
- Size distortion—areas near the poles (e.g., Greenland and Antarctica) appear much larger than they actually are.
- Less accurate for displaying global area comparisons (e.g., Africa appears smaller than it should).

3. Spatial Data Types
- Identify the four major types of spatial data (Point, Line, Polygon, Raster). Provide an example for each type.

  1) Point – Represents individual locations using x, y coordinates.
  - Example: Locations of ATMs or cities on a map.
  
  2) Line – Represents an ordered collection of points that form a path or connection.
  - Example: Roads, rivers, or subway routes.
  
  3) Polygon – Defines enclosed areas made up of connected lines.
  - Example: Country borders or regions on a map.
  
  4) Raster – A grid of data points organized in a rectangular lattice (usually images).
  - Example: Satellite imagery or temperature maps.

4. Vector vs. Raster Graphics
- What are the key differences between vector and raster graphics? In what situations would you use each type?

  Vector graphics and raster graphics are two major ways of representing spatial data, and they each serve different purposes. Here's a breakdown:
  
  1) Vector Graphics
  ✔ How it works: Uses points, lines, and polygons to represent spatial features.
  ✔ Storage format: Commonly found in shapefile (.shp) maps.
  ✔ Best for: Boundaries (e.g., country borders, city outlines, roads).
  ✔ Example: A map of state boundaries where each state is a polygon.
  
  2) Raster Graphics
  ✔ How it works: Represents spatial data as a grid of pixels (like an image).
  ✔ Storage format: Used in tile maps (like satellite imagery).
  ✔ Best for: Continuous data (e.g., elevation maps, weather heatmaps).
  ✔ Example: A temperature map displaying heat variations over an area.
  
  📌 Key difference:
  Vector graphics are scalable and precise, great for outlines and geographic boundaries, while raster graphics are better for detailed images, like satellite views or climate maps.

5. Essential Mapping Data Fields
- What are the three minimum fields required to create a data-based map? Why are they necessary?

- X location (Longitude) → Specifies the horizontal position.
- Y location (Latitude) → Specifies the vertical position.
- An attribute → Represents additional information mapped visually (e.g., population, income, elevation).

✔ Why are these required?
- Longitude and latitude define the spatial position of each data point.
- The attribute field provides context for visualization, allowing us to differentiate between locations based on meaningful data.
If a point itself conveys information (like an ATM location), only longitude and latitude are needed.

6. Using ggplot2 to Plot Maps
- In R, what function allows you to retrieve polygon data for mapping U.S. states? Provide an example of how to plot these polygons using ggplot2.

✔ map_data("state") → Retrieves the spatial boundary data for all U.S. states.
✔ aes(x = long, y = lat, group = group) → Specifies longitude (long) and latitude (lat) for mapping, while group ensures state boundaries are correctly connected.
✔ geom_polygon(color = "black", fill = "white") → Draws state polygons with black borders and a white fill.
✔ coord_map() → Adjusts aspect ratio for a more accurate geographic projection.
✔ labs(title = "US State Boundaries") → Adds a title to the map.

```{r}
library(ggplot2)
library(maps)
# Retrieve polygon data for U.S. states
state_geomDF <- map_data("state")

# Plot the state boundaries
ggplot(state_geomDF, aes(x=long, y=lat, group=group)) +
  geom_polygon(color = "black", fill = "white") +
  coord_map() +
  labs(title = "US State Boundaries")
```

7. Coordinate Mapping in ggplot2
- How does the function coord_map() improve geographic accuracy when plotting maps in ggplot2? What issue does it solve?

The coord_map() function in ggplot2 improves geographic accuracy by adjusting the aspect ratio of longitude and latitude coordinates to reflect their true proportions on a flat map.

1) Distortion in aspect ratio:
In default ggplot2 plots, latitude and longitude are treated like Cartesian coordinates, leading to stretched or squished maps because longitude values vary in actual distance depending on latitude.

2) Preserving geographic proportions:
coord_map() applies a projection that ensures the correct scaling of longitude and latitude values, making geographic maps appear more natural.
```{r}
library(ggplot2)
library(maps)

# Load U.S state map data
state_geomDF <- map_data("state")

# Without 'coord_map()' (Distorted Aspect Ratio)
ggplot(state_geomDF, aes(x=long, y=lat, group=group)) +
  geom_polygon(color="black", fill="white")

# With 'coord_map()' (Corrected Aspect Ratio)
ggplot(state_geomDF, aes(x=long, y=lat, group=group)) +
  geom_polygon(color="black", fill = "white") +
  coord_map()
```
8. Spatial and Attribute Data Merge
- Why is it important to merge spatial geometry data with attribute information when creating maps? Provide an example.

Merging spatial geometry data with attribute information is crucial because it allows maps to convey meaningful insights rather than just displaying locations.
Without attributes, maps would simply show shapes, but merging additional data help visualize pattern, trends, and relationships within spatial areas.

Why is merging spatial and attribute data important?
1) Contextual Information
: A geographic shape (polygon) itself doesn't provide useful data. By linking attributes, such as population or income levels, the map becomes informative.
2) Data-Driven Decision Making
: Helps policymakers and researchers analyze spatial trends, such as which regions have higher unemplyment or better healthcare access.
3) Advanced Visualization
: Enables choropleth maps, which use color shading to display variations in an attribute(e.g., population density)

```{r}
# Load US state boundaries
state_geomDF <- map_data("state")

# Load attribute data (state population)
usData <- data.frame(stateName =state.name, population = state.x77[, "Population"])

# Convert state names to lowercase for merging
usData$stateName <- tolower(usData$stateName)

# Merge spatial and attribute data
usDataWithGeom <- merge(usData, state_geomDF, by.x="stateName", by.y="region")

# Plot map with population shading
ggplot(usDataWithGeom, aes(x=long, y=lat, group=group, fill=population)) +
  geom_polygon(color="black") +
  coord_map() +
  labs(title = "U.S. State Population Map", fill = "Population")
```
9. Raster-Based Mapping (ggmap Package)
- How does ggmap differ from ggplot2 when visualizing geographic data? What types of maps does ggmap specialize in?

The ggmap package differs from ggplot2 because it specializes in raster-based mapping, whereas ggplot2 is primarily used for vector-based maps.

1) ggmap (Raster-Based Mapping)
 - Retrieves and overlays real-world map images (tiles) from sources like Google maps.
 - Best suited for satellite maps, terrain views, street maps, and high-resolution geographic backgrounds
2) ggplot2 (Vector-Based Mapping)
 - Uses polygon, point, and line geometries to visualize regions, boundaries, or abstract spatial data.
 - Best for statistical mapping where precise shapes are needed

```{r}

library(ggmap)
# Define bounding box for the map
bb <- c(left = -125, bottom = 25, right = -66, top = 50)

# Retrieve map titles
map <- get_stamenmap(bbox = bb, zoom = 5)

# Display the raster-based map
ggmpa(map)
```
10. Adding Layers to a Map
- Describe how you can overlay points and polygons onto a map in ggplot2. What aesthetic mappings might be useful for visualizing population data?

```{r}
library(ggplot2)
library(maps)

# Load U.S. state boundary data
state_geomDF <- map_data("state")

# Example attribute data (state population centers)
usData <- data.frame(stateName = state.name, centerX = state.center$x, centerY = state.center$y, population = state.x77[, "Population"])
usData$stateName <- tolower(usData$stateName)

# Merge spatial and attribute data
usDataWithGeom <- merge(usData, state_geomDF, by.x = "stateName", by.y = "region")

# Base map (state polygons)
ggplot(usDataWithGeom, aes(x = long, y = lat, group = group)) +
  geom_polygon(color = "black", fill = "white") +  # State boundaries
  geom_point(aes(x = centerX, y = centerY, color = population, size = population)) +  # Overlay population centers
  coord_map() +
  labs(title = "U.S. Population Centers Map", color = "Population", size = "Population")
```

---
title: "week7"
output: html_document
date: "2025-06-01"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

1. Inspecting the Air Quality Data
Write an R script that does the following:
- Copies the built-in airquality dataset to a new variable called air.
- Prints a summary of the dataset.
- Calculates and prints the number of missing values in each column using colSums(is.na(air)).
```{r}
library(tidyverse)
air <- airquality
summary(air)
colSums(is.na(air))
```
2. Imputing Missing Values
Using the imputeTS package:
- Replace missing values in the air dataset with interpolated values (use na_interpolation()).
- Verify that all missing values are removed by printing the column sums of missing values again.
```{r}
library(imputeTS)
air <- na_interpolation(air)
colSums(is.na(air))
```
3. Scatter Plot: Ozone vs. Solar Radiation
Create a scatter plot with ggplot2 to illustrate the relationship between Solar.R (x-axis) and Ozone (y-axis).
- Add a linear regression line using geom_smooth(method = "lm").
- Add appropriate title and axis labels.
```{r}
library(ggplot2)
ggplot(air, aes(x=Solar.R, y = Ozone)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(
    title = "Scatter Plot: Ozone vs. Solar Radiation",
    x = "Solar",
    y = "Ozone")
  
```
4. Scatter Plots: Ozone vs. Wind and Ozone vs. Temp
Build two additional ggplot2 scatter plots:
- One for Wind (x-axis) vs. Ozone (y-axis) with a regression line.
- One for Temp (x-axis) vs. Ozone (y-axis) with a regression line.
- Include titles that indicate the nature of the relationships you’re visualizing.

```{r}
library(dplyr)
p1 <- ggplot(air, aes(x=Wind, y=Ozone)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(
    title = "Wind (x-axis) vs. Ozone (y-axis)",
    x = "Wind",
    y = "Ozone"
  )
p2 <- ggplot(air, aes(x=Temp, y=Ozone)) +
  geom_point() +
  geom_smooth(method="lm") +
  labs(
    title = "Temp (x-axis) vs. Ozone (y-axis)",
    x = "Temp",
    y = "Ozone"
  )

grid.arrange(p1, p2, ncol=2)

```
5. Simple Linear Regression (Ozone ~ Wind)
Perform a simple linear regression analysis where Ozone is the response and Wind is the predictor:
- Fit the model using lm().
- Print the summary of the model.
- Identify and explain (in comments) the estimated regression coefficient for Wind and its significance based on the p-value.
```{r}
lm_wind <- lm(Ozone ~ Wind, data = air)
summary(lm_wind)
```
6. Multiple Linear Regression (Ozone ~ Solar.R + Wind + Temp)
Fit a multiple regression model where Ozone is predicted by Solar.R, Wind, and Temp:
- Use lm() to create the model.
- Output the summary.
- In code comments, note which predictor(s) appear to be most statistically significant based on the p-values and what the adjusted R-squared suggests about model performance.
```{r}
lm_multi <- lm(Ozone ~ Solar.R + Wind + Temp, data = air)
summary(lm_multi)
# 다중회귀 모델이, Ozone의 변동을 약 42% 설명 할 수 있다.
```
7. Predicting Ozone Values
Using the multiple regression model from problem 6, predict the Ozone level for a new observation where:
- Solar.R = 290, Wind = 13, and Temp = 61.
- Create a new data frame with these input values.
- Use the predict() function to output the predicted Ozone value.
```{r}
new_observation <- data.frame(Solar.R = 290, Wind = 13, Temp = 61)
predicted_ozone <- predict(lm_multi, new_observation)
```
8. Multiple Regression with a Different Target Variable
Fit another multiple linear regression model to predict Temp using Solar.R, Wind, and Ozone:
- Fit the model using lm().
- Display the model summary.
- Compare (in comments) the adjusted R-squared value of this model with that from the model predicting Ozone in problem 6. Explain what this indicates about the relative difficulty of predicting these variables.

```{r}
lm_multi2 <- lm(Temp ~ Solar.R + Wind + Ozone, data = air)
summary(lm_multi2)
```

9. Residual Analysis
For the multiple regression model from problem 6:
- Create a residual diagnostic plot (residuals vs. fitted values) using either base R plotting functions or ggplot2.
- In comments, briefly explain what the residual plot indicates regarding the model’s fit and any potential issues (e.g., heteroscedasticity or non-linearity).
```{r}
residuals_df <- data.frame(Fitted = fitted(lm_multi), 
                           Residuals = resid(lm_multi))
ggplot(residuals_df, aes(x = Fitted, y = Residuals)) +
  geom_point(color = "blue") +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed")+
  labs(title = "Residuals vs Fitted",
       x = "Fitted", 
       y = "Residuals") +
  theme_minimal()
```
10. Confidence Intervals for Simple Regression Coefficients
For the simple linear regression model (Ozone ~ Wind) built in problem 5:
- Calculate the 95% confidence intervals for the model's coefficients using the confint() function.
- In comments, explain what these confidence intervals tell you about the effect of Wind on Ozone.

📌 Key Insights:
- Intercept (83.5 to 110.3) → When Wind is zero, the estimated Ozone level falls within this range.
- Wind Effect (-5.9 to -3.2) → Since the entire confidence interval is negative, we can confidently say that Wind has a negative impact on Ozone levels.
- What this means: For every 1-unit increase in Wind, Ozone concentration decreases by somewhere between 3.2 to 5.9 units.

```{r}
confint(lm_wind, level = 0.95)
```

---
title: "week7"
output: html_document
date: "2025-06-01"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

1. OSEMN Model in Machine Learning
- Question:
Describe the OSEMN model in machine learning. What does each step (Obtain, Scrub, Explore, Model, Interpret) entail, and why is it important in building effective predictive models?

The machine learning Process follows the OSEMN model
- Obtain: Collect data (reading files, querying databases, extracting API data)
- Scrub: Clean and preprocess data (handling missing values, filter, transform)
- Explore: Analyze patterns and trends (visualization, outlier detection)
- Model: Build predictive models (supervised leaning: classification & regression,
unsupervised leaning: clustering)
- Interpret: Evaluate and explain results (performance assessment, actionable
insights)

2. Supervised vs. Unsupervised Learning
- Question:
Differentiate between supervised and unsupervised learning. Provide two examples of tasks for each learning type (e.g., classification, regression for supervised; clustering for unsupervised).

Supervised Learning:
- Definition:
Supervised learning uses labeled data—that is, data where each input comes with a corresponding known output. The model learns the mapping from inputs to outputs during training and is then used to predict outcomes for new, unseen data.
- Examples:
- Classification: Predicting discrete categories.
- Example: Determining if an email is spam or not.
- Regression: Predicting continuous numerical values.
- Example: Forecasting house prices based on features like size, location, and number of rooms.
Unsupervised Learning:
- Definition:
Unsupervised learning works with unlabeled data. The model attempts to identify the underlying patterns, structures, or groupings in the dataset without prior knowledge of the outcomes.
- Examples:
- Clustering: Grouping similar data points together.
- Example: Segmenting customers into distinct groups based on purchasing behavior.
- Dimensionality Reduction: Reducing the number of variables while retaining important information.
- Example: Using Principal Component Analysis (PCA) to simplify a dataset for visualization.
In summary, supervised learning relies on known outcomes to train models (making tasks like classification and regression possible), while unsupervised learning finds patterns or groupings in data that do not have predefined labels.

1. Understanding Supervised vs. Unsupervised Learning
- Question:
Load the iris dataset and split it into features (Sepal.Length, Sepal.Width, Petal.Length, Petal.Width) and labels (Species).
- What type of machine learning problem does this dataset represent?
- How would you use this dataset for both classification (supervised) and clustering (unsupervised)?

```{r}
iris_features <- iris[, c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")]
iris_labels <- iris[, "Species"]
glimpse(iris_features)
glimpse(iris_labels)
str(iris_features)
str(iris_labels)

#There is label data. So it is classification (supervised) dataset.
```

2. Decision Tree Classification Using rpart
- Question:
Train a decision tree to classify flower species (Species) based on petal and sepal measurements using the iris dataset.
- Use the rpart() function to build the classification model.
- Use rpart.plot::prp() to visualize the tree.
- Interpret the tree structure—what factors seem most important?
```{r}
library(rpart)
library(rpart.plot)
model_tree <- rpart(Species ~ Sepal.Length + Sepal.Width + Petal.Length + Petal.Width, data = iris)
prp(model_tree, faclen = 0, cex = 0.8, extra = 1)


```
3. Multiple Linear Regression Using mtcars
- Question:
Fit a multiple linear regression model predicting a car’s miles per gallon (mpg) based on its horsepower (hp), weight (wt), and number of cylinders (cyl).
- Use the lm() function to train the model.
- Extract and interpret the regression coefficients.
- Calculate and interpret the Adjusted R-squared value—how well does this model explain mpg variation?

```{r}
lm_multi <- lm(mpg ~ hp+wt+cyl, data = mtcars)
summary(lm_multi)

# This model explains 82.63% of the variability in mpg based on hp, wt, and cyl.
# Since the value is high, it suggests the model fits the data well and these predictors are strong indicators of fuel efficiency.
```

4. Predicting MPG Using the Regression Model
- Question:
Using the regression model from problem #3, predict the MPG for a car with the following specifications:
- hp = 150, wt = 3.0, cyl = 6
- Use the predict() function in R.
- Interpret the predicted result—does this seem reasonable?

```{r}
new_data = data.frame(hp = 150,
                      wt = 3.0,
                      cyl = 6)

mpg_predicted <- predict(lm_multi, new_data)

mtcars %>%
  filter(hp >=140, hp <= 150, wt >=3, cyl >= 5)
```

5. Variable Importance in Decision Trees (Using mtcars)
- Question:
Train a decision tree to classify cars as automatic (am = 0) or manual (am = 1) based on horsepower (hp), weight (wt), and cylinders (cyl).
- Use rpart() and train() from the caret package.
- Extract variable importance using varImp().
- Based on importance scores, which factors seem to most influence car transmission type?

```{r}
library(rpart)
library(caret)

mtcars$am <- as.factor(mtcars$am)

cartTree <- train(am ~ hp + wt + cyl, data = mtcars, method = "rpart")
importance <- varImp(cartTree)
print(importance)
```


6. Clustering (Unsupervised Learning) with iris
- Question:
Perform K-Means clustering on the iris dataset using kmeans().
- Use only numerical columns (Sepal.Length, Sepal.Width, Petal.Length, Petal.Width).
- Set k = 3 (since there are three species).
- Compare the clusters to actual species labels—how well does k-means clustering group the flowers?

```{r}
data(iris)
iris_numeric <- iris[, c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")]

set.seed(123)
kmeans_result <- kmeans(iris_numeric, centers = 3, nstart = 25)
kmeans_result$cluster
table(kmeans_result$cluster, iris$Species)
```


7. Support Vector Machine Classification Using iris
- Question:
Train an SVM classifier (svmRadial) using train() from the caret package to classify Species.
- Preprocess the data by centering and scaling.
- Partition the data into training and test sets.
- Evaluate the model with a confusion matrix—how accurately does SVM predict species?
```{r}
library(caret)
library(rpart.plot)
train_index <- createDataPartition(y=iris$Species, p = 0.80, list = FALSE)
trainList <- iris[train_index, ]
testList <- iris[-train_index, ]
fit <- train(Species ~., data = trainList, method = "svmRadial", preProc = c("center", "scale"))
predicted <- predict(fit, newdata = testList)
confMatrix <- confusionMatrix(predicted, testList$Species)
confMatrix
```
8. Residual Analysis of Regression Model (airquality)
- Question:
Train a linear regression model to predict Ozone levels (Ozone) using temperature (Temp), wind speed (Wind), and solar radiation (Solar.R).
- Plot Residuals vs. Fitted Values using plot() and ggplot2.
- Interpret the residual plot—does the model exhibit heteroscedasticity (changing variance)?

```{r}
lm_multi <- lm(Ozone ~ Temp + Wind + Solar.R, data = airquality)
summary(lm_multi)

library(ggplot2)
residuals <- data.frame("fitted" = fitted(lm_multi),
                        "resid" = resid(lm_multi))
ggplot(residuals, aes(x = fitted, y = resid)) +
  geom_point(color = "blue") +
  labs(title = "Residuals vs. Fitted Values",
       x = "fitted",
       y = "resid")
  
```


9. Cross-Validation in Model Training (mtcars)
- Question:
Train a decision tree model using train() with cross-validation (5-fold CV) on the mtcars dataset.
- Predict whether a car is automatic (am = 0) or manual (am = 1).
- Use trainControl(method = "cv", number = 5).
- Compare the model performance with and without cross-validation—what effect does cross-validation have?

```{r}
library(caret)
library(rpart)

# 변속기(am)를 factor 형식으로 변환 (이진 분류를 위한 전처리)
mtcars$am <- as.factor(mtcars$am)

# 교차 검증 설정 (5-Fold CV)
train_control <- trainControl(method = "cv", number = 5)

# 결정 트리 모델 학습 (교차 검증 포함)
set.seed(123)  # 재현성을 위해 설정
model_cv <- train(am ~ hp + wt + cyl, data = mtcars, method = "rpart", trControl = train_control)

# 모델 성능 확인
print(model_cv)

```

10. Confidence Intervals for Regression (airquality)
- Question:
Calculate 95% confidence intervals for the regression coefficients of a model predicting Ozone based on Wind.
- Train the model using lm(Ozone ~ Wind, data = airquality).
- Use confint() to compute confidence intervals.
- Interpret the result—does Wind significantly affect Ozone levels?

```{r}
# airquality 데이터셋 로드
data(airquality)

# 회귀 모델 학습 (Ozone ~ Wind)
model <- lm(Ozone ~ Wind, data = airquality)

# 모델 요약 출력
summary(model)

# 회귀 계수의 95% 신뢰구간 계산
confint(model, level = 0.95)

```

