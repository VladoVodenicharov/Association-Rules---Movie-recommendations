Association Rules, Unsupervised ML
================

# Movie Recommendation system using Market Basket Analysis algorithm

## Contens:

1.  Exploratory Data Analysis of the data
2.  Transform the data into a transactional format
3.  Frequency analysis
4.  Extraction of Association Rules
5.  Visualization of the rules
6.  Analyzing past behaviour

``` r
# Hide long warning messages
knitr::opts_chunk$set(warning = FALSE, message = FALSE)
```

*Load programming packages*

``` r
packages <- readLines("requirements.txt")
lapply(packages, library, character.only = TRUE)
```

    ## [[1]]
    ## [1] "magrittr"  "stats"     "graphics"  "grDevices" "utils"     "datasets" 
    ## [7] "methods"   "base"     
    ## 
    ## [[2]]
    ## [1] "dplyr"     "magrittr"  "stats"     "graphics"  "grDevices" "utils"    
    ## [7] "datasets"  "methods"   "base"     
    ## 
    ## [[3]]
    ##  [1] "lubridate" "forcats"   "stringr"   "purrr"     "readr"     "tidyr"    
    ##  [7] "tibble"    "ggplot2"   "tidyverse" "dplyr"     "magrittr"  "stats"    
    ## [13] "graphics"  "grDevices" "utils"     "datasets"  "methods"   "base"     
    ## 
    ## [[4]]
    ##  [1] "arules"    "Matrix"    "lubridate" "forcats"   "stringr"   "purrr"    
    ##  [7] "readr"     "tidyr"     "tibble"    "ggplot2"   "tidyverse" "dplyr"    
    ## [13] "magrittr"  "stats"     "graphics"  "grDevices" "utils"     "datasets" 
    ## [19] "methods"   "base"     
    ## 
    ## [[5]]
    ##  [1] "arulesViz" "arules"    "Matrix"    "lubridate" "forcats"   "stringr"  
    ##  [7] "purrr"     "readr"     "tidyr"     "tibble"    "ggplot2"   "tidyverse"
    ## [13] "dplyr"     "magrittr"  "stats"     "graphics"  "grDevices" "utils"    
    ## [19] "datasets"  "methods"   "base"     
    ## 
    ## [[6]]
    ##  [1] "arulesViz" "arules"    "Matrix"    "lubridate" "forcats"   "stringr"  
    ##  [7] "purrr"     "readr"     "tidyr"     "tibble"    "ggplot2"   "tidyverse"
    ## [13] "dplyr"     "magrittr"  "stats"     "graphics"  "grDevices" "utils"    
    ## [19] "datasets"  "methods"   "base"     
    ## 
    ## [[7]]
    ##  [1] "knitr"     "arulesViz" "arules"    "Matrix"    "lubridate" "forcats"  
    ##  [7] "stringr"   "purrr"     "readr"     "tidyr"     "tibble"    "ggplot2"  
    ## [13] "tidyverse" "dplyr"     "magrittr"  "stats"     "graphics"  "grDevices"
    ## [19] "utils"     "datasets"  "methods"   "base"

## Import and EDA of the dataset

``` r
data<-read.csv("Movie_subset.csv")
head(data)
```

    ##   X userId movieId                       title year
    ## 1 1   1323       1                   Toy Story 1995
    ## 2 2   1323       3            Grumpier Old Men 1995
    ## 3 3   1323       5 Father of the Bride Part II 1995
    ## 4 4   1323      10                   GoldenEye 1995
    ## 5 5   1323      11     American President, The 1995
    ## 6 6   1323      12 Dracula: Dead and Loving It 1995
    ##                                        genres
    ## 1 Adventure|Animation|Children|Comedy|Fantasy
    ## 2                              Comedy|Romance
    ## 3                                      Comedy
    ## 4                   Action|Adventure|Thriller
    ## 5                        Comedy|Drama|Romance
    ## 6                               Comedy|Horror

**Columns:**

- X: Index column
- userId: Unique identifier for each user
- movieId: Unique identifier for each movie
- title: Title of the movie
- year: Year of release
- genres: Genres associated with the movie

``` r
dim(data)
```

    ## [1] 19455     6

Our dataset contains 19,455 rows and 6 columns, which are described as
attributes. It is important to note that this dataset is currently not
transactional, and we cannot directly apply an algorithm to find
associative rules. (apriori) Before converting the data sample into a
transactional dataset, I will conduct a brief exploratory analysis of
the data.

### Structure of the data

``` r
str(data)
```

    ## 'data.frame':    19455 obs. of  6 variables:
    ##  $ X      : int  1 2 3 4 5 6 7 8 9 10 ...
    ##  $ userId : int  1323 1323 1323 1323 1323 1323 1323 1323 1323 1323 ...
    ##  $ movieId: int  1 3 5 10 11 12 15 16 17 19 ...
    ##  $ title  : chr  "Toy Story" "Grumpier Old Men" "Father of the Bride Part II" "GoldenEye" ...
    ##  $ year   : int  1995 1995 1995 1995 1995 1995 1995 1995 1995 1995 ...
    ##  $ genres : chr  "Adventure|Animation|Children|Comedy|Fantasy" "Comedy|Romance" "Comedy" "Action|Adventure|Thriller" ...

All the fields are either integer or string values.

### Count of uniqe movies and users

``` r
cat(paste0("Users: ", dplyr::n_distinct(data$userId), "\n", "Movies: ", n_distinct(data$movieId)))
```

    ## Users: 100
    ## Movies: 4598

### Chart for distribution of watched movies by users

``` r
data %>% group_by(userId) %>% 
  summarize(n_movies = n_distinct(movieId)) %>% 
  ggplot(aes(x=n_movies)) + geom_bar() + ggtitle("Distribution of watched movies by users: ")
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->
Most users have watched less than 500 movies, which is expected.
However, there is who watched almost a thousand.

### Mean and Median number of movies watched by a user

``` r
# Mean number of movies watched by a user
data %>%
  group_by(userId) %>%
  summarize(movies_watched = n()) %>%
  summarize(avg_movies_watched = mean(movies_watched))
```

    ## # A tibble: 1 × 1
    ##   avg_movies_watched
    ##                <dbl>
    ## 1               195.

``` r
# Median number of movies watched by a user
data %>%
  group_by(userId) %>%
  summarize(movies_watched = n()) %>%
  summarize(median_movies_watched = median(movies_watched))
```

    ## # A tibble: 1 × 1
    ##   median_movies_watched
    ##                   <dbl>
    ## 1                  99.5

We can notice that some users have watched much more than the median
value and that’s why the distribution is skewed to the right.

## Transform the data into a transactional format

### Data cleansing

``` r
# Step 1: Convert titles to characters and remove NA
data <- data[!is.na(data$title), ]
data$title <- as.character(data$title)

# Step 2: Normalize encoding (remove special characters, accents, etc.)
# Replaces non-ASCII characters (accents, dashes, etc.) with transliterated equivalents.
# This is crucial when working with compact matrix representations in arules
data$title <- iconv(data$title, from = "", to = "ASCII//TRANSLIT")

# Step 3: Split by users (repeating the previous task)
data_list <- split(data$title, data$userId)

# Step 4: Clean each element of the list – remove duplicates and sort
data_list_clean <- lapply(data_list, function(x) sort(unique(x)))

# Step 5: Remove all empty transactions
data_list_clean <- data_list_clean[lengths(data_list_clean) > 0]

# Step 6: Ensure that all elements are character vectors with a uniform type.
# The is.atomic(...) argument checks and confirms that the transaction elements are valid character vectors.
stopifnot(all(sapply(data_list_clean, function(x) is.character(x) && is.atomic(x))))

# Step 7: Transform data into a transactions-class object
movie_trx <- as(data_list_clean, "transactions")
```

View the fourth user and the movies he/she interacted with:

``` r
inspect(movie_trx[4])
```

    ##     items                                        transactionID
    ## [1] {Abyss, The,                                              
    ##      American Beauty,                                         
    ##      American Gigolo,                                         
    ##      Anchors Aweigh,                                          
    ##      Birds, The,                                              
    ##      Blue Hawaii,                                             
    ##      Blue Velvet,                                             
    ##      Bringing Out the Dead,                                   
    ##      Butch Cassidy and the Sundance Kid,                      
    ##      Caddyshack,                                              
    ##      Color of Money, The,                                     
    ##      Conspiracy Theory,                                       
    ##      Diner,                                                   
    ##      Dinosaur,                                                
    ##      Entrapment,                                              
    ##      Father of the Bride Part II,                             
    ##      Final Destination,                                       
    ##      Firm, The,                                               
    ##      For Love of the Game,                                    
    ##      Fox and the Hound, The,                                  
    ##      G. I. Blues,                                             
    ##      Gladiator,                                               
    ##      Guys and Dolls,                                          
    ##      Gypsy,                                                   
    ##      Hollywood Knights, The,                                  
    ##      Honeymoon in Vegas,                                      
    ##      Hook,                                                    
    ##      How to Stuff a Wild Bikini,                              
    ##      Idolmaker, The,                                          
    ##      Jagged Edge,                                             
    ##      King Creole,                                             
    ##      Little Women,                                            
    ##      Lords of Flatbush, The,                                  
    ##      Man on the Moon,                                         
    ##      Mighty Ducks, The,                                       
    ##      Moonraker,                                               
    ##      Mumford,                                                 
    ##      Murphy's Romance,                                        
    ##      My Chauffeur,                                            
    ##      Notorious,                                               
    ##      On Her Majesty's Secret Service,                         
    ##      Outrageous Fortune,                                      
    ##      Outside Providence,                                      
    ##      Pee-wee's Big Adventure,                                 
    ##      Picnic,                                                  
    ##      Postman Always Rings Twice, The,                         
    ##      Road to El Dorado, The,                                  
    ##      Roustabout,                                              
    ##      Sixth Sense, The,                                        
    ##      Sleepy Hollow,                                           
    ##      Spaceballs,                                              
    ##      Spice World,                                             
    ##      Spy Who Loved Me, The,                                   
    ##      Star Trek III: The Search for Spock,                     
    ##      Star Wars: Episode I - The Phantom Menace,               
    ##      Stuart Little,                                           
    ##      Tarzan,                                                  
    ##      Titanic,                                                 
    ##      To Kill a Mockingbird,                                   
    ##      Two Moon Junction,                                       
    ##      Victor/Victoria,                                         
    ##      Waking the Dead,                                         
    ##      World Is Not Enough, The}                            3699

### Diagram of the first 100 users and movies

``` r
image(movie_trx[1:100, 1:100], main = "First 100 users and first 100 movies", ylab = "Users", xlab = "Movies")
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->
The image() function plots this subset, where each cell in the graph
represents whether a user has interacted with a given movie. This
visualization helps to understand the distribution and density of
interactions in the dataset.

### Density of the item matrix

``` r
# Convert to standard logical matrix
binary_matrix <- as(movie_trx, "matrix")

# Calculate density: proportion of TRUEs in the binary matrix
density <- sum(binary_matrix) / (nrow(binary_matrix) * ncol(binary_matrix))
# Sum of all elements divided by the product of the number of rows and columns of the matrix.

cat("Density of the item matrix:", round(density, 3) * 100, "%")
```

    ## Density of the item matrix: 4.3 %

Only 4.3% of the user-movie pairs are present as a transaction.

## Frequency analysis of the movies

### Absolute frequency of the top 10 most popular movies

``` r
itemFrequencyPlot(movie_trx,
                  type = "absolute",
                  topN = 10,
                  horiz = TRUE,
                  main = 'Аbsolute frequency of the top 10 most popular movies')
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

### Relative frequency of the top 10 most popular movies

``` r
itemFrequencyPlot(movie_trx,
                  type = "relative",
                  topN = 10,
                  horiz = TRUE,
                  main = 'Relative item frequency')
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

### The 10 least watched movies

``` r
par(mar=c(2,18,2,2), mfrow=c(1,1))

barplot(sort(table(unlist(LIST(movie_trx))))[1:10],
        horiz = TRUE,
        las = 1,
        main = 'The least watched movies')
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

## Extraction of association rules

For this part of the project I will use the apriori algorithm from the
arules package. **The algorithm requires two main parameters: support
and confidence. Support indicates how frequently an itemset appears in
the dataset, while confidence measures the reliability of the inference
made by a rule. Both values are between 0 and 1.**

**The last important indicator in the association rules is lift, which
indicates how much more likely the consequent is given the antecedent,
compared to its general occurrence in the dataset. The lift value can be
from minus infinity to infinity, but when it is between -inf and 1, that
means negative association. 1 is statistically independent and above 1
is positive association.**

Show the top 5 movies with at least 0.4 of support:

``` r
itemsets = apriori(movie_trx,
                   parameter = list(support = 0.4,
                                    target = 'frequent'
                   ), control = list(verbose=F)) # Silence the algorithm warning message

inspect(sort(itemsets, by='support', decreasing = T)[1:5])
```

    ##     items                       support count
    ## [1] {Matrix, The}               0.60    60   
    ## [2] {American Beauty}           0.57    57   
    ## [3] {Fight Club}                0.54    54   
    ## [4] {Silence of the Lambs, The} 0.50    50   
    ## [5] {Shawshank Redemption, The} 0.48    48

The top 5 most watched pair of movies with at least 0.3 of support:

``` r
itemsets = apriori(movie_trx,
                   parameter = list(support = 0.3,
                                    target = 'frequent',
                                    minlen = 2
                   ), control = list(verbose=F))

inspect(sort(itemsets, by='support', decreasing = T)[1:5])
```

    ##     items                                                 support count
    ## [1] {Matrix, The,                                                      
    ##      Silence of the Lambs, The}                              0.40    40
    ## [2] {Lord of the Rings: The Fellowship of the Ring, The,               
    ##      Lord of the Rings: The Two Towers, The}                 0.38    38
    ## [3] {American Beauty,                                                  
    ##      Pulp Fiction}                                           0.38    38
    ## [4] {Pulp Fiction,                                                     
    ##      Silence of the Lambs, The}                              0.38    38
    ## [5] {Matrix, The,                                                      
    ##      Star Wars: Episode IV - A New Hope}                     0.38    38

The top 5 least watched pair of movies. Support: 0.3

``` r
itemsets = apriori(movie_trx,
                   parameter = list(support = 0.3,
                                    target = 'frequent',
                                    minlen=2
                   ), control = list(verbose=F))

inspect(sort(itemsets, by='support', decreasing = FALSE)[1:5])
```

    ##     items                                            support count
    ## [1] {Matrix, The, Minority Report}                   0.3     30   
    ## [2] {Matrix, The, Shrek}                             0.3     30   
    ## [3] {Pulp Fiction, Schindler's List}                 0.3     30   
    ## [4] {Braveheart, Jurassic Park}                      0.3     30   
    ## [5] {Braveheart, Star Wars: Episode IV - A New Hope} 0.3     30

### Choise of apriori parameters

The choice of parameters directly affects the association rules. An
appropriate threshold must be selected for support, confidence, and
lift. This decision is made based on a diagram of the number of rules.

``` r
#Levels of confidence bins
confidenceLevels <- seq(from=0.95, to=0.5, by=-0.05)

# Vector to keep values
rules_sup04 = NULL

# Apriori with support of 0.4
for (i in 1:length(confidenceLevels)) {
  rules_sup04[i] = 
  length(apriori(movie_trx,
                 parameter=list(sup=0.4, 
                                conf=confidenceLevels[i],
                                target="rules"), control = list(verbose=F)))
}

ggplot(data = NULL, aes(x = confidenceLevels, y = rules_sup04)) +
  geom_point() +
  geom_line() +
  labs(
    x = "Confidence levels",
    y = "Count of rules",
    title = "Apriori with a support level of 40%"
  ) +
  theme_bw()
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->
Let’s do the same example with support - 0.3 and see what is the
difference:

``` r
#Levels of confidence bins
confidenceLevels <- seq(from=0.95, to=0.5, by=-0.05)

# Vector to keep values
rules_sup03 = NULL

# Apriori with support of 0.3
for (i in 1:length(confidenceLevels)) {
  rules_sup03[i] = 
  length(apriori(movie_trx,
                 parameter=list(sup=0.3, 
                                conf=confidenceLevels[i],
                                target="rules"), control = list(verbose=F)))
}

ggplot(data = NULL, aes(x = confidenceLevels, y = rules_sup03)) +
  geom_point() +
  geom_line() +
  labs(
    x = "Confidence levels",
    y = "Count of rules",
    title = "Apriori with a support level of 30%"
  ) +
  theme_bw()
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

#### Comparison

``` r
confidenceLevels = seq(from = 0.95, to = 0.5, by = -0.05)

# Initialize empty vectors
rules_sup03 = numeric(length(confidenceLevels))
rules_sup04 = numeric(length(confidenceLevels))

# Generate rule counts for support = 0.3
for (i in 1:length(confidenceLevels)) {
  rules_sup03[i] = length(apriori(
    movie_trx,
    parameter = list(sup = 0.3, conf = confidenceLevels[i], target = "rules"),
    control = list(verbose=F)
  ))
}

# Generate rule counts for support = 0.4
for (i in 1:length(confidenceLevels)) {
  rules_sup04[i] = length(apriori(
    movie_trx,
    parameter = list(sup = 0.4, conf = confidenceLevels[i], target = "rules"),
    control = list(verbose=F)
  ))
}

# Combine into data frame
nb_rules <- data.frame(rules_sup04, rules_sup03, confidenceLevels)

# Plot
library(ggplot2)
ggplot(data = nb_rules, aes(x = confidenceLevels)) +
  geom_line(aes(y = rules_sup04, colour = "Support >40%")) + 
  geom_point(aes(y = rules_sup04, colour = "Support >40%")) +
  geom_line(aes(y = rules_sup03, colour = "Support >30%")) +
  geom_point(aes(y = rules_sup03, colour = "Support >30%")) + 
  theme_bw() + ylab("Number of associated rules") +
  ggtitle("Number of associated rules with apriori")
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-21-1.png)<!-- -->
My choice would be to select an algorithm with 0.9 of confidence and 0.3
support. This is only for the purpose of this project, because I want to
have manageable number of rules. You can see on the graph that is
approximately 50.

### Extraction of rules and insights

``` r
rules_movies <- apriori(movie_trx,
                          parameter = list(supp = 0.3,
                                           conf = 0.9,
                                           minlen = 2, 
                                           target = "rules"),
                        control = list(verbose =F))

summary(rules_movies)
```

    ## set of 26 rules
    ## 
    ## rule length distribution (lhs + rhs):sizes
    ##  2  3  4 
    ##  8 15  3 
    ## 
    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   2.000   2.000   3.000   2.808   3.000   4.000 
    ## 
    ## summary of quality measures:
    ##     support         confidence        coverage           lift      
    ##  Min.   :0.3000   Min.   :0.9091   Min.   :0.3100   Min.   :1.515  
    ##  1st Qu.:0.3100   1st Qu.:0.9216   1st Qu.:0.3300   1st Qu.:1.568  
    ##  Median :0.3400   Median :0.9394   Median :0.3500   Median :2.191  
    ##  Mean   :0.3315   Mean   :0.9536   Mean   :0.3481   Mean   :2.095  
    ##  3rd Qu.:0.3500   3rd Qu.:1.0000   3rd Qu.:0.3700   3rd Qu.:2.558  
    ##  Max.   :0.3800   Max.   :1.0000   Max.   :0.3900   Max.   :2.632  
    ##      count      
    ##  Min.   :30.00  
    ##  1st Qu.:31.00  
    ##  Median :34.00  
    ##  Mean   :33.15  
    ##  3rd Qu.:35.00  
    ##  Max.   :38.00  
    ## 
    ## mining info:
    ##       data ntransactions support confidence
    ##  movie_trx           100     0.3        0.9
    ##                                                                                                                            call
    ##  apriori(data = movie_trx, parameter = list(supp = 0.3, conf = 0.9, minlen = 2, target = "rules"), control = list(verbose = F))

Extraction of the movies with the highest lift

``` r
inspect(head(sort(rules_movies, by='lift')))
```

    ##     lhs                                                      rhs                                              support confidence coverage     lift count
    ## [1] {Lord of the Rings: The Fellowship of the Ring, The,                                                                                                
    ##      Lord of the Rings: The Return of the King, The}      => {Lord of the Rings: The Two Towers, The}            0.35  1.0000000     0.35 2.631579    35
    ## [2] {Lord of the Rings: The Return of the King, The,                                                                                                    
    ##      Matrix, The}                                         => {Lord of the Rings: The Two Towers, The}            0.31  1.0000000     0.31 2.631579    31
    ## [3] {Lord of the Rings: The Fellowship of the Ring, The,                                                                                                
    ##      Lord of the Rings: The Return of the King, The,                                                                                                    
    ##      Matrix, The}                                         => {Lord of the Rings: The Two Towers, The}            0.31  1.0000000     0.31 2.631579    31
    ## [4] {Lord of the Rings: The Two Towers, The,                                                                                                            
    ##      Matrix, The}                                         => {Lord of the Rings: The Return of the King, The}    0.31  0.9393939     0.33 2.609428    31
    ## [5] {Lord of the Rings: The Fellowship of the Ring, The,                                                                                                
    ##      Lord of the Rings: The Two Towers, The,                                                                                                            
    ##      Matrix, The}                                         => {Lord of the Rings: The Return of the King, The}    0.31  0.9393939     0.33 2.609428    31
    ## [6] {Lord of the Rings: The Return of the King, The}      => {Lord of the Rings: The Two Towers, The}            0.35  0.9722222     0.36 2.558480    35

It is **Lord of the Rings: The Two Towers**. Right-hand side(RHS) is the
column to look at.

``` r
rules_movies <- apriori(movie_trx,
                          parameter = list(supp = 0.3,
                                           conf = 0.9,
                                           minlen = 2, 
                                           target = "rules"),
                        control = list(verbose=F))

# Summarize the extracted rules
summary(rules_movies)
```

    ## set of 26 rules
    ## 
    ## rule length distribution (lhs + rhs):sizes
    ##  2  3  4 
    ##  8 15  3 
    ## 
    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   2.000   2.000   3.000   2.808   3.000   4.000 
    ## 
    ## summary of quality measures:
    ##     support         confidence        coverage           lift      
    ##  Min.   :0.3000   Min.   :0.9091   Min.   :0.3100   Min.   :1.515  
    ##  1st Qu.:0.3100   1st Qu.:0.9216   1st Qu.:0.3300   1st Qu.:1.568  
    ##  Median :0.3400   Median :0.9394   Median :0.3500   Median :2.191  
    ##  Mean   :0.3315   Mean   :0.9536   Mean   :0.3481   Mean   :2.095  
    ##  3rd Qu.:0.3500   3rd Qu.:1.0000   3rd Qu.:0.3700   3rd Qu.:2.558  
    ##  Max.   :0.3800   Max.   :1.0000   Max.   :0.3900   Max.   :2.632  
    ##      count      
    ##  Min.   :30.00  
    ##  1st Qu.:31.00  
    ##  Median :34.00  
    ##  Mean   :33.15  
    ##  3rd Qu.:35.00  
    ##  Max.   :38.00  
    ## 
    ## mining info:
    ##       data ntransactions support confidence
    ##  movie_trx           100     0.3        0.9
    ##                                                                                                                            call
    ##  apriori(data = movie_trx, parameter = list(supp = 0.3, conf = 0.9, minlen = 2, target = "rules"), control = list(verbose = F))

``` r
# Identify and filter redundant rules
rules_red <- is.redundant(rules_movies) # A rule is considered redundant if there exists a more general rule with the same or higher confidence.
rules.pruned <- rules_movies[!rules_red] # Filter to remove redundant rules

# Inspect the non-redundant rules with the highest confidence
inspect(head(sort(rules.pruned, by="confidence")))
```

    ##     lhs                                                      rhs                                                  support confidence coverage     lift count
    ## [1] {Lord of the Rings: The Two Towers, The}              => {Lord of the Rings: The Fellowship of the Ring, The}    0.38  1.0000000     0.38 2.222222    38
    ## [2] {Lord of the Rings: The Fellowship of the Ring, The,                                                                                                    
    ##      Lord of the Rings: The Return of the King, The}      => {Lord of the Rings: The Two Towers, The}                0.35  1.0000000     0.35 2.631579    35
    ## [3] {Lord of the Rings: The Return of the King, The,                                                                                                        
    ##      Matrix, The}                                         => {Lord of the Rings: The Two Towers, The}                0.31  1.0000000     0.31 2.631579    31
    ## [4] {Lord of the Rings: The Return of the King, The,                                                                                                        
    ##      Matrix, The}                                         => {Lord of the Rings: The Fellowship of the Ring, The}    0.31  1.0000000     0.31 2.222222    31
    ## [5] {Lord of the Rings: The Return of the King, The}      => {Lord of the Rings: The Two Towers, The}                0.35  0.9722222     0.36 2.558480    35
    ## [6] {Lord of the Rings: The Return of the King, The}      => {Lord of the Rings: The Fellowship of the Ring, The}    0.35  0.9722222     0.36 2.160494    35

**There are 6 redundant rules.**

## Visualization of transaction and rules.

Finding “Pulp Fiction” as a consequent movie (rhs). The apperance
parameter allows me to filter.

``` r
pulp_fiction_rules <- apriori(movie_trx,
                          parameter = list(supp = 0.3,
                                           conf = 0.9,
                                           minlen = 2),
                          appearance = list(rhs = "Pulp Fiction"),
                          control = list(verbose=F))
inspect(pulp_fiction_rules)
```

    ##     lhs                            rhs            support confidence coverage     lift count
    ## [1] {Fight Club,                                                                            
    ##      Silence of the Lambs, The} => {Pulp Fiction}    0.34  0.9189189     0.37 1.955147    34

There is a rule that leads to Pulp Fiction. The predecessor film is
Fight Club. We can confirm that the probability of watching Pulp Fiction
after watching Fight Club is almost double. (1.95)

### Scatter plot of confidence x lift on all the movies

``` r
plot(rules_movies,
     measure = c("confidence", "lift"),
     shading = "support",
     jitter = 1,
     engine = "grid")
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-26-1.png)<!-- -->

### Same visualization as matrix

``` r
plot(rules_movies, method = 'matrix',
     shading = "confidence",
     engine = "grid")
```

    ## Itemsets in Antecedent (LHS)
    ##  [1] "{Lord of the Rings: The Return of the King, The,Lord of the Rings: The Two Towers, The}"                        
    ##  [2] "{Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Return of the King, The}"            
    ##  [3] "{Lord of the Rings: The Return of the King, The,Matrix, The}"                                                   
    ##  [4] "{Lord of the Rings: The Return of the King, The,Lord of the Rings: The Two Towers, The,Matrix, The}"            
    ##  [5] "{Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Return of the King, The,Matrix, The}"
    ##  [6] "{Lord of the Rings: The Return of the King, The}"                                                               
    ##  [7] "{Lord of the Rings: The Two Towers, The,Matrix, The}"                                                           
    ##  [8] "{Lord of the Rings: The Two Towers, The}"                                                                       
    ##  [9] "{Star Wars: Episode IV - A New Hope,Star Wars: Episode V - The Empire Strikes Back}"                            
    ## [10] "{Matrix, The,Star Wars: Episode V - The Empire Strikes Back}"                                                   
    ## [11] "{Forrest Gump,Silence of the Lambs, The}"                                                                       
    ## [12] "{Back to the Future,Star Wars: Episode IV - A New Hope}"                                                        
    ## [13] "{Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Two Towers, The,Matrix, The}"        
    ## [14] "{Back to the Future,Raiders of the Lost Ark (Indiana Jones and the Raiders of the Lost Ark)}"                   
    ## [15] "{Star Wars: Episode V - The Empire Strikes Back}"                                                               
    ## [16] "{Braveheart}"                                                                                                   
    ## [17] "{Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Two Towers, The}"                    
    ## [18] "{Fight Club,Pulp Fiction}"                                                                                      
    ## [19] "{Fight Club,Silence of the Lambs, The}"                                                                         
    ## [20] "{Minority Report}"                                                                                              
    ## [21] "{Jurassic Park,Silence of the Lambs, The}"                                                                      
    ## Itemsets in Consequent (RHS)
    ## [1] "{Pulp Fiction}"                                      
    ## [2] "{Silence of the Lambs, The}"                         
    ## [3] "{Matrix, The}"                                       
    ## [4] "{Lord of the Rings: The Return of the King, The}"    
    ## [5] "{Star Wars: Episode IV - A New Hope}"                
    ## [6] "{Lord of the Rings: The Two Towers, The}"            
    ## [7] "{Lord of the Rings: The Fellowship of the Ring, The}"

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-27-1.png)<!-- -->
We can notice that movies, which are in a series like Lord of the Rings
have high confidence of being watched.

A very suitable visualization to analyse relationships in associations
is the orientated graph.

### Orientated graph. Top 10 rules by lift indicator

``` r
subrules <- head(sort(rules_movies, by = "lift"), 10)  # take top 10 rules
plot(subrules, method = "graph", engine = "igraph", cex=0.6)
```

![](Association-Rules-Movie-Recommendation-project_files/figure-gfm/unnamed-chunk-28-1.png)<!-- -->

``` r
top_10<-as(subrules, "data.frame") #Inspect the rules
kable(top_10, format = "markdown")
```

|  | rules | support | confidence | coverage | lift | count |
|:---|:---|---:|---:|---:|---:|---:|
| 10 | {Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Return of the King, The} =\> {Lord of the Rings: The Two Towers, The} | 0.35 | 1.0000000 | 0.35 | 2.631579 | 35 |
| 12 | {Lord of the Rings: The Return of the King, The,Matrix, The} =\> {Lord of the Rings: The Two Towers, The} | 0.31 | 1.0000000 | 0.31 | 2.631579 | 31 |
| 25 | {Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Return of the King, The,Matrix, The} =\> {Lord of the Rings: The Two Towers, The} | 0.31 | 1.0000000 | 0.31 | 2.631579 | 31 |
| 13 | {Lord of the Rings: The Two Towers, The,Matrix, The} =\> {Lord of the Rings: The Return of the King, The} | 0.31 | 0.9393939 | 0.33 | 2.609428 | 31 |
| 26 | {Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Two Towers, The,Matrix, The} =\> {Lord of the Rings: The Return of the King, The} | 0.31 | 0.9393939 | 0.33 | 2.609428 | 31 |
| 1 | {Lord of the Rings: The Return of the King, The} =\> {Lord of the Rings: The Two Towers, The} | 0.35 | 0.9722222 | 0.36 | 2.558479 | 35 |
| 2 | {Lord of the Rings: The Two Towers, The} =\> {Lord of the Rings: The Return of the King, The} | 0.35 | 0.9210526 | 0.38 | 2.558479 | 35 |
| 11 | {Lord of the Rings: The Fellowship of the Ring, The,Lord of the Rings: The Two Towers, The} =\> {Lord of the Rings: The Return of the King, The} | 0.35 | 0.9210526 | 0.38 | 2.558479 | 35 |
| 5 | {Lord of the Rings: The Two Towers, The} =\> {Lord of the Rings: The Fellowship of the Ring, The} | 0.38 | 1.0000000 | 0.38 | 2.222222 | 38 |
| 9 | {Lord of the Rings: The Return of the King, The,Lord of the Rings: The Two Towers, The} =\> {Lord of the Rings: The Fellowship of the Ring, The} | 0.35 | 1.0000000 | 0.35 | 2.222222 | 35 |

## Analyzing past behaviour

In this final part of the project, I will analyze which films contribute
to the viewership of Pulp Fiction. Our goal is, once we know the RHS, to
discover recurring patterns/regularities that lead to this consequence.

### Pulp Fiction as a consequence

``` r
pulpfiction_rules_rhs <- apriori(movie_trx, 
                                 parameter = list(supp = 0.3,
                                                  conf = 0.5),
                                 appearance = list(default = "lhs",
                                                   rhs = "Pulp Fiction"),
                                 control = list(verbose=F)) 

inspect(head(pulpfiction_rules_rhs))
```

    ##     lhs                                                     rhs            support confidence coverage     lift count
    ## [1] {Schindler's List}                                   => {Pulp Fiction}    0.30  0.6818182     0.44 1.450677    30
    ## [2] {Jurassic Park}                                      => {Pulp Fiction}    0.31  0.7209302     0.43 1.533894    31
    ## [3] {Seven (a.k.a. Se7en)}                               => {Pulp Fiction}    0.30  0.8108108     0.37 1.725129    30
    ## [4] {Lord of the Rings: The Fellowship of the Ring, The} => {Pulp Fiction}    0.31  0.6888889     0.45 1.465721    31
    ## [5] {Sixth Sense, The}                                   => {Pulp Fiction}    0.31  0.7045455     0.44 1.499033    31
    ## [6] {Forrest Gump}                                       => {Pulp Fiction}    0.33  0.7857143     0.42 1.671733    33

### Top 10 Rules by Lift

``` r
inspect(head(sort(pulpfiction_rules_rhs, by='lift'),10))
```

    ##      lhs                             rhs            support confidence coverage     lift count
    ## [1]  {Fight Club,                                                                             
    ##       Silence of the Lambs, The}  => {Pulp Fiction}    0.34  0.9189189     0.37 1.955147    34
    ## [2]  {American Beauty,                                                                        
    ##       Silence of the Lambs, The}  => {Pulp Fiction}    0.31  0.8857143     0.35 1.884498    31
    ## [3]  {Shawshank Redemption, The,                                                              
    ##       Silence of the Lambs, The}  => {Pulp Fiction}    0.31  0.8857143     0.35 1.884498    31
    ## [4]  {Fight Club,                                                                             
    ##       Matrix, The}                => {Pulp Fiction}    0.30  0.8333333     0.36 1.773050    30
    ## [5]  {Seven (a.k.a. Se7en)}       => {Pulp Fiction}    0.30  0.8108108     0.37 1.725129    30
    ## [6]  {American Beauty,                                                                        
    ##       Matrix, The}                => {Pulp Fiction}    0.30  0.8108108     0.37 1.725129    30
    ## [7]  {Matrix, The,                                                                            
    ##       Silence of the Lambs, The}  => {Pulp Fiction}    0.32  0.8000000     0.40 1.702128    32
    ## [8]  {American Beauty,                                                                        
    ##       Fight Club}                 => {Pulp Fiction}    0.30  0.7894737     0.38 1.679731    30
    ## [9]  {Forrest Gump}               => {Pulp Fiction}    0.33  0.7857143     0.42 1.671733    33
    ## [10] {Silence of the Lambs, The}  => {Pulp Fiction}    0.38  0.7600000     0.50 1.617021    38

Definitely, I can conclude that the ‘Fight Club’ movie has the biggest
influence regarding Pulp Fiction. Once a person has watched Fight Club,
there is 2 times bigger chance to watch Pulp Fiction. Also, in that rule
is the highest confidence - 0.92

### Analyze Pulp Fiction as antecedent (lhs)

``` r
pulpfiction_rules_lhs = apriori(movie_trx, 
                                appearance = list(default = "rhs",
                                                 lhs = "Pulp Fiction"),
                                control = list(verbose=F)) 

summary(pulpfiction_rules_lhs)
```

    ## set of 2 rules
    ## 
    ## rule length distribution (lhs + rhs):sizes
    ## 2 
    ## 2 
    ## 
    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##       2       2       2       2       2       2 
    ## 
    ## summary of quality measures:
    ##     support       confidence        coverage         lift           count   
    ##  Min.   :0.38   Min.   :0.8085   Min.   :0.47   Min.   :1.418   Min.   :38  
    ##  1st Qu.:0.38   1st Qu.:0.8085   1st Qu.:0.47   1st Qu.:1.468   1st Qu.:38  
    ##  Median :0.38   Median :0.8085   Median :0.47   Median :1.518   Median :38  
    ##  Mean   :0.38   Mean   :0.8085   Mean   :0.47   Mean   :1.518   Mean   :38  
    ##  3rd Qu.:0.38   3rd Qu.:0.8085   3rd Qu.:0.47   3rd Qu.:1.567   3rd Qu.:38  
    ##  Max.   :0.38   Max.   :0.8085   Max.   :0.47   Max.   :1.617   Max.   :38  
    ## 
    ## mining info:
    ##       data ntransactions support confidence
    ##  movie_trx           100     0.1        0.8
    ##                                                                                                              call
    ##  apriori(data = movie_trx, appearance = list(default = "rhs", lhs = "Pulp Fiction"), control = list(verbose = F))

``` r
inspect(pulpfiction_rules_lhs)
```

    ##     lhs               rhs                         support confidence coverage
    ## [1] {Pulp Fiction} => {American Beauty}           0.38    0.8085106  0.47    
    ## [2] {Pulp Fiction} => {Silence of the Lambs, The} 0.38    0.8085106  0.47    
    ##     lift     count
    ## [1] 1.418440 38   
    ## [2] 1.617021 38

There are 2 rules existing. I can see that Pulp Fiction viewers tend to
go watching American Beauty and Silence of the Lambs after it.

``` r
# Extraction of minimum 2 rules with predeccessor Pulp Fiction
pulpfiction_rules_lhs = apriori(movie_trx, 
                           parameter = list(supp = 0.3,
                                            conf = 0.5, 
                                            minlen = 2), 
                           appearance = list(
                             default = "rhs",
                             lhs = "Pulp Fiction"),
                           control = list(verbose = F)) 

inspect(head(pulpfiction_rules_lhs))
```

    ##     lhs               rhs                                                  support confidence coverage     lift count
    ## [1] {Pulp Fiction} => {Schindler's List}                                      0.30  0.6382979     0.47 1.450677    30
    ## [2] {Pulp Fiction} => {Jurassic Park}                                         0.31  0.6595745     0.47 1.533894    31
    ## [3] {Pulp Fiction} => {Seven (a.k.a. Se7en)}                                  0.30  0.6382979     0.47 1.725129    30
    ## [4] {Pulp Fiction} => {Lord of the Rings: The Fellowship of the Ring, The}    0.31  0.6595745     0.47 1.465721    31
    ## [5] {Pulp Fiction} => {Sixth Sense, The}                                      0.31  0.6595745     0.47 1.499033    31
    ## [6] {Pulp Fiction} => {Forrest Gump}                                          0.33  0.7021277     0.47 1.671733    33
