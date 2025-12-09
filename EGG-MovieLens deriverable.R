#' ---
#' title: "Final Rmd file"
#' output: html_document
#' toc: true
#' date: "2025-11-07"
#' ---
#' 
#' # Introduction
#' 
#' MovieLens is really a collection of movie rating datasets of various sizes. They are curated and made available by GroupLens Research at the University of Minnesota.
#' 
#' The data is gathered from MovieLens.org website, a non-commercial platform hat has been collecting user movie ratings since the 1990s. This explicit user feedback, represented by a rating of 1-5 stars, is the core data used for collaborative filtering research and the development of recommendation engines.
#' 
#' In this project we will be using the 10M dataset.
#' 
#' Generation of training (edx) and testing (final_holdout_test) datasets:
#' 
## ----echo=TRUE, message=FALSE, warning=FALSE, cache=TRUE-----------------------


if(!require(tidyverse)) install.packages("tidyverse", repos = "http://cran.us.r-project.org")
if(!require(caret)) install.packages("caret", repos = "http://cran.us.r-project.org")

library(tidyverse)
library(caret)

# MovieLens 10M dataset:
# https://grouplens.org/datasets/movielens/10m/
# http://files.grouplens.org/datasets/movielens/ml-10m.zip

options(timeout = 120)

dl <- "ml-10M100K.zip"
if(!file.exists(dl))
  download.file("https://files.grouplens.org/datasets/movielens/ml-10m.zip", dl)

ratings_file <- "ml-10M100K/ratings.dat"
if(!file.exists(ratings_file))
  unzip(dl, ratings_file)

movies_file <- "ml-10M100K/movies.dat"
if(!file.exists(movies_file))
  unzip(dl, movies_file)

ratings <- as.data.frame(str_split(read_lines(ratings_file), fixed("::"), simplify = TRUE),
                         stringsAsFactors = FALSE)
colnames(ratings) <- c("userId", "movieId", "rating", "timestamp")
ratings <- ratings %>%
  mutate(userId = as.integer(userId),
         movieId = as.integer(movieId),
         rating = as.numeric(rating),
         timestamp = as.integer(timestamp))

movies <- as.data.frame(str_split(read_lines(movies_file), fixed("::"), simplify = TRUE),
                        stringsAsFactors = FALSE)
colnames(movies) <- c("movieId", "title", "genres")
movies <- movies %>%
  mutate(movieId = as.integer(movieId))

movielens <- left_join(ratings, movies, by = "movieId")

# Final hold-out test set will be 10% of MovieLens data
set.seed(1, sample.kind="Rounding") # if using R 3.6 or later
# set.seed(1) # if using R 3.5 or earlier
test_index <- createDataPartition(y = movielens$rating, times = 1, p = 0.1, list = FALSE)
edx <- movielens[-test_index,]
temp <- movielens[test_index,]

# Make sure userId and movieId in final hold-out test set are also in edx set
final_holdout_test <- temp %>% 
  semi_join(edx, by = "movieId") %>%
  semi_join(edx, by = "userId")

# Add rows removed from final hold-out test set back into edx set
removed <- anti_join(temp, final_holdout_test)
edx <- rbind(edx, removed)

rm(dl, ratings, movies, test_index, temp, movielens, removed)

#' 
#' # Exploratory data analysis
#' 
#' Load the required libraries:
#' 
## ----echo=TRUE, message=FALSE, warning=FALSE, cache=TRUE-----------------------

if(!require(formattable)) install.packages("formattable", repos = "http://cran.us.r-project.org")
if(!require(ggthemes)) install.packages("ggthemes", repos = "http://cran.us.r-project.org")
if(!require(recosysyem)) install.packages("recosystem", repos = "http://cran.us.r-project.org")

library(formattable)
library(ggthemes)
library(recosystem)


#' 
#' ## Data structure
#' 
#' The edx dataset contains 6 variables: user Id, movie Id, time stamp, movie title, and movie genres (Table 1).
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
head(edx, 5) %>% formattable(caption = "Table 1. EdX dataset structure (first 5 records)")

#' 
#' ## Summary statistics
#' 
#' We first obtained some basic statistics, shown in the output below.
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
num_users <- unique(edx$userId) %>% length()
num_movies <- unique(edx$movieId) %>% length()
mean_rating <- mean(edx$rating) %>% round(3)

# Analysis of genres
bag_of_genres <- unique(edx$genres) # vector containing all genres combinations
bag_of_genres_count <- length(bag_of_genres)
genres <- str_split(string = bag_of_genres, pattern = "\\|") %>% # split strings
  unlist() %>%
  unique()
genres_count <- length(genres)

cat(
  "The edx dataset contains:\n", num_users, "different users\n",
  num_movies, "different movies\n\n",
  "The mean global movie rating is", mean_rating, ".\n",
  "There are", genres_count, "different genres, with a total of", bag_of_genres_count,
  "different combinations.\n\n"
)

#' 
#' Table 2 shows a list of the different genres.
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
tibble(genres) %>% formattable(
  caption = "Table 2. Unique movie genres.",
  align = c("l")
)

#' 
#' ## Identifying the best- and worst-rated movies
#' 
#' ### Movies with the highest ratings
#' 
#' First, we sought to identify the best and worst films. For the best films, the simplest approach was to identify the movies with the highest ratings in the whole `edx` dataset (Table 3).
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
edx %>%
  group_by(title) %>%
  summarise(mean = mean(rating)) %>%
  slice_max(order_by = mean, n = 10) %>% # select the top-10 movies with highest ratings
  setNames(c("Movie Title", "Mean Rating")) %>% # more readable names
  formattable(align = c("l","c"), # make the table pretty
              caption = "Table 3. Top 10 best-rated movies (movies with the highest rating)")

#' 
#' We noticed that the movies with the best ratings are relatively old and obscure movies. It was possible that these high ratings were biased by having a low number of ratings.
#' 
#' We tested this idea using two examples from the movies listed in Table 2:
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
cat(
  "The number of ratings for 'Blue Light... (1932)' is: ",
  edx %>% 
    filter(title == "Blue Light, The (Das Blaue Licht) (1932)") %>% 
    nrow(), "\n"
)

cat(
  "The number of ratings for 'Human Condition III... (1961)' is: ",   edx %>% 
    filter(title == "Human Condition III, The (Ningen no joken III) (1961)") %>% 
    nrow()
)

#' 
#' In the output above, we can clearly see that, indeed, the movies with the best ratings in the whole dataset have only a few ratings, suggesting that the distribution of the number of ratings is biased.
#' 
#' To test this idea, we created a data frame containing the number of ratings and the mean rating for each movie; we grouped the data using the `movieId` column of the edX dataset. Then we calculated the mean and standard deviation of the number of ratings per movie.
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
num_ratings <- edx %>%
   group_by(movieId) %>%
   summarise(n = n(), mean_rating = mean(rating))

cat(
  "The mean number of ratings per movie is: ",
  mean(num_ratings$n) %>% round(2), "+/-",  sd(num_ratings$n) %>% round(2), "sd"
    )

#' 
#' The mean and standard deviation values of the mean number of ratings per movie, shown in the output above, suggested that the data are highly biased. We thus visualized the distribution of the number of ratings per movie using the new `num_ratings` data frame (Fig. 1).
#' 
## ----echo=TRUE, message=FALSE, warning=FALSE, cache=TRUE-----------------------
ggplot(data = num_ratings, aes(x = n)) +
  geom_histogram(binwidth = 200, fill = "cadetblue3") +
  geom_vline(xintercept = mean(num_ratings$n)) + # add a vertical line
  labs(x = "Number of ratings", y = "Frequency") +
  annotate("text", x = 2500, y = 5, label = mean(num_ratings$n) %>% round(2)) + # add text
  labs( # add labels
    title = "Figure 1. Distribution of the number of ratings per movie",
    caption = "The vertical line represents the mean number of ratings per movie."
  ) +
  scale_y_log10()

#' 
#' Figure 1 shows that, as we expected, the distribution of the number of ratings per movie is highly skewed, which we can also see in the numbers is the output below.
#' 
## ----cache=TRUE----------------------------------------------------------------
cat("The minimum number of ratings was", min(num_ratings$n), "\n")
cat("The maximum number of ratings was", max(num_ratings$n), "\n")
cat("The mean number of ratings per movie is: ",
  mean(num_ratings$n) %>% round(2), "+/-",  sd(num_ratings$n) %>% round(2), "sd")

#' 
#' Next, we visualized the relation between the mean rating of each movie and its corresponding number of ratings (Fig. 2), to determine if popular movies tended to have higher ratings.
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
ggplot(num_ratings, aes(x = n, y = mean_rating)) +
  geom_point(alpha = 0.5, color = "cadetblue3") +
  geom_vline(xintercept = mean(num_ratings$n)) + # add vertical line
  geom_hline(yintercept = mean(num_ratings$mean_rating)) + # add horizontal line
  annotate("text", x = 2200, y = 1, label = mean(num_ratings$n) %>% round(2)) + # add text
  annotate("text", x = 30000, y = 3.4, label = mean(num_ratings$mean_rating) %>% round(2)) +
  labs( # add labels
    x = "Number of ratings",
    y = "Mean rating",
    title = "Figure 2. Correlation between the number of ratings and mean movie rating",
    caption = "The vertical line represents the mean number of ratings per movie. \n The horizontal line represents the mean rating of data grouped by movieId."
  )

#' 
#' Clearly, there is not a linear relation between he mean rating of each movie and the number of ratings it received, which means that popularity (i.e., a high number of ratings) does not necessarily result in higher ratings.
#' 
#' We also visualized the distribution of the mean ratings using the data grouped by movie (Fig. 3). We observed that the distribution of ratings per movie is approximately normal.
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
ggplot(num_ratings, aes(x = mean_rating)) +
  geom_density(alpha = 0.5, fill = "cadetblue3") +
  stat_function(fun = dnorm, n = 200, 
                args = list(mean = mean(num_ratings$mean_rating), # use the actual mean
                            sd = sd(num_ratings$mean_rating)), # use the actual sd
                color = "blue") +
  geom_vline(xintercept = mean(num_ratings$mean_rating)) + # add a vertical line
  # add text:
  annotate("text", x = 3.4, y = 0.125, label = mean(num_ratings$mean_rating) %>% round(2)) +
  labs( # add labels
    x = "Mean rating per movie",
    y = "",
    title = "Figure 3. Distribution of mean movie ratings per movie",
    caption = "The blue line corresponds to synthetic data following a normal distribution.\nThe vertical line represents the mean movie rating."
  )

#' 
#' ### Best-rated movies
#' 
#' Because of the high bias in the number of ratings per movie (Fig. 1), a better way to determine which are the best- and worst-rated movies was to subset the movies with a high number of ratings and then identify those movies with the highest ratings. For subsetting, we filtered the movies with a number of ratings equal to or above the mean.
#' 
## ----cache=TRUE----------------------------------------------------------------
best_movies <- num_ratings %>% 
  filter(n >= mean(n)) %>% # subset movies with a number of ratings >= the mean
  slice_max(order_by = mean_rating, n = 10) # select the top-10 movies with highest ratings

# Create a function to extact the movie name from the edx dataset using movieId:
get_title <- function(movieId)
{
edx$title[edx$movieId == movieId][1]
}

# add a title column to the best_movies data frame using the get_title function:
best_movies$title <- map_chr(best_movies$movieId, get_title) 

best_movies %>%
  select(title, mean_rating, n) %>% 
  setNames(c("Title", "Mean Rating", "No. of Ratings")) %>% # more readable names
  formattable(align = c("l", "c", "c"), # make the table pretty
              caption = "Table 4. Top 10 best-rated movies")

#' 
#' ### Worst-rated movies
#' 
#' Using the same logic, we identified the worst-rated movies from the subset of movies with a number of ratings equal to or above the mean.
#' 
## ----cache=TRUE----------------------------------------------------------------
worst_movies <- num_ratings %>% 
  filter(n >= mean(n)) %>% # subset movies with a number of ratings >= the mean
  slice_min(order_by = mean_rating, n = 10) # select the 10 movies with lowest ratings

# add a title column to the best_movies data frame using the get_title function:
worst_movies$title <- map_chr(worst_movies$movieId, get_title)

worst_movies %>%
  select(title, mean_rating, n) %>%
  setNames(c("Title", "Mean Rating", "No. of Ratings")) %>% # more readable names 
  formattable(align = c("l", "c", "c"), # make the table pretty
              caption = "Table 5. Top 10 worst-rated movies")

#' 
#' Tables 4 and 5 show more reasonable results, in terms of identifying the best- and worst-rated movies, as they include popular movie titles such as "The Godfather" (one of the best) and "Home Alone 3" (one of the worst).
#' 
#' ## Distribution of movie ratings per user
#' 
#' To determine if users who provided more ratings tended to rate movies with higher values, we calculated the mean number of ratings for all the users in the dataset, and visualized the distribution of movie ratings in the data grouped by user, using the `userId` column of the edX dataset, as shown in the output below.
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
ratings_by_user <- edx %>%
   group_by(userId) %>%
   summarise(n = n(), mean_rating = (mean(rating)))
cat(
  "The mean number of ratings per user is: ",
  mean(ratings_by_user$n) %>% round(2), "+/-",  sd(ratings_by_user$n) %>% round(2), "sd"
    )

#' 
#' Next, we visualized the distribution of the number of ratings per user using the new `ratings_by_user` data frame (Fig. 4).
#' 
## ----echo=TRUE, message=FALSE, warning=FALSE, cache=TRUE-----------------------
ggplot(data = ratings_by_user, aes(x = n)) +
  geom_histogram(binwidth = 50, fill = "cadetblue3") +
  geom_vline(xintercept = mean(ratings_by_user$n)) + # add a vertical line
  labs(x = "Number of Ratings", y = "Frequency") + # add labels
  # add text:
  annotate("text", x = 500, y = 5, label = mean(ratings_by_user$n) %>% round(2)) +
  labs( # add labels
    title = "Figure 4. Distribution of the number of ratings per user",
    caption = "The vertical line represents the mean number of ratings per user."
  ) +
  scale_y_log10()

#' 
#' Next, we visualized the relation between the number of ratings and the mean movie rating using data grouped by user (Fig. 5).
#' 
## ----echo=TRUE, message=FALSE, warning=FALSE, cache=TRUE-----------------------
ggplot(ratings_by_user, aes(x = n, y = mean_rating)) +
  geom_point(alpha = 0.5, color = "cadetblue3") +
  geom_vline(xintercept = mean(ratings_by_user$n)) + # add a vertical line
  geom_hline(yintercept = mean(ratings_by_user$mean_rating)) + # add a horizontal line
  # add text:
  annotate("text", x = 450, y = 1, label = mean(ratings_by_user$n) %>% round(2)) +
  annotate("text", x = 2200, y = 3.8, label = mean(ratings_by_user$mean_rating) %>% round(2)) + # add labels
  labs(
    x = "Number of Ratings",
    y = "Mean Rating",
    title = "Figure 5. Correlation between number of ratings and mean movie ratings",
    caption = "The vertical line represents the mean number of ratings per user. \n The horizontal line represents the mean movie rating."
  )

#' 
#' Clearly, there is not a linear relation between he mean rating of each movie and the number of ratings given by each user, which means that users providing a high number of ratings do not tend to give higher ratings.
#' 
#' Also, in Figure 5, the distribution of the data along the y axis suggested that, if the data are grouped by user, the mean rating follows a normal distribution.
#' 
#' We created a density plot to check this idea, using the data in the `ratings_by_user` data frame, overlaying synthetic data that follows a normal distribution with the same mean and standard deviation as the data in the `ratings_by_user` data frame.
#' 
## ----echo=TRUE, message=FALSE, warning=FALSE, cache=TRUE-----------------------
ggplot(ratings_by_user, aes(x = mean_rating)) +
  geom_density(alpha = 0.5, fill = "cadetblue3") +
  # overlay synthetic data that follow a normal distribution:
  stat_function(fun = dnorm, n = 200, 
                args = list(mean = mean(ratings_by_user$mean_rating), # use the actual mean
                            sd = sd(ratings_by_user$mean_rating)), # use the actual sd
                color = "blue") +
  geom_vline(xintercept = mean(ratings_by_user$mean_rating)) + # add a vertical line
  # add text:
  annotate("text", x = 3.8, y = 0.125, label = mean(ratings_by_user$mean_rating) %>% round(2)) +
  labs( # add labels
    x = "Mean movie rating per user",
    y = "",
    title = "Figure 6. Distribution of mean movie ratings per user",
    caption = "The blue line corresponds to synthetic data following a normal distribution.\nThe vertical line represents the mean movie rating."
  )

#' 
#' The distribution of the mean movie ratings per user (Fig. 6) indicates that users tend to evenly rate movies with high and low scores.
#' 
#' ## Influence of the release date on the number and mean of ratings
#' 
#' Next, we explored the possibility that the "age" of the movie (i.e., the year of its release) could be related to the number of ratings that it receives and/or its rating; older movies could have had more time for users to view them and rate them, and more modern movies (usually more visually appealing) might get higher ratings.
#' 
#' The first step in exploring this idea was to get the release year from the edx data frame. In Table 1, we can see that each movie title contains the release date inside parentheses at the end of the title field. We extracted these numbers using the str_sub() function.
#' 
## ----cache=TRUE----------------------------------------------------------------
ratings_with_year <- edx %>% 
  select(rating)

titles <- edx$title

ratings_with_year$year <- map_dbl(.x= titles, .f = ~str_sub(.x,-5,-2) %>% as.numeric()) # get year from movie title

ratings_by_year <- ratings_with_year %>%
  group_by(year) %>%
  summarise(n = n(), mean_rating = mean(rating))

#' 
#' The new `ratings_by_year` data frame contains the number of ratings for all movies released in a given year, and the mean rating per year.
#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------
head(ratings_by_year, 5) %>% formattable(caption = "Table 6. Number of ratings by year (first 5 records)")

#' 
#' Next, we visualized the relation between the release year and the number of ratings per year (Fig.7), adding the mean rating as an additional color scale.
#' 
## ----echo=TRUE, message=FALSE, warning=FALSE, cache=TRUE-----------------------
ggplot(ratings_by_year, aes(x = year, y = n, color = mean_rating)) +
  geom_point(alpha = 0.8, aes(size = n)) +
  geom_hline(yintercept = mean(ratings_by_year$n)) + # add horizontal line
  # add text:
  annotate("text", x = 1920, y = 130000, label = mean(ratings_by_year$n) %>% round(2)) +
  scale_y_log10(labels = comma) + # change y scale for better visualization
  labs( # add labels
    x = "Year",
    y = "No. of ratings in each year",
    title = "Figure 7. Correlation between release year and number of ratings",
    caption = "The horizontal line represents the mean number of ratings for all movies released in a given year.",
    color = "Mean rating",
    size = "Number of ratings"
  )

#' 
#' ## Mean findings of the exploratory data analysis
#' 
#' -   Using the mean rating with no filtering to identify the best-rated movies was useless, as the movies with perfect ratings (4.5-5) were rated by only a few users, which resulted in highly biased data.
#' 
#' -   We were able to identify the best and worst rated movies more sensibly by selecting the movies with a number of ratings equal to or above the mean.
#' 
#' -   We did not observe a correlation between the number of ratings a movie received and its rating. This means that popularity (i.e., a high number of ratings) does not necessarily result in higher ratings.
#' 
#' -   We observed that the distribution of ratings in data grouped by movie closely followed a normal distribution.
#' 
#' -   We also observed that users providing a high number of ratings do not tend to rate movies higher than users providing a lower number of ratings. In fact, the distribution of mean ratings in data grouped by users closely followed a normal distribution. This means that movie lovers (i.e., users who have watched hundreds of films) will not rate all movies positively.
#' 
#' # Predicting movie ratings
#' 
#' The goal of this project is to generate a recommender system; i.e., a model that will predict the rating users might give to a movie they have never watched. This problem is typically represented in the form of a sparse matrix. In the output table shown below, each row represents a user, each column represents a movie, and each cell is the rating given to a movie by a user. There are many blank cells, as it is impossible for all users to watch all the movies.
#' 
## ------------------------------------------------------------------------------
users <- c(1, 2, 3, 4, 5, "...")
Movie1 <- c(0.5, NA, NA, 1, 4, "...")
Movie2 <- c(NA, 2, 4, NA, 3, "...")
Movie3 <- c(2, NA, 5, 1, 2, "...")
tibble(users, Movie1, Movie2, Movie3)

#' 
#' The goal of a recommender system is to fill those blanks.
#' 
#' ## Methods
#' 
#' To generate a recommender system, we will use the R package recosystem. Recosystem uses matrix factorization to approximate the whole rating matrix using the product of two matrices of lower dimensions. The process of solving the matrices corresponds to model training, and the selection of penalty parameters corresponds to parameter tuning.
#' 
#' The Recosysyem package provides several user-friendly R functions to simplify data processing and model building.
#' 
#' Using the recosystem package is quite simple. The process for obtaining a recommender model involves the following steps:
#' 
#' -   Calling `Reco()` to create a model object that will contain the training data, the tuning parameters, the matrix factorization model, and the predictions.
#' 
#' -   Specifying the data source, either from a data file or from R objects in memory. In our case,, we used data in memory, as the training and testing data are stored in the `edx` and `final_holdout_test objects`, respectively. Both the train and predict functions of recosystem require vectors holding a user index, an item index, and the ratings.
#' 
#' -   Select tuning parameters. The function tune() will perform 5-fold cross-validation by default, unless a different value is introduced in the `nfold` parameter. For this project, we used the tuning parameters recommended in the recosystem vignette (<https://examples.rpkg.net/package/recosystem>).
#' 
#' -   Train the model by calling the \$train() method with a different number of iterations.
#' 
#' -   Generate the predictions.
#' 
#' -   Calculate the RMSE to evaluate the model's performance.
#' 
#' ### Creation of recosystem objects and parameter tuning
#' 
#' Running all the tuning parameters in the code chunk below may take a while, depending on the system.
#' 
## ----cache=TRUE----------------------------------------------------------------
# Create a model object `r`

r = Reco()

# Specify the data sources
  # Vectors containing the training data
user_index_train <- edx$userId
item_index_train <- edx$movieId
rating_train <- edx$rating

  # Vectors containing the testing data
user_index_test<- final_holdout_test$userId
item_index_test<- final_holdout_test$movieId
rating_test <- final_holdout_test$rating

# Load data into memory in the format required by the `r` object
train_set = data_memory(user_index_train, item_index_train, rating_train)
test_set  = data_memory(user_index_test, item_index_test)


set.seed(123) # This is a randomized algorithm

# Cross-validation and tuning on the training data
  # tune() uses cross-validation to tune the model's parameters;
  # unless it is specified, the default will be 5-fold cross-validation
opts <- r$tune(train_set, opts = list( # store tuning parameters in an R object
  dim = c(10L, 20L), # number of latent factors
  costp_l1 = c(0, 0.1), # L1 regularization cost for user factors
  costp_l2 = c(0.01, 0.1), # L2 regularization cost for user factors
  costq_l1 = c(0, 0.1), # L1 regularization cost for item factors
  costq_l2 = c(0.01, 0.1), # L2 regularization cost for item factors
  lrate = c(0.01, 0.1), # learning rate; the step size in gradient descent 
  nthread = 5, # number of parallel processes to 
  niter = 10)) # number of iterations


#' 
#' ## Results
#' 
#' After tuning, the parameters resulting in the best model are stored in the `opts$min` object, which can be used for training the model.
#' 
#' The performance of the training process depends on the number of attempts (iterations) the model is allowed to make to reduce RMSE.
#' 
#' After obtaining the best tuning parameters, we trained the model using an increasing number of iterations.
#' 
#' ### Model training
#' 
## ----message=FALSE, cache=TRUE-------------------------------------------------
set.seed(333) # This is a randomized algorithm
r$train(train_set, opts = c(opts$min, # best tuning parameters
                            nthread = 1,# number of parallel processes
                            niter = 5, # number of iterations
                            verbose = F))
pred_5iter = r$predict(test_set, out_memory())

#' 
## ----cache=TRUE----------------------------------------------------------------
set.seed(333) # This is a randomized algorithm
r$train(train_set, opts = c(opts$min, # best tuning parameters
                            nthread = 1,# number of parallel processes
                            niter = 10, # number of iterations
                            verbose = F))
pred_10iter = r$predict(test_set, out_memory()) # saves the output to memmory


#' 
## ----cache=TRUE----------------------------------------------------------------
set.seed(333) # This is a randomized algorithm
r$train(train_set, opts = c(opts$min, # best tuning parameters
                            nthread = 1,# number of parallel processes
                            niter = 15, # number of iterations
                            verbose = F))
pred_15iter = r$predict(test_set, out_memory()) # saves the output to memmory


#' 
## ----cache=TRUE----------------------------------------------------------------
set.seed(333) # This is a randomized algorithm
r$train(train_set, opts = c(opts$min, # best tuning parameters
                            nthread = 1,# number of parallel processes
                            niter = 20, # number of iterations
                            verbose = F))
pred_20iter = r$predict(test_set, out_memory()) # saves the output to memmory

#' 
## ----cache=TRUE----------------------------------------------------------------
set.seed(333) # This is a randomized algorithm
r$train(train_set, opts = c(opts$min, # best tuning parameters
                            nthread = 1,# number of parallel processes
                            niter = 30, # number of iterations
                            verbose = F))
pred_30iter = r$predict(test_set, out_memory()) # saves the output to memmory

#' 
## ----cache=TRUE----------------------------------------------------------------
set.seed(333) # This is a randomized algorithm
r$train(train_set, opts = c(opts$min, # best tuning parameters
                            nthread = 1,# number of parallel processes
                            niter = 50, # number of iterations
                            verbose = F))
pred_50iter = r$predict(test_set, out_memory()) # saves the output to memmory

#' 
## ----cache=TRUE----------------------------------------------------------------
set.seed(333) # This is a randomized algorithm
r$train(train_set, opts = c(opts$min, # best tuning parameters
                            nthread = 1,# number of parallel processes
                            niter = 100, # number of iterations
                            verbose = F))
pred_100iter = r$predict(test_set, out_memory()) # saves the output to memmory

#' 
#' ### Generation of base predictions and comparison with those obtained by matrix factorization
#' 
#' Two of the simplest methods to generate rating predictions would be:
#' 
#' -   random guessing
#' 
#' -   using the mean rating as predictions
#' 
#' These base predictions can be used to compare against the predictions obtained through recosystem.
#' 
#' We created a dataframe containing all the predictions from the training models with different numbers of iterations and two extra columns with the mean and random ratings.
#' 
## ----cache=TRUE----------------------------------------------------------------

preds_vs_actual <- tibble(pred_5iter, pred_10iter, pred_15iter, pred_20iter, 
                          pred_30iter, pred_50iter, pred_100iter)

preds_vs_actual$random <- runif(n = nrow(final_holdout_test), min = 1, max = 5)
preds_vs_actual$mean <- mean(edx$rating)
  
preds_vs_actual<- preds_vs_actual %>% setNames(c("iter_5", "iter_10", "iter_15", 
                            "iter_20", "iter_30", "iter_50", "iter_100",
                            "random_guessing",
                            "mean_rating"))

#' 
#' Next, we calculated the RMSE values for all the predictions.
#' 
## ----cache=TRUE----------------------------------------------------------------
# Calculate all RMSE values
RMSE_vals <- map_dbl(preds_vs_actual, .f = ~ sqrt(mean((.x - final_holdout_test$rating)^2)))

RMSE_vals %>% as.list()

#' 
#' As shown in the output above, the RMSE value obtained by random guessing doubled the highest RMSE value (iter_5, five iterations) obtained using predictions from matrix factorization. The RMSE value obtained using the mean rating was also considerably higher than the highest RMSE value (iter_5, five iterations) obtained from matrix factorization. Next, we plotted the number of iterations vs. the RMSE values obtained by matrix factorization with different numbers of iterations.
#' 
## ----cache=TRUE----------------------------------------------------------------
# Generate a dataframe
recosystem_rmses <- RMSE_vals[1:7] # RMSE values from different iterations
number_iterations <- c(5, 10, 15, 20, 30, 50, 100) # for plotting
iter_rmse <- tibble("Iterations" = number_iterations, "RMSE" = recosystem_rmses)

#' 
## ----echo=TRUE, cache=TRUE-----------------------------------------------------

ggplot(iter_rmse, aes(x = Iterations, y = RMSE)) +
  geom_point(alpha = 0.8, color = "cadetblue3", size = 5) +
  labs( # add labels
    x = "Number of iterations",
    y = "RMSE",
    title = "Figure 8. Number of iterations vs RMSE")

#' 
#' Figure 8 shows that 15 iterations are enough to lower the RMSE value considerably; a higher number of iterations only slightly reduces the RMSE.
#' 
#' ### Final model and RMSE calculation
#' 
#' It is worth mentioning that, once the tuning parameters are set, generating a model with many iterations is not computationally expensive; thus, selecting a model with 50 iterations (instead of one with 15-25 iterations, which also yield a low RMSE value) seems reasonable. Moreover, in case we needed to use a higher number of iterations and wanted to speed up the process through parallel processing, within `train()`'s `opts,`we could set the `nthread` parameter \> 1.
#' 
#' Using the predictions from the model with 50 iterations from the previous section we calculated the final RMSE value, as shown in the output below:
#' 
## ----cache=TRUE----------------------------------------------------------------
final_RMSE <-  sqrt(mean((pred_50iter - final_holdout_test$rating)^2))
final_RMSE

#' 
#' # Conclusions and future work
#' 
#' -   The recosystem package is a user-friendly package that quickly performs matrix factorization in the context of recommender systems.
#' 
#' -   The main advantages of recosystem are:
#' 
#'     -   It does not require writing much code
#' 
#'     -   It does not require a sparse matrix as an input, as it can be automatically generated from vectors in existing dataframes.
#' 
#'     -   It performs cross-validation (5-fold) by default.
#' 
#'     -   It offers several tuning parameters with sensible defaults.
#' 
#' -   During the training step, the number of iterations has a big influence on the resulting RMSE value. In our case, the RMSE value tended to stabilize after 25-30 iterations.
#' 
#' -   In our case, the lowest RMSE value was obtained with 50 iterations.
#' 
#' -   The RMSE values obtained using random guessing or the mean rating as predictions were considerably higher than the highest value obtained through matrix factorization.
#' 
#' -   Future work might involve the creation of predictive models that take into account the features of each movie; i.e., the release year and the genre.
#' 
#' # References
#' 
#' Packages
#' 
#' -   ggthemes (version 5.1.0; Arnold J, 2024)
#' -   future (version 1.67.0; Bengtsson H, 2021)
#' -   lubridate (version 1.9.4; Grolemund G, Wickham H, 2011)
#' -   caret (version 7.0.1; Kuhn, Max, 2008)
#' -   report (version 0.6.2; Makowski D et al., 2023)
#' -   tibble (version 3.3.0; Müller K, Wickham H, 2025)
#' -   recosystem (version 0.5.1; Qiu Y et al., 2023)
#' -   R (version 4.5.0; R Core Team, 2025)
#' -   formattable (version 0.2.1; Ren K, Russell K, 2021)
#' -   lattice (version 0.22.7; Sarkar D, 2008)
#' -   furrr (version 0.3.1; Vaughan D, Dancho M, 2022)
#' -   ggplot2 (version 4.0.0; Wickham H, 2016)
#' -   forcats (version 1.0.0; Wickham H, 2023)
#' -   stringr (version 1.5.2; Wickham H, 2025)
#' -   tidyverse (version 2.0.0; Wickham H et al., 2019)
#' -   dplyr (version 1.1.4; Wickham H et al., 2023)
#' -   purrr (version 1.1.0; Wickham H, Henry L, 2025)
#' -   readr (version 2.1.5; Wickham H et al., 2024)
#' -   tidyr (version 1.3.1; Wickham H et al., 2024)
#' 
#' Boks and articles
#' 
#' GroupLens. MovieLens [Internet]. GroupLens. 2019. Available from: <https://grouplens.org/datasets/movielens/>
#' 
#' Irizarry RA. Introduction to Data Science [Internet]. Harvard.edu. 2024. Available from: <https://rafalab.dfci.harvard.edu/dsbook/>
#' 
#' Package “recosystem” reference manual [Internet]. R-universe.dev. 2025 [cited 2025 Dec 9]. Available from: <https://cran.r-universe.dev/recosystem/doc/manual.html>
#' 
#' Cortes D. recosystem: Recommender System Using Parallel Matrix Factorization [Internet]. Rdrr.io. 2023 [cited 2025 Dec 9]. Available from: <https://rdrr.io/cran/recosystem/f/inst/doc/introduction.Rmd>
