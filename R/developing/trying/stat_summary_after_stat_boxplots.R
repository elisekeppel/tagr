# Also in R helpers folder

# facet by crep and months grouped -- colour  split.lon
ss %>% 
  mutate(loc.depid.ordered = paste(crep30, months.grp, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = split.lon))+
  geom_boxplot()+
  facet_wrap(crep30~months.grp, 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_boxplot(
    # data = time_data,
    geom = "text",
    aes(
      label = after_stat(x),
      x = time,
      y = stage(y.var, after_stat = 0),
      group = paste(time.group, col.group)
    ),
    vjust = 0,
    position = position_dodge2(.75)
  ) 

table(ss$year)    
ss2 <- ss %>% filter(month==8)
ggplot() +
  facet_grid(crep30 ~ .) +
  geom_boxplot(data = ss, aes(
    x = loc.depid,
    y = prop_in_depth20_in_hr_bin,
    fill = split.lon,
    # group = paste(split.lon, year)
  )) +
  # geom_vline(xintercept = break.time) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  scale_color_manual(values = "black", guide = "none")


ggplot() +
  facet_grid(crep30 ~ .) +
  geom_boxplot(data = ss, aes(
    x = loc.depid,
    y = prop_in_depth20_in_hr_bin,
    fill = split.lon,
    # group = paste(split.lon, year)
  )) +
  # geom_vline(xintercept = break.time) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  scale_color_manual(values = "black", guide = "none") +
  stat_boxplot(
    data = ss,
    geom = "text",
    aes(
      label = after_stat(count),
      x = loc.depid,
      # y = stage(prop_in_depth20_in_hr_bin, after_stat = 0),
      y=0, # same as stage
      # group = paste(split.lon)
    ),
    vjust = 0,
    position = position_dodge2(.75)
  ) 

give.n <- function(x){
  return(c(y = median(x)*1.05, label = length(x))) 
  # experiment with the multiplier to find the perfect position
}
mean.n <- function(x){
  return(c(y = median(x)*0.97, label = round(mean(x),2))) 
  # experiment with the multiplier to find the perfect position
}

tx <- aggregate(cbind(depid, hr_bin)~crep30+loc.depid + split.lon, ss, n_distinct)

ss.stat <- ss %>% dplyr::select(depid, hr_bin, crep30,
                                # year,month, month_abb, months.grp,
                                depth_bin20,
                                # loc.depid, months.grp, split.lon, 
                                prop_in_depth20_in_hr_bin
                                ) %>% 
  distinct()
ggplot(data = ss2, 
       aes(
         x = loc.depid,
         y = prop_in_depth20_in_hr_bin)) +
  # facet_grid(crep30 ~ .) +
  geom_boxplot(aes(
    fill = split.lon
    # group = paste(split.lon, year)
  )) +
  # geom_vline(xintercept = break.time) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  scale_color_manual(values = "black", guide = "none") +
  # stat_summary(fun.data = give.n, geom = "text", fun.y = median)
  stat_summary(fun.data =  ~data.frame(y = 0, label = after_stat(length(.))), geom = "text")
# stat_summary(fun.data = mean.n, geom = "text", fun.y = mean, colour = "red")

################################################


# ss %>% 
#   ggplot(aes(x = split.lon,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot() +
#   stat_boxplot(geom = "text", aes(y = 0, label = after_stat(count)))
#   # facet_wrap(.~crep30)

tx <- aggregate(cbind(depid, hr_bin)~crep30+split.lon, ss, n_distinct)
# geom_text(data = tx, aes(x = split.lon, y=105,label = depid), colour = "blue")+
# geom_text(data = tx, aes(x = split.lon, y=-2,label = hr_bin), colour = "red")+

ss %>% 
  # group_by(split.lon) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>%
  ggplot() +
  geom_boxplot(aes(x = split.lon,  y = prop_in_depth20_in_hr_bin), notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(x = split.lon, y=stage(prop_in_depth20_in_hr_bin, after_stat = 100),
                   label = paste(after_stat(y), "hrs")),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    # fun = unique,
    # fun.data = function(x){n_distinct(ss[which(ss$split.lon==x),]$loc.depid)},
    fun.data = function(x){
      # print(x)
      aesDF <- parent.frame()$df
      # print(names(aesDF)) # returns input aesthetic vectors: "x", "y", "group", and "wt"
      # pnt <- data.frame(y= n_distinct(ss[which(ss$split.lon==x),]$loc.depid) )
      x <- n_distinct(aesDF$loc.depid)
      print(x)
      x
    },
    
    aes(x=split.lon,
        y=stage(prop_in_depth20_in_hr_bin, after_stat=0),
        loc.depid = loc.depid,
        # aes(y=stage(loc.depid, after_stat(y)),
        label = after_stat(y)
        # group = split.lon
    ),
    colour = "blue"
  )
so.summary <- function(z) {
  print(z)
  data.frame(sales=median(z$sales), revenue=median(z$revenue))}
so.mean.weight <- function(x, wt){ sum(x*wt)/sum(wt) }

ggplot(so.example) + 
  geom_point(aes(x=sales, y=revenue)) + 
  stat_summary(
    aes(x= so.mean.weight(sales, weight), y= revenue, wt= weight) 
    , fun.data= so.summary
    , geom= 'point'
    , color= 'darkgreen'
    , size= 2
  )

stat_summary(
  geom = "text",
  # geom = "point", 
  fun = 
    function(x) {
      n_distinct(ss[which(ss$split.lon == x),]$loc.depid)
    },
  aes(
    y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
    label = after_stat(y)), 
  colour = "blue"
)
fun.data = ~data.frame(y=0, label = n_distinct(ss[["depid"]])))
aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
    label = after_stat(y), group = interaction(depid, split.lon)), colour = "blue")
# label = n_distinct(depid), group = split.lon)) # all depids = 36
# aes(y = stage(prop_in_depth20_in_hr_bin, after_stat = 0),
#     label = after_stat(y)))
# label = stage(n_distinct, after_scale = 0)))
, aes(groups = depid)
# geom_text(data = ss, aes(x=split.lon, y = 100), label = n_distinct(depid))
# fun = length, geom = "text", aes(label = after_stat(length))) +
# stat_boxplot(geom = "text", aes(y = 0, label = "x")) +

facet_wrap(.~crep30)


Got it — you want to use stat_summary() in ggplot2 to display the count of distinct values in a grouping variable different from the x-axis variable on a boxplot.
Here’s a complete, runnable R example that does exactly that.

R# Load required library
library(ggplot2)
library(dplyr)

# Example dataset
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 5),
  category = sample(c("X", "Y", "Z"), 15, replace = TRUE),
  value = rnorm(15, mean = 10, sd = 3)
)

# Function to compute distinct counts of 'category' per 'group'
distinct_count <- function(x, group_var, data) {
  grp <- unique(data[[group_var]][data$value %in% x])
  return(length(unique(grp)))
}

# Precompute distinct counts per group
counts_df <- df %>%
  group_by(group) %>%
  summarise(distinct_cat = n_distinct(category), .groups = "drop")

# Plot with stat_summary to add counts
ggplot(df, aes(x = group, y = value)) +
  geom_boxplot() +
  stat_summary(
    fun = function(y) { return(NA) }, # placeholder, we only use label
    geom = "text",
    aes(label = counts_df$distinct_cat),
    vjust = -0.5
  ) +
  labs(
    title = "Boxplot with Distinct Category Counts per Group",
    subtitle = "Count of distinct 'category' values shown above each box",
    y = "Value",
    x = "Group"
  )


How it works:
  
  counts_df is computed using dplyr::n_distinct() to get the number of unique category values per group.
stat_summary() is used with geom = "text" to place the counts above each box.
The fun argument returns NA because we’re not summarizing y — we’re just placing labels.
The aes(label = counts_df$distinct_cat) maps the precomputed counts to the text labels.


✅ Advantages of this approach

Works even if the distinct variable is not the x-axis variable.
Keeps the boxplot clean while adding extra information.
Fully compatible with grouped data.


If you want, I can also show you a pure stat_summary() without precomputing counts by using ..data.. inside a custom function so it’s computed on the fly.
Do you want me to give you that dynamic version?
  
  ###################################
# Load required packages
library(ggplot2)
library(dplyr)

# Example dataset
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 5),
  category = sample(letters[1:6], 15, replace = TRUE), # variable for distinct count
  value = rnorm(15)
)

# Compute distinct counts per group
distinct_counts <- ss %>%
  group_by(crep30) %>%
  summarise(distinct_cat = n_distinct(depid), .groups = "drop")

# Merge counts back to original data for plotting
df <- ss %>%
  # left_join(distinct_counts, by = "crep30")
  group_by(crep30) %>%
  mutate(count_depids = n_distinct(loc.depid), .groups = "drop")
df
# Create boxplot with stat_summary to annotate counts
ggplot(df, aes(x = loc.depid, y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot() +
  stat_summary(
    # aes(label = count_depids),
    aes(label = after_stat(n_distinct)),
    fun = function(z) { mean(z) }, # position vertically at mean
    geom = "text",
    vjust = -0.5
  ) +
  labs(
    title = "Boxplot with Count of Distinct 'category' per Group",
    subtitle = "Numbers above boxes show distinct category counts"
  ) #+
facet_wrap(.~crep30)
####################################
library(ggplot2)

# Example dataset
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 5),
  category = sample(letters[1:4], 15, replace = TRUE), # variable for distinct count
  value = rnorm(15)
)

# Boxplot with distinct count labels using stat_summary only
ggplot(df, aes(x = group, y = value)) +
  geom_boxplot() +
  stat_summary(
    aes(
      label = after_stat(length(unique(category)))  # distinct count of 'category'
    ),
    fun = function(z) mean(z),  # vertical position (mean of y-values)
    geom = "text",
    vjust = -0.5
  ) +
  labs(
    title = "Boxplot with Distinct 'category' Count per Group",
    subtitle = "Computed directly inside stat_summary()"
  )
###############################################
library(ggplot2)

# Example dataset
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 5),
  category = sample(letters[1:4], 15, replace = TRUE), # variable for distinct count
  value = rnorm(15)
)

# Boxplot with distinct count labels without precomputing
ggplot(df, aes(x = group, y = value)) +
  geom_boxplot() +
  stat_summary(
    aes(
      label = after_stat(length(unique(.data$category)))  # distinct count
    ),
    fun.data = function(y, x, category, ...) {
      data.frame(
        y = max(y) + 0.2,  # place above the box
        label = length(unique(category))
      )
    },
    geom = "text"
  ) +
  labs(
    title = "Boxplot with Distinct 'category' Count per Group",
    subtitle = "Count computed directly inside stat_summary()"
  )
########################################################
library(ggplot2)

# Example dataset
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 5),
  category = sample(letters[1:4], 15, replace = TRUE), # variable for distinct count
  value = rnorm(15)
)

# Boxplot with distinct count labels at fixed y = 0
ggplot(df, aes(x = group, y = value)) +
  geom_boxplot() +
  stat_summary(
    fun.data = function(y, x, category, ...) {
      data.frame(
        y = 0,  # fixed vertical position
        label = length(unique(category))
      )
    },
    geom = "text"
  ) +
  labs(
    title = "Boxplot with Distinct 'category' Count per Group",
    subtitle = "Labels placed at fixed y = 0"
  )
#############################
library(ggplot2)

# Example dataset
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 5),
  category = sample(letters[1:4], 15, replace = TRUE), # variable for distinct count
  value = rnorm(15)
)

# Boxplot with distinct count labels at fixed y = 0
ggplot(df, aes(x = group, y = value)) +
  geom_boxplot() +
  stat_summary(
    data = df,  # ensure category is available
    aes(label = ..label..),  # use computed label
    fun.data = function(y, x, ...) {
      # 'x' here is actually the group index, so we use the data argument instead
      # We'll compute counts manually per group
      NULL  # placeholder, we'll override below
    },
    geom = "text"
  )
############################


count_distinct_fun <- function(x) {
  n_distinct <- length(unique(x))
  data.frame(
    y = max(x, na.rm = TRUE) + 1,  # position above the box
    label = paste0("n=", n_distinct(x[[category]]))
  )
}
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 10),
  category = rep(c("a", "b", "c","d","e"), each = 6),
  value = c(
    sample(1:5, 10, replace = TRUE),  # group A
    sample(1:8, 10, replace = TRUE),  # group B
    sample(1:3, 10, replace = TRUE)   # group C
  )
)
# Plot with boxplot and distinct count labels
ggplot(df, aes(x = group, y = value)) +
  geom_boxplot() +
  stat_summary(
    fun.data = count_distinct_fun,
    geom = "text",
    color = "blue",
    size = 4
  ) +
  labs(title = "Boxplot with Count of Distinct Values per Group")
######################################################################################
# Function to compute distinct counts of 'category' per 'group'
distinct_count <- function(x, group_var, data) {
  grp <- unique(data[[group_var]][data$value %in% x])
  return(length(unique(grp)))
}

# Precompute distinct counts per group
counts_df <- ss %>%
  group_by(crep30) %>%
  summarise(distinct_cat = n_distinct(depid), .groups = "drop")

# Plot with stat_summary to add counts
ggplot(ss, aes(x = crep30, y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot() +
  stat_summary(
    fun = function(y) { return(NA) }, # placeholder, we only use label
    geom = "text",
    aes(label = counts_df$distinct_cat),
    vjust = -0.5
  ) +
  labs(
    title = "Boxplot with Distinct Category Counts per Group",
    subtitle = "Count of distinct 'category' values shown above each box",
    y = "Value",
    x = "Group"
  )

# count_distinct_fun <- function(x) {
#   n_distinct <- length(unique(x))
#   data.frame(
#     y = max(x, na.rm = TRUE) + 1,  # position above the box
#     label = paste0("n=", n_distinct)
#   )
# }
# 
# # Plot with boxplot and distinct count labels
# ggplot(df, aes(x = group, y = value)) +
#   geom_boxplot() +
#   stat_summary(
#     fun.data = count_distinct_fun,
#     geom = "text",
#     color = "blue",
#     size = 4
#   ) 
# 
# 
# Got it — you want to use stat_summary() in ggplot2 to display the count of distinct values per group on a boxplot.
# We can do this by writing a custom summary function that:
#   
#   Receives the x and y values for each group.
# Counts unique values (not just total observations).
# Returns a data frame with y (position for the label) and label (text to display).
# 
# Here’s a complete, runnable R example:
#   R# Load required library
# library(ggplot2)
# 
# # Example data
# set.seed(123)
# df <- data.frame(
#   group = rep(c("A", "B", "C"), each = 10),
#   value = c(
#     sample(1:5, 10, replace = TRUE),  # group A
#     sample(1:8, 10, replace = TRUE),  # group B
#     sample(1:3, 10, replace = TRUE)   # group C
#   )
# )
# 
# # Custom function for stat_summary to count distinct values
# count_distinct_fun <- function(x) {
#   n_distinct <- length(unique(x))
#   data.frame(
#     y = max(x, na.rm = TRUE) + 1,  # position above the box
#     label = paste0("n=", n_distinct)
#   )
# }
# 
# # Plot with boxplot and distinct count labels
# ggplot(df, aes(x = group, y = value)) +
#   geom_boxplot() +
#   stat_summary(
#     fun.data = count_distinct_fun,
#     geom = "text",
#     color = "blue",
#     size = 4
#   ) +
#   labs(title = "Boxplot with Count of Distinct Values per Group")
# 
# How it works:
#   
#   count_distinct_fun:
#   
#   Uses length(unique(x)) to count distinct values in each group.
# Places the label 1 unit above the maximum value in that group.
# 
# 
# stat_summary():
#   
#   Calls the function for each group.
# Draws the returned label at the specified y position.
# 
# 
# 
# 
# ✅ Edge cases handled:
#   
#   Works even if there are NA values (they are ignored in max() and unique()).
# Automatically adjusts label position based on group’s max value.
# 
# 
# If you want total counts instead of distinct counts, you could replace
# length(unique(x)) with length(x).
# Do you want me to also show a dplyr + geom_text() alternative that’s more flexible for complex annotations? That would allow more control over label placement.
# 
# # ss %>% 
# #   ggplot(aes(x = split.lon,  y = prop_in_depth20_in_hr_bin)) +
# #   geom_boxplot(notch = T) +
# #   geom_text(
# #     aes(
# #       y = stage(prop_in_depth20_in_hr_bin, after_stat = 0),
# #       label = after_stat(count)
# #     ),
# #     # stat = "count"
# #   ) +
# #   facet_wrap(.~crep30)
# 
# 
# 

# Example data
set.seed(123)
df <- data.frame(
  group_x = rep(c("A", "B", "C"), each = 10),
  group_y = sample(c("cat", "dog", "mouse","horse","banana","chin", "beach"), 30, replace = TRUE),
  value = rnorm(30)
)

# Function to calculate distinct counts within each group
# distinct_count <- function(x, y) {
#   y_vals <- y[seq_along(x)]  # match length of x
#   paste0("n_distinct = ", length(unique(y_vals)))
# }

# Create a boxplot with stat_summary showing distinct counts of group_y per group_x
ggplot(df, aes(x = group_x, y = value)) +
  geom_boxplot() +
  stat_summary(
    fun.data = function(x) {
      # count distinct values in group_y corresponding to x
      # n_dist <- length(unique(df$group_y[df$group_x == unique(df$group_x[df$value %in% x])]))
      n_dist <- length(unique(df$group_y[df$group_x == unique(df$group_x[df$value %in% x])]))
      ymin <- max(x)  # position text above the boxplot
      ymax <- max(x)
      y <- max(x)
      data.frame(y = y, label = paste0("n_dist = ", n_dist))
    },
    geom = "text",
    vjust = -0.5
  ) +
  theme_minimal() +
  labs(title = "Boxplot with Count of Distinct Values in Other Group",
       y = "Value",
       x = "Group X")
######################
# Example dataset
set.seed(123)
df <- data.frame(
  group = rep(c("A", "B", "C"), each = 6),
  category = rep(c("X", "Y"), times = 9),
  value = c(5, 6, 7, 5, 6, 8, 9, 7, 8, 6, 5, 7, 4, 6, 5, 6, 7, 5)
)

# Boxplot with distinct value counts for "category" in each "group"
ggplot(df, aes(x = group, y = value)) +
  geom_boxplot() +
  stat_summary(
    fun = function(x) 0,        # placeholder for y position
    geom = "text",
    aes(label = after_stat),
    vjust = -0.5
  )
########################
# Mean with standard deviation error bars
ggplot(mpg, aes(class, hwy)) +
  # stat_summary(fun = mean, geom = "point", color = "red", size = 3) +
  # stat_summary(fun.data = n_distinct, geom = "point", color = "red", size = 3) +
  # stat_summary(fun.data = n_distinct(manufacturer), geom = "point", color = "red", size = 3) +
  stat_summary(
    # fun = function(x) 0,
    fun = length,
    geom = "text",
    aes(y=0, 
        label = after_stat(y=0)
    ),
    # fun.args = mpg[["manufacturer"]],
    # geom = "point",
    color = "red", size = 3) #

stat_summary(fun.data = mean_sdl, fun.args = list(mult = 1), 
             geom = "errorbar", width = 0.2)
#################################
###############################

ss %>% 
  # group_by(split.lon) %>% mutate(n.depid = n_distinct(depid)) %>% 
  # ungroup() %>% 
  ggplot(aes(x = split.lon,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = paste(after_stat(y), "hrs")),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    # fun = unique,
    fun = n_distinct,
    aes(y=stage(depid, after_stat = 105),
        label = after_stat(paste(y, "deps")),
        # group = split.lon
    ), 
    colour = "blue"
  )

#################
# WORKS!
###################

ss %>% group_by(split.lon) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = split.lon,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = paste(after_stat(y), "hrs")),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = paste(after_stat(y), "deps")), 
    colour = "blue"
  )

#################################################
set.seed(0)
so.example <- data.frame(
  sampleID=rep(1:15)
  , sales=runif(15, 0, 1)*1000
  , revenue=runif(15, 0, 1)*10000
)


so.summary <- function(z) {
  print(z)
  data.frame(sales=median(z$sales), revenue=median(z$revenue))
}
test <- so.summary(so.example)

ggplot(so.example, aes(x=sales, y=revenue)) + 
  geom_point() +
  stat_summary(fun.data=so.summary, geom='point', color='red')
# no summary pt plotted

ggplot(so.example) + 
  geom_point(aes(x=sales, y=revenue)) + 
  stat_summary(aes(x= sales, y= revenue), fun.y= median, geom= 'point', color= 'red')
# all points are red, no summary pt

ggplot(so.example) + 
  geom_point(aes(x=sales, y=revenue)) + 
  stat_summary(aes(x= median(sales), y= revenue), fun.y= median, geom= 'point', color= 'red')
# one red summary pt

# Source - https://stackoverflow.com/a
# Posted by autorobin, modified by community. See post 'Timeline' for change history
# Retrieved 2026-01-14, License - CC BY-SA 4.0

set.seed(0)
so.example <- data.frame(
  sampleID=rep(1:15)
  , sales=runif(15, 0, 1)*1000
  , revenue=runif(15, 0, 1)*10000
  , weight= runif(15, 0, 1)
)

so.mean.weight <- function(x, wt){ sum(x*wt)/sum(wt) }

# Source - https://stackoverflow.com/a
# Posted by autorobin, modified by community. See post 'Timeline' for change history
# Retrieved 2026-01-14, License - CC BY-SA 4.0

ggplot(so.example) + 
  geom_point(aes(x=sales, y=revenue)) + 
  stat_summary(
    aes(x= so.mean.weight(sales, weight), y= revenue, wt= weight) 
    , fun.data= so.summary
    , geom= 'point'
    , color= 'darkgreen'
    , size= 2
  )

# Source - https://stackoverflow.com/a
# Posted by autorobin, modified by community. See post 'Timeline' for change history
# Retrieved 2026-01-14, License - CC BY-SA 4.0

so.summary <- function(z) {
  # Grab aesthetic DF
  aesDF <- parent.frame()$df
  print(names(aesDF)) # returns input aesthetic vectors: "x", "y", "group", and "wt"
  pnt <- data.frame(y= so.mean.weight(z, aesDF$wt ) )
  print(pnt)
  pnt
}

##############################################
# label with order
ss %>% 
  ggplot(aes(x = split.lon,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  # geom_text(data = tx, aes(x = split.lon, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = split.lon, y=-2,label = hr_bin), colour = "red")+
  # stat_boxplot(geom = "text", 
  geom_text(
    aes(y = 0, label = after_stat(x)),
    #     aes(
    # y=0,
    #             # y = stage(prop_in_depth20_in_hr_bin, after_stat = 0),
    #       label = after_stat(count)
    #     ),
    # stat = "count"
  ) +
  facet_wrap(.~crep30)
