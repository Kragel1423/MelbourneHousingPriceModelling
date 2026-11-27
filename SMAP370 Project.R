#Spatial Models R Code Stuff:

#Read the house price dataset.
set.seed(8645668)
houseprices <- read.csv("MELBOURNE_HOUSE_PRICES_LESS(in).csv", stringsAsFactors = FALSE)

#Structure information to check if read correctly
head(houseprices)
str(houseprices)
names(houseprices)

#postcode is not pure numeric, its an identifier
houseprices$Postcode <- as.character(houseprices$Postcode)

#Constructing the temporal model
head(houseprices$Date)
class(houseprices$Date)

#Convert Date into an R Variable
houseprices$DateParsed <- as.Date(
  houseprices$Date,
  tryFormats = c(
    "%d/%m/%Y",
    "%d-%m-%Y",
    "%Y-%m-%d",
    "%Y/%m/%d"
  )
)

#Check dates are converted

head(houseprices[, c("Date", "DateParsed")])

sum(is.na(houseprices$DateParsed))

#Create first day for corresponding month
houseprices$MonthDate <- as.Date(
  format(houseprices$DateParsed, "%Y-%m-01")
)

#Earliest month in dataset.
first_month <- min(houseprices$MonthDate, na.rm = TRUE)

first_month


#Year and month of earliest observation
first_year <- as.integer(
  format(first_month, "%Y")
)

first_month_number <- as.integer(
  format(first_month, "%m")
)


#Create sequential month number
#earliest is month = 1,
houseprices$Month <- 
  (as.integer(format(houseprices$MonthDate, "%Y"))
    - first_year) * 12 + (
      as.integer(format(houseprices$MonthDate, "%m")) 
      - first_month_number
    ) + 1


#Month Look up
month_lookup <- unique(houseprices[, c(
  "Month", "MonthDate"
)])

month_lookup <- month_lookup[
  order(month_lookup$Month),
]

#Readable month label.
month_lookup$MonthLabel <- format(
  month_lookup$MonthDate,
  "%b %Y"
)

month_lookup



#Checks
summary(houseprices$DateParsed)
summary(houseprices$Month)

#no of observations in each month
table(houseprices$Month)

min(houseprices$DateParsed, na.rm = TRUE)

max(houseprices$DateParsed, na.rm = TRUE)

range(houseprices$Month, na.rm = TRUE)




#Some columns do not contain a house price, so its best to separate them
#Might be used for prediction later.
houseprices_label <- houseprices[!is.na(houseprices$Price),]

houseprices_nolabel <- houseprices[is.na(houseprices$Price),]

table(is.na(houseprices$Price))
table(is.na(houseprices$Propertycount))

#Mapping:
#install.packages("sf")
library(sf)

pcmeans <- aggregate(Price ~ Postcode,
                     data = houseprices_label,
                     FUN = mean)

names(pcmeans)[2] <- "MeanPrice"

#Convert postcode to text:
pcmeans$Postcode <- as.character(pcmeans$Postcode)


#Results
head(pcmeans)
nrow(pcmeans)

#Read the shape files to format it correctly.
shp_files <- list.files("spatial", 
                        pattern = "\\.shp$",
                        full.names = TRUE,
                        ignore.case = TRUE)
shp_files


#Read postcode polygons.
pcshape <- st_read(shp_files[1], quiet = TRUE)

names(pcshape)
head(pcshape)


#Columns of shapefile
#Gets the columns of the postcode names
#So we can use the psotcode as the common identifier to link the two datasets together
pccolumn <- grep("^POSTCODE$",
                 names(pcshape),
                 ignore.case = TRUE,
                 value = TRUE)

pccolumn


#Create common postcode column in the spatial dataset.
pcshape$Postcode <- as.character(pcshape[[pccolumn]])

#Remove spaces that can interfere with matching
pcshape$Postcode <- trimws(pcshape$Postcode)
pcmeans$Postcode <- trimws(pcmeans$Postcode)

#Calculate log mean price
pcmeans$LogMeanPrice <- log(pcmeans$MeanPrice)

#Match each polygon to its postcode mean price
match_index <- match(pcshape$Postcode,
                     pcmeans$Postcode)

pcshape$MeanPrice <- pcmeans$MeanPrice[match_index]
pcshape$LogMeanPrice <- pcmeans$LogMeanPrice[match_index]


#All postcodes that appear anywhere in the housing dataset, including ones where price is missing.
all_postcodes <- unique(
  as.character(houseprices$Postcode)
)

#Keep all postcode polygons represented in the dataset, 
#even when there is no observed Price.
melbourne_shape <- pcshape[
  pcshape$Postcode %in% all_postcodes,]

melbourne_shape[
  is.na(melbourne_shape$MeanPrice),
  c("Postcode", "MeanPrice")
]

sum(is.na(melbourne_shape$MeanPrice))

#Check the result
nrow(melbourne_shape)
head(melbourne_shape)
summary(melbourne_shape$MeanPrice)


#The mapping:
plot(melbourne_shape["LogMeanPrice"], 
     main = "Log Mean House Price by Postcode")

plot(melbourne_shape["MeanPrice"], 
     main = "Mean House Price by Postcode")

#Making sure there is no duplicate polygons for the same postcode
anyDuplicated(melbourne_shape$Postcode)

#install.packages("spdep")
library(spdep)

#To determine which postcodes are neighbours
#This is for the spatial model.
#Queen adjacency since if the corners touch then it still counts as a neighbour.
pc_neighbours <- poly2nb(melbourne_shape,
                         row.names = melbourne_shape$Postcode,
                         queen = TRUE)

summary(pc_neighbours)
#Gets the number of neighbours each postcode has
neighbour_counts <- card(pc_neighbours)

summary(neighbour_counts)

#Ensures that each postcode has atleast one neighbour
which(neighbour_counts == 0)


#We want to fit LogMeanPricei = beta0 + thetai + ei
library(INLA)

#ensures we can reproduce the results/model specifications the same way every single time.
inla.setOption(num.threads = "1:1")
inla.setOption(blas.num.threads = 1)


#Neighbour list needs to be converted into a binary adjacency matrix
pc_adjacency <- nb2mat(pc_neighbours, style = "B", zero.policy = TRUE)

#each postcode a polygon a numeric spatial ID
melbourne_shape$ID <- 1:nrow(melbourne_shape)

#Make a separate dataset for the individual level INLA models
inla_data <- houseprices_label

#Make sure postcode is stored the same way in both datasets.
inla_data$Postcode <- as.character(inla_data$Postcode)
melbourne_shape$Postcode <- as.character(melbourne_shape$Postcode)

#House Type should be treated as a categorical variable
inla_data$Type <- as.factor(inla_data$Type)

#Council Area and Region should be categorical variables
inla_data$CouncilArea <- as.factor(inla_data$CouncilArea)
inla_data$Regionname <- as.factor(inla_data$Regionname)

inla_data$Method <- as.factor(inla_data$Method)


#Match each individual property to its postcode spatial ID
postcode_match <- match(inla_data$Postcode, melbourne_shape$Postcode)

#Ensures postcode level spatial dependence
inla_data$ID <- melbourne_shape$ID[postcode_match]
#Since ID will be the same since they are both the same postcode.

sum(is.na(inla_data$ID))

model_data <- inla_data[
  complete.cases(inla_data[, c("Price", "Rooms",
                               "Type", "Distance", "CouncilArea", "Regionname", "Propertycount" , "ID", "Month", "Method")]),
]

nrow(model_data)

head(model_data[, c("Price", "Rooms",
                    "Type", "Distance", "Postcode", "ID", "Date", "DateParsed", "Month")])

#Box plot of rooms to check for outliers.
boxplot(model_data$Rooms, 
        main = "Boxplot of Number of Rooms",
        ylab = "Number of Rooms")

#Find the Rooms values that are considered outliers by the boxplot.
rooms_outliers <- boxplot.stats(model_data$Rooms)$out

#See which values were classified as outliers
rooms_outliers
unique(rooms_outliers)

#See how many observations will be removed.
sum(model_data$Rooms %in% rooms_outliers)

#Remove observations with outlying Rooms values.
model_data <- model_data[!(model_data$Rooms %in% rooms_outliers),]

#Check Rooms after removing the outliers.
summary(model_data$Rooms)
table(model_data$Rooms)

boxplot(model_data$Rooms,
        main = "Boxplot of Number of Rooms After Removing Outliers",
        ylab = "Number of Rooms")

#Exploring the relationship between Rooms and other variables
#Basic summaries:
summary(model_data$Rooms)
table(model_data$Rooms)

#For gamma, check that all house prices are positive.
summary(model_data$Price)
sum(model_data$Price <= 0)

#For gaussian log price:
model_data$LogPrice <- log(model_data$Price)
summary(model_data$LogPrice)

summary(model_data$Rooms)
sum(model_data$Rooms <= 0)

#Extra sanity checks for the council area and region name
summary(model_data$CouncilArea)
table(model_data$CouncilArea)

summary(model_data$Regionname)
table(model_data$Regionname)

levels(model_data$CouncilArea)
levels(model_data$Regionname)

#Check how many properties are observed in each month
monthly_counts <- as.data.frame(table(model_data$Month))

names(monthly_counts) <- c("Month", "NumberOfProperties")

monthly_counts






















#Exploratory Data analysis
#
#
#
#
#
#
#
#
#
#

library(ggplot2)

#Separate copy so changes dont affect the model_data
eda_data <- model_data

#readable property labels for plots.
eda_data$TypeLabel <- factor(
  eda_data$Type, levels = c("h", "t", "u"),
  labels = c("House", "Townhouse", "Unit")
)

#Price Distribution:
price_histogram <- ggplot(
  eda_data, aes(x = Price)
) + geom_histogram(bins = 40
) + scale_x_continuous(
  labels = scales::label_dollar(
    big.mark = ","
  )
) + labs(
  title = "Distribution of House Prices",
  x = "Price",
  y = "Frequency"
) + theme_minimal() + theme(plot.title = element_text(
  hjust = 0.5
))

price_histogram


#Log price distribution:
logprice_histogram <- ggplot(
  eda_data,
  aes(x = LogPrice)
) +
  geom_histogram(
    bins = 40
  ) +
  labs(
    title = "Distribution of Log House Prices",
    x = "Log Price",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

logprice_histogram


#Rooms and Log Price:
#Box plots of logprice for each number of rooms.
rooms_price_plot <- ggplot(
  eda_data, aes(x = factor(Rooms),
                y = LogPrice)
) + geom_boxplot() + 
  labs(
    title = "Log House Price by Number of Rooms",
    x = "Number of Rooms",
    y = "Log Price"
  ) + theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

rooms_price_plot



#Mean Log Price by Rooms
rooms_mean_data <- aggregate(
  LogPrice ~ Rooms,
  data = eda_data,
  FUN = mean
)

rooms_mean_plot <- ggplot(
  rooms_mean_data,
  aes(
    x = Rooms,
    y = LogPrice
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  geom_point(
    size = 3
  ) +
  scale_x_continuous(
    breaks = sort(
      unique(rooms_mean_data$Rooms)
    )
  ) +
  labs(
    title = "Mean Log House Price by Number of Rooms",
    x = "Number of Rooms",
    y = "Mean Log Price"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

rooms_mean_plot


#Distance and Log price:
distance_price_plot <- ggplot(
  eda_data, aes(x = Distance,
                y = LogPrice)
) + geom_point(
  alpha = 0.15,
  size = 0.7
) + geom_smooth(
  se = FALSE,
  linewidth = 1
) + labs(
  title = "Log House Price by Distance from CBD",
  x = "Distance from CBD",
  y = "Log Price"
) + 
  theme_minimal() + 
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

distance_price_plot

#The distance price plot,
#each point is a property, with Distance from CBD (Cntral Business District, the cultural center of city)
#Shows whether or not properties further away from the CBD tend to have systematically different prices, and whether they look linear or curved.


#Property Type and Log Price
type_price_plot <- ggplot(
  eda_data,
  aes(
    x = TypeLabel,
    y = LogPrice
  )
) +
  geom_boxplot() +
  labs(
    title = "Log House Price by Property Type",
    x = "Property Type",
    y = "Log Price"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

type_price_plot

#Price of house by the property type.


#Distance, Type and Log Price
distance_type_plot <- ggplot(
  eda_data,
  aes(
    x = Distance,
    y = LogPrice,
    colour = TypeLabel
  )
) +
  geom_point(
    alpha = 0.1,
    size = 0.7
  ) +
  geom_smooth(
    se = FALSE,
    linewidth = 1
  ) +
  labs(
    title = "Log House Price by Distance and Property Type",
    x = "Distance from CBD",
    y = "Log Price",
    colour = "Property Type"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    ),
    legend.position = "bottom"
  )

distance_type_plot

#Same as before but now includes each house type, so the difference is more obvious


#Council Area and Log Price
council_price_plot <- ggplot(
  eda_data,
  aes(
    x = reorder(
      CouncilArea,
      LogPrice,
      FUN = median
    ),
    y = LogPrice
  )
) +
  geom_boxplot() +
  coord_flip() +
  labs(
    title = "Log House Price by Council Area",
    x = "Council Area",
    y = "Log Price"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

council_price_plot

#Region and Log Price
region_price_plot <- ggplot(
  eda_data,
  aes(
    x = reorder(
      Regionname,
      LogPrice,
      FUN = median
    ),
    y = LogPrice
  )
) +
  geom_boxplot() +
  coord_flip() +
  labs(
    title = "Log House Price by Region",
    x = "Region",
    y = "Log Price"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

region_price_plot


#Property Count and Log Price
propertycount_plot <- ggplot(
  eda_data,
  aes(
    x = Propertycount,
    y = LogPrice
  )
) +
  geom_point(
    alpha = 0.15,
    size = 0.7
  ) +
  geom_smooth(
    se = FALSE,
    linewidth = 1
  ) +
  labs(
    title = "Log House Price by Property Count",
    x = "Property Count",
    y = "Log Price"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

propertycount_plot



#Temporal Exploratory analysis:

#mean LogPrice for each month
monthly_price <- aggregate(
  LogPrice ~ Month,
  data = eda_data,
  FUN = mean
)

#number of obs in each month
monthly_n <- aggregate(
  LogPrice ~ Month,
  data = eda_data,
  FUN = length
)

names(monthly_n)[2] <- "NumberOfProperties"

#Create all calander months, where no obs
temporal_eda <- data.frame(
  Month = 1:max(
    houseprices$Month,
    na.rm = TRUE
  )
)

temporal_eda$MonthDate <- seq(
  min(houseprices$MonthDate,
      na.rm = TRUE),
  by = "month",
  length.out = nrow(temporal_eda)
)


#attach mean prices
temporal_eda <- merge(
  temporal_eda,
  monthly_price,
  by = "Month",
  all.x = TRUE
)


#Attach observation counts
temporal_eda <- merge(
  temporal_eda, monthly_n, by = "Month",
  all.x = TRUE
)

#count zero if no obs in month
temporal_eda$NumberOfProperties[
  is.na(temporal_eda$NumberOfProperties)
] <- 0

#Order it
temporal_eda <- temporal_eda[
  order(temporal_eda$Month),
]

rownames(temporal_eda) <- NULL

temporal_eda

#Mean Log Price through Time by Property Type
monthly_type_price <- aggregate(
  Price ~ MonthDate + TypeLabel,
  data = eda_data,
  FUN = mean
)

#Combined monthly price and observation count plot

#Scale observation counts to display alongside prices
count_scale <- max(monthly_type_price$Price, na.rm = TRUE) /
  max(temporal_eda$NumberOfProperties, na.rm = TRUE)

combined_temporal_plot <- ggplot() +
  
  #Monthly observation counts (bars)
  geom_col(
    data = temporal_eda,
    aes(
      x = MonthDate,
      y = NumberOfProperties * count_scale
    ),
    fill = "grey30",
    alpha = 0.5
  ) +
  
  #Monthly mean prices by property type (lines)
  geom_line(
    data = monthly_type_price,
    aes(
      x = MonthDate,
      y = Price,
      colour = TypeLabel,
      group = TypeLabel
    ),
    linewidth = 0.8
  ) +
  
  geom_point(
    data = monthly_type_price,
    aes(
      x = MonthDate,
      y = Price,
      colour = TypeLabel
    ),
    size = 2
  ) +
  
  scale_x_date(
    date_breaks = "3 months",
    date_labels = "%b %Y"
  ) +
  
  scale_y_continuous(
    name = "Mean Price",
    labels = scales::label_dollar(big.mark = ","),
    sec.axis = sec_axis(
      ~ . / count_scale,
      name = "Number of Properties",
      labels = scales::label_comma()
    )
  ) +
  
  labs(
    title = "Mean Property Price and Observations over Time",
    x = "Month",
    colour = "Property Type"
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

combined_temporal_plot


model_data$TypeIndex <- as.integer(model_data$Type)

#Temporal model comparison:

max_month <- max(model_data$Month)

#Model with linear Month effect
model_time_linear <- inla(
  LogPrice ~
    Rooms + I(Rooms^2) + I(Rooms^3) +
    Rooms * Type +
    Distance * Type +
    Method +
    CouncilArea +
    Regionname +
    Propertycount +
    Month * Type +
    f(ID, model = "besag", graph = pc_adjacency),
  family = "gaussian",
  data = model_data,
  control.predictor = list(compute = TRUE),
  control.compute = list(
    dic = TRUE,
    waic = TRUE,
    cpo = TRUE
  )
)


#Now we try a RW1 Temporal effect
model_time_rw1 <- inla(
  LogPrice ~
    Rooms + I(Rooms^2) + I(Rooms^3) +
    Rooms * Type +
    Distance * Type +
    Method +
    CouncilArea +
    Regionname +
    Propertycount +
    f(Month,
      model = "rw1",
      values = 1:max_month,
      replicate = TypeIndex,
      scale.model = TRUE
    ) +
    f(ID, model = "besag", graph = pc_adjacency),
  family = "gaussian",
  data = model_data,
  control.predictor = list(compute = TRUE),
  control.compute = list(
    dic = TRUE,
    waic = TRUE,
    cpo = TRUE
  )
)

#And RW2 temporal effect:
model_time_rw2 <- inla(
  LogPrice ~
    Rooms + I(Rooms^2) + I(Rooms^3) +
    Rooms * Type +
    Distance * Type +
    Method +
    CouncilArea +
    Regionname +
    Propertycount +
    f(Month, model = "rw2", values = 1:max_month, replicate = TypeIndex, scale.model = TRUE
    ) +
    f(ID, model = "besag", graph = pc_adjacency),
  family = "gaussian",
  data = model_data,
  control.predictor = list(compute = TRUE),
  control.compute = list(
    dic = TRUE,
    waic = TRUE,
    cpo = TRUE
  )
)

#AR(1) temporal effect:
model_time_ar1 <- inla(
  LogPrice ~
    Rooms + I(Rooms^2) + I(Rooms^3) +
    Rooms * Type +
    Distance * Type +
    Method +
    CouncilArea +
    Regionname +
    Propertycount +
    f(Month,
      model = "ar1",
      values = 1:max_month,
      replicate = TypeIndex) +
    f(ID, model = "besag", graph = pc_adjacency),
  family = "gaussian",
  data = model_data,
  control.predictor = list(compute = TRUE),
  control.compute = list(
    dic = TRUE,
    waic = TRUE,
    cpo = TRUE
  )
)


#Comparing the temporal models
temporal_comparison <- data.frame(
  Model = c(
    "Linear Month by Type",
    "RW1 by Type",
    "RW2 by Type",
    "AR1 by Type"
  ),
  
  DIC = c(model_time_linear$dic$dic,
          model_time_rw1$dic$dic,
          model_time_rw2$dic$dic,
          model_time_ar1$dic$dic
  ),
  
  WAIC = c(
    model_time_linear$waic$waic,
    model_time_rw1$waic$waic,
    model_time_rw2$waic$waic,
    model_time_ar1$waic$waic
  ),
  
  CPO = c(-sum(log(model_time_linear$cpo$cpo)), 
          -sum(log(model_time_rw1$cpo$cpo)), 
          -sum(log(model_time_rw2$cpo$cpo)),
          -sum(log(model_time_ar1$cpo$cpo))
  )
)

temporal_comparison

print(temporal_comparison, digits = 12)

#So we can see that RW1 and RW2 are significantly better than the linear term
#But RW1 is the better model by barely beating RW2

#Model Comparison with Backward Selection

#Automatic backward selection using DIC
temporal_choice <- "rw1"

max_month <- max(model_data$Month)

#Starting fixed effects
starting_terms <- c(
  "Rooms",
  "I(Rooms^2)",
  "I(Rooms^3)",
  "Type",
  "Rooms:Type",
  "Distance",
  "I(Distance^2)",
  "Distance:Type",
  "Rooms:Distance",
  "Method",
  "CouncilArea",
  "Regionname",
  "Propertycount"
)

#Hierarchy rules:
#Each term requires the corresponding lower-order terms.
hierarchy <- list(
  "I(Rooms^2)" = c("Rooms"),
  "I(Rooms^3)" = c("Rooms", "I(Rooms^2)"),
  "Rooms:Type" = c("Rooms", "Type"),
  "Distance:Type" = c("Distance", "Type"),
  "I(Distance^2)" = c("Distance"),
  "Rooms:Distance" = c("Rooms", "Distance")
)

#Type is always retained because the RW1 effect
#is replicated separately for each property type.
protected_terms <- c("Type")

#Check if a term can be removed
can_remove_term <- function(term, terms){
  
  #Never remove protected terms
  if(term %in% protected_terms){
    return(FALSE)
  }
  
  #Check if a higher-order term requires this term
  for(higher_term in names(hierarchy)){
    
    if(higher_term %in% terms &&
       term %in% hierarchy[[higher_term]]){
      return(FALSE)
    }
  }
  
  return(TRUE)
}


#Build a model formula
build_backward_formula <- function(terms, temporal_choice){
  
  #Choose temporal structure
  if(temporal_choice == "linear"){
    temporal_term <- "Month * Type"
  } else if(temporal_choice == "rw1"){
    temporal_term <- paste0(
      "f(Month, model = 'rw1', ",
      "values = 1:max_month, ",
      "replicate = TypeIndex, ",
      "scale.model = TRUE)"
    )
  } else if(temporal_choice == "rw2"){
    temporal_term <- paste0(
      "f(Month, model = 'rw2', ",
      "values = 1:max_month, ",
      "replicate = TypeIndex, ",
      "scale.model = TRUE)"
    )
  } else {
    stop("Unknown temporal choice")
  }
  
  #Besag spatial effect is always retained
  spatial_term <- paste0(
    "f(ID, model = 'besag', ",
    "graph = pc_adjacency)"
  )
  
  formula_text <- paste(
    "LogPrice ~",
    paste(
      c(terms, temporal_term, spatial_term),
      collapse = " + "
    )
  )
  
  model_formula <- as.formula(
    formula_text,
    env = .GlobalEnv
  )
  
  return(model_formula)
}


#Fit one candidate model
fit_backward_model <- function(terms, temporal_choice){
  
  model_formula <- build_backward_formula(
    terms,
    temporal_choice
  )
  
  inla(
    model_formula,
    family = "gaussian",
    data = model_data,
    control.predictor = list(
      compute = TRUE
    ),
    control.compute = list(
      dic = TRUE
    )
  )
}


#Start with the full model
current_terms <- starting_terms

current_model <- fit_backward_model(
  current_terms,
  temporal_choice
)

current_dic <- current_model$dic$dic

#Store accepted backward-selection steps
backward_history <- data.frame(
  Step = 0,
  Removed = "None - Full Model",
  DIC = current_dic,
  stringsAsFactors = FALSE
)

#Store every comparison table
backward_comparisons <- list()

step_number <- 1


#Begin backward selection
repeat {
  
  cat("\n")
  cat("Backward selection step", step_number, "\n")
  cat("Current DIC:", current_dic, "\n")
  
  candidate_results <- data.frame(
    Removed = character(),
    DIC = numeric(),
    stringsAsFactors = FALSE
  )
  
  candidate_models <- list()
  candidate_terms <- list()
  
  #Find terms that can be removed without
  #breaking the hierarchy.
  removable_terms <- current_terms[
    vapply(
      current_terms,
      function(term){
        can_remove_term(term, current_terms)
      },
      logical(1)
    )
  ]
  
  #Stop if no terms can be removed
  if(length(removable_terms) == 0){
    cat("No removable terms remain.\n")
    break
  }
  
  #Try removing each eligible term
  for(term in removable_terms){
    
    cat("Testing removal of:", term, "\n")
    
    test_terms <- current_terms[
      current_terms != term
    ]
    
    test_model <- tryCatch(
      fit_backward_model(
        test_terms,
        temporal_choice
      ),
      error = function(e){
        cat("Model failed when removing:", term, "\n")
        return(NULL)
      }
    )
    
    if(is.null(test_model)){
      next
    }
    
    test_dic <- test_model$dic$dic
    
    if(length(test_dic) != 1 ||
       !is.finite(test_dic)){
      next
    }
    
    candidate_results <- rbind(
      candidate_results,
      data.frame(
        Removed = term,
        DIC = test_dic,
        stringsAsFactors = FALSE
      )
    )
    
    candidate_models[[term]] <- test_model
    candidate_terms[[term]] <- test_terms
  }
  
  #Stop if no candidate models could be fitted
  if(nrow(candidate_results) == 0){
    cat("No candidate models could be fitted.\n")
    break
  }
  
  #Order candidates by DIC
  candidate_results <- candidate_results[
    order(candidate_results$DIC),
    ,
    drop = FALSE
  ]
  
  rownames(candidate_results) <- NULL
  
  backward_comparisons[[step_number]] <- candidate_results
  
  print(
    candidate_results,
    digits = 12
  )
  
  #Best possible removal
  best_term <- candidate_results$Removed[1]
  best_dic <- candidate_results$DIC[1]
  
  cat("\n")
  cat("Best term to remove:", best_term, "\n")
  cat("Current DIC:", current_dic, "\n")
  cat("New DIC:", best_dic, "\n")
  
  #Stop if no removal improves DIC
  if(best_dic >= current_dic){
    cat("\nNo removal improves DIC.\n")
    cat("Backward selection stopped.\n")
    break
  }
  
  #Accept best removal
  current_terms <- candidate_terms[[best_term]]
  current_model <- candidate_models[[best_term]]
  current_dic <- best_dic
  
  backward_history <- rbind(
    backward_history,
    data.frame(
      Step = step_number,
      Removed = best_term,
      DIC = current_dic,
      stringsAsFactors = FALSE
    )
  )
  
  cat("Removed:", best_term, "\n")
  
  step_number <- step_number + 1
}


#Final selected model
final_backward_model <- current_model

#Show the order terms were removed
backward_history

#Show remaining fixed effects
current_terms

#Show final formula
final_backward_formula <- build_backward_formula(
  current_terms,
  temporal_choice
)

final_backward_formula

#Show final model results
summary(final_backward_model)





#Spatial Model Comparison

library(Matrix)

max_month <- max(model_data$Month)

#Construct matrix for Leroux model
neighbour_number <- rowSums(pc_adjacency)

Q <- Diagonal(x = neighbour_number) -
  Matrix(pc_adjacency, sparse = TRUE)

C_leroux <- Diagonal(
  x = 1,
  n = nrow(pc_adjacency)
) - Q


#Temporal RW1 effect, replicated by property type
temporal_term <- paste0(
  "f(Month, model = 'rw1', ",
  "values = 1:max_month, ",
  "replicate = TypeIndex, ",
  "scale.model = TRUE)"
)


#Function to fit each spatial model using
#the fixed effects selected by backward selection
fit_spatial_model <- function(spatial_term){
  
  formula_text <- paste(
    "LogPrice ~",
    paste(
      c(current_terms, temporal_term, spatial_term),
      collapse = " + "
    )
  )
  
  spatial_formula <- as.formula(
    formula_text,
    env = .GlobalEnv
  )
  
  inla(
    spatial_formula,
    family = "gaussian",
    data = model_data,
    control.predictor = list(
      compute = TRUE
    ),
    control.compute = list(
      dic = TRUE,
      waic = TRUE,
      cpo = TRUE,
      return.marginals.predictor = TRUE
    )
  )
}


#IID Model
model_iid <- fit_spatial_model(
  "f(ID, model = 'iid')"
)

#Besag Model
model_besag <- fit_spatial_model(
  "f(ID, model = 'besag', graph = pc_adjacency)"
)

#Besag Proper Model
model_besagproper <- fit_spatial_model(
  "f(ID, model = 'besagproper', graph = pc_adjacency)"
)

#BYM Model
model_bym <- fit_spatial_model(
  "f(ID, model = 'bym', graph = pc_adjacency)"
)

#Leroux Model
model_leroux <- fit_spatial_model(
  "f(ID, model = 'generic1', Cmatrix = C_leroux)"
)


#Compare spatial models
spatial_comparison <- data.frame(
  Model = c(
    "IID", "Besag", "Besag Proper",
    "BYM", "Leroux"
  ),
  
  DIC = c(
    model_iid$dic$dic,
    model_besag$dic$dic,
    model_besagproper$dic$dic,
    model_bym$dic$dic,
    model_leroux$dic$dic
  ),
  
  WAIC = c(
    model_iid$waic$waic,
    model_besag$waic$waic,
    model_besagproper$waic$waic,
    model_bym$waic$waic,
    model_leroux$waic$waic
  ),
  
  CPO = c(
    -sum(log(model_iid$cpo$cpo)),
    -sum(log(model_besag$cpo$cpo)),
    -sum(log(model_besagproper$cpo$cpo)),
    -sum(log(model_bym$cpo$cpo)),
    -sum(log(model_leroux$cpo$cpo))
  )
)

print(spatial_comparison, digits = 12)

#Check for CPO numerical problems
cpo_failures <- c(
  IID = sum(model_iid$cpo$failure > 0, na.rm = TRUE),
  Besag = sum(model_besag$cpo$failure > 0, na.rm = TRUE),
  BesagProper = sum(model_besagproper$cpo$failure > 0, na.rm = TRUE),
  BYM = sum(model_bym$cpo$failure > 0, na.rm = TRUE),
  Leroux = sum(model_leroux$cpo$failure > 0, na.rm = TRUE)
)

print(cpo_failures)


#Final selected model:
final_model <- model_besagproper

summary(final_model)

library(ggplot2)

# Function to find the most common categorical value
get_mode <- function(x){
  
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  
  if(length(x) == 0){
    return(NA_character_)
  }
  
  names(sort(table(x), decreasing = TRUE))[1]
}



#1. Create prediction information for every postcode

prediction_grid <- st_drop_geometry(
  melbourne_shape
)[, c("Postcode", "ID")]

postcode_groups <- split(
  houseprices,
  houseprices$Postcode
)

# Function to calculate the median safely
get_median <- function(x){
  
  x <- as.numeric(x)
  
  if(all(is.na(x))){
    return(NA_real_)
  }
  
  median(x, na.rm = TRUE)
}


postcode_information <- do.call(
  rbind,
  lapply(names(postcode_groups), function(pc){
    
    d <- postcode_groups[[pc]]
    
    data.frame(
      Postcode = pc,
      Distance = get_median(d$Distance),
      Propertycount = get_median(d$Propertycount),
      Method = get_mode(d$Method),
      CouncilArea = get_mode(d$CouncilArea),
      Regionname = get_mode(d$Regionname)
    )
  })
)

rownames(postcode_information) <- NULL

matching_postcodes <- match(
  prediction_grid$Postcode,
  postcode_information$Postcode
)

for(v in c("Distance", "Propertycount",
           "Method", "CouncilArea", "Regionname")){
  
  prediction_grid[[v]] <-
    postcode_information[[v]][matching_postcodes]
}


# Replace missing numerical information with
# the overall median from the fitted dataset
for(v in c("Distance", "Propertycount")){
  
  prediction_grid[[v]][
    is.na(prediction_grid[[v]])
  ] <- median(model_data[[v]], na.rm = TRUE)
}


# Match categorical levels to the fitted model
for(v in c("Method", "CouncilArea", "Regionname")){
  
  invalid <- is.na(prediction_grid[[v]]) |
    !(prediction_grid[[v]] %in%
        levels(model_data[[v]]))
  
  prediction_grid[[v]][invalid] <-
    get_mode(model_data[[v]])
  
  prediction_grid[[v]] <- factor(
    prediction_grid[[v]],
    levels = levels(model_data[[v]])
  )
}

stopifnot(
  !anyNA(prediction_grid),
  anyDuplicated(prediction_grid$Postcode) == 0
)



#2. Set up the prediction scenarios

# Latest month for the four main prediction maps
map_month <- max(model_data$Month)

# Main property scenarios
main_scenarios <- data.frame(
  Scenario = c("Unit1", "Unit2", "House3", "House4"),
  Type = c("u", "u", "h", "h"),
  Rooms = c(1, 2, 3, 4)
)


# Create one property in every postcode
create_prediction_rows <- function(type, rooms,
                                   month, scenario){
  
  d <- prediction_grid
  
  d$Rooms <- rooms
  
  d$Type <- factor(
    type,
    levels = levels(model_data$Type)
  )
  
  # Index for the replicated RW1 temporal effect
  d$TypeIndex <- as.integer(d$Type)
  
  d$Month <- month
  d$Scenario <- scenario
  
  # Missing response identifies prediction rows
  d$LogPrice <- NA_real_
  
  return(d)
}


# Four main prediction scenarios
main_prediction_rows <- lapply(
  seq_len(nrow(main_scenarios)),
  function(i){
    
    create_prediction_rows(
      type = main_scenarios$Type[i],
      rooms = main_scenarios$Rooms[i],
      month = map_month,
      scenario = main_scenarios$Scenario[i]
    )
  }
)

names(main_prediction_rows) <- main_scenarios$Scenario


#3. Monthly temporal prediction scenarios

# Minimum number of observed properties in a month
# for the relevant property type and room count.
# Change 30 if a different threshold is desired.
min_month_observations <- 30

# Standardised properties for temporal comparison
temporal_scenarios <- data.frame(
  Scenario = c("House3", "Townhouse2", "Unit2"),
  Type = c("h", "t", "u"),
  Rooms = c(3, 2, 2)
)

max_month <- max(model_data$Month)
all_month_numbers <- seq_len(max_month)

# Match month numbers to calendar dates
all_month_dates <- seq.Date(
  from = first_month,
  by = "month",
  length.out = max_month
)


# Count observed sales and calculate actual mean prices
# for each property scenario and month
temporal_month_counts <- do.call(
  rbind,
  lapply(seq_len(nrow(temporal_scenarios)), function(i){
    
    scenario <- temporal_scenarios$Scenario[i]
    type <- temporal_scenarios$Type[i]
    rooms <- temporal_scenarios$Rooms[i]
    
    matching_type <- (
      as.character(model_data$Type) == type &
        model_data$Rooms == rooms
    )
    
    monthly_counts <- vapply(
      all_month_numbers,
      function(m){
        sum(matching_type & model_data$Month == m)
      },
      integer(1)
    )
    
    monthly_actual <- vapply(
      all_month_numbers,
      function(m){
        
        prices <- model_data$Price[
          matching_type & model_data$Month == m
        ]
        
        if(length(prices) == 0){
          return(NA_real_)
        }
        
        mean(prices)
      },
      numeric(1)
    )
    
    data.frame(
      Scenario = scenario,
      Type = type,
      Rooms = rooms,
      Month = all_month_numbers,
      MonthDate = all_month_dates,
      Observations = monthly_counts,
      MeanActualPrice = monthly_actual
    )
  })
)

rownames(temporal_month_counts) <- NULL

temporal_month_counts$MonthLabel <- format(
  temporal_month_counts$MonthDate,
  "%b %Y"
)

temporal_month_counts$EnoughObservations <-
  temporal_month_counts$Observations >=
  min_month_observations


# Display all observation counts, including sparse months
temporal_observation_table <- temporal_month_counts[
  , c("Scenario", "MonthLabel",
      "Observations", "EnoughObservations")
]

print(temporal_observation_table, row.names = FALSE)


# Only create monthly predictions for months
# with sufficient observations for that scenario
eligible_months <- temporal_month_counts[
  temporal_month_counts$EnoughObservations,
]

if(nrow(eligible_months) == 0){
  stop("No eligible months. Check min_month_observations.")
}


# Generate predictions for every eligible month
# and every postcode
temporal_prediction_rows <- do.call(
  rbind,
  lapply(seq_len(nrow(eligible_months)), function(i){
    
    d <- create_prediction_rows(
      type = eligible_months$Type[i],
      rooms = eligible_months$Rooms[i],
      month = eligible_months$Month[i],
      scenario = eligible_months$Scenario[i]
    )
    
    d
  })
)

rownames(temporal_prediction_rows) <- NULL



# 4. Combine observations and prediction rows

prediction_scenarios <- c(
  main_prediction_rows,
  list(Temporal = temporal_prediction_rows)
)

# Include all potential explanatory variables.
# The final formula uses the terms retained by selection.
prediction_columns <- c(
  "LogPrice",
  "Rooms",
  "Type",
  "Distance",
  "Propertycount",
  "Method",
  "CouncilArea",
  "Regionname",
  "Month",
  "TypeIndex",
  "ID"
)

observed_prediction_data <- model_data[
  , prediction_columns
]

new_prediction_rows <- lapply(
  prediction_scenarios,
  function(d){
    d[, prediction_columns]
  }
)

prediction_data <- do.call(
  rbind,
  c(
    list(observed_prediction_data),
    new_prediction_rows
  )
)

rownames(prediction_data) <- NULL


# Record the row positions for each scenario
prediction_indices <- list()

next_index <- nrow(observed_prediction_data)

for(scenario in names(new_prediction_rows)){
  
  number_of_rows <- nrow(
    new_prediction_rows[[scenario]]
  )
  
  prediction_indices[[scenario]] <- seq.int(
    next_index + 1,
    next_index + number_of_rows
  )
  
  next_index <- next_index + number_of_rows
}



#5. Fit the final selected model for prediction


prediction_formula <- as.formula(
  paste(
    "LogPrice ~",
    paste(
      c(
        current_terms,
        temporal_term,
        "f(ID, model = 'besagproper', graph = pc_adjacency)"
      ),
      collapse = " + "
    )
  ),
  env = .GlobalEnv
)

print(prediction_formula)


prediction_fit <- inla(
  prediction_formula,
  family = "gaussian",
  data = prediction_data,
  control.predictor = list(
    compute = TRUE
  )
)


# Fitted log-price posterior summaries
logprice_mean <-
  prediction_fit$summary.linear.predictor$mean

logprice_sd <-
  prediction_fit$summary.linear.predictor$sd


# Approximate residual variance
gaussian_precision <- prediction_fit$summary.hyperpar[
  "Precision for the Gaussian observations",
  "mean"
]

residual_variance <- 1 / gaussian_precision


# Approximate predicted mean prices on the original scale
# Retains the back-transformation used in the old code
predicted_prices <- exp(
  logprice_mean +
    0.5 * (logprice_sd^2 + residual_variance)
)


# Attach predicted prices to each scenario
prediction_results <- list()

for(scenario in names(prediction_scenarios)){
  
  d <- prediction_scenarios[[scenario]]
  
  d$PredictedPrice <- predicted_prices[
    prediction_indices[[scenario]]
  ]
  
  prediction_results[[scenario]] <- d
}


#6. Main predicted-price maps

create_map_data <- function(predictions){
  
  map_data <- melbourne_shape[, "Postcode"]
  
  matching <- match(
    map_data$Postcode,
    predictions$Postcode
  )
  
  map_data$PredictedPrice <-
    predictions$PredictedPrice[matching]
  
  return(map_data)
}


# Common scale for all four maps
main_prediction_values <- unlist(
  lapply(
    prediction_results[
      c("Unit1", "Unit2", "House3", "House4")
    ],
    function(d) d$PredictedPrice
  )
)

prediction_limits <- quantile(
  main_prediction_values,
  probs = c(0.025, 0.975),
  na.rm = TRUE
)


plot_price_map <- function(predictions, title, limits){
  
  map_data <- create_map_data(predictions)
  
  ggplot(map_data) +
    geom_sf(
      aes(fill = PredictedPrice),
      colour = "black",
      linewidth = 0.1
    ) +
    scale_fill_gradient(
      name = "Predicted Price",
      low = "white",
      high = "red3",
      limits = limits,
      oob = scales::squish,
      na.value = "grey70",
      labels = scales::label_dollar(
        big.mark = ","
      )
    ) +
    labs(title = title) +
    theme_void() +
    theme(
      panel.background = element_rect(
        fill = "grey90",
        colour = NA
      ),
      plot.background = element_rect(
        fill = "grey90",
        colour = NA
      ),
      plot.title = element_text(
        hjust = 0.5,
        size = 14
      ),
      legend.position = "bottom",
      legend.text = element_text(size = 7)
    )
}


unit1_prediction_map <- plot_price_map(
  prediction_results$Unit1,
  "Predicted Price: 1-Room Unit",
  prediction_limits
)

unit2_prediction_map <- plot_price_map(
  prediction_results$Unit2,
  "Predicted Price: 2-Room Unit",
  prediction_limits
)

house3_prediction_map <- plot_price_map(
  prediction_results$House3,
  "Predicted Price: 3-Room House",
  prediction_limits
)

house4_prediction_map <- plot_price_map(
  prediction_results$House4,
  "Predicted Price: 4-Room House",
  prediction_limits
)


unit1_prediction_map
unit2_prediction_map
house3_prediction_map
house4_prediction_map

#7. Observed versus fitted postcode comparison


n_observed <- nrow(model_data)

comparison_data <- data.frame(
  Postcode = model_data$Postcode,
  Rooms = model_data$Rooms,
  Type = as.character(model_data$Type),
  ActualPrice = model_data$Price,
  FittedPrice = predicted_prices[seq_len(n_observed)]
)


# Keep the four original scenarios
comparison_data <- comparison_data[
  (comparison_data$Type == "u" &
     comparison_data$Rooms %in% c(1, 2)) |
    (comparison_data$Type == "h" &
       comparison_data$Rooms %in% c(3, 4)),
]


comparison_data$Scenario <- ifelse(
  comparison_data$Type == "u",
  paste0("Unit", comparison_data$Rooms),
  paste0("House", comparison_data$Rooms)
)


# Mean observed and fitted price within each postcode
comparison_means <- aggregate(
  cbind(ActualPrice, FittedPrice) ~ Postcode + Scenario,
  data = comparison_data,
  FUN = mean
)


# Observation counts
comparison_counts <- aggregate(
  ActualPrice ~ Postcode + Scenario,
  data = comparison_data,
  FUN = length
)

names(comparison_counts)[3] <- "Observations"


comparison_table <- merge(
  comparison_means,
  comparison_counts,
  by = c("Postcode", "Scenario")
)


# Signed difference, retained for the original table
comparison_table$Difference <-
  comparison_table$FittedPrice -
  comparison_table$ActualPrice

comparison_table$PercentDifference <-
  100 * comparison_table$Difference /
  comparison_table$ActualPrice


# New: absolute percentage difference
comparison_table$AbsolutePercentDifference <-
  abs(comparison_table$PercentDifference)


comparison_table$Scenario <- factor(
  comparison_table$Scenario,
  levels = c("Unit1", "Unit2", "House3", "House4")
)

comparison_table <- comparison_table[
  order(
    comparison_table$Scenario,
    comparison_table$Postcode
  ),
]

rownames(comparison_table) <- NULL

head(comparison_table, 20)


#8. Average absolute percentage difference table

# The thresholds are strictly greater than 5, 10 and 20.
thresholds <- c(
  "All" = 0,
  ">5" = 5,
  ">10" = 10,
  ">20" = 20
)

scenario_names <- c(
  "Unit1", "Unit2", "House3", "House4", "Overall"
)


# Store numerical accuracy results
accuracy_summary <- data.frame(
  Scenario = character(),
  Threshold = character(),
  PostcodeGroups = integer(),
  Observations = integer(),
  MeanAbsolutePercentDifference = numeric()
)


for(s in scenario_names){
  
  if(s == "Overall"){
    scenario_data <- comparison_table
  } else {
    scenario_data <- comparison_table[
      comparison_table$Scenario == s,
    ]
  }
  
  for(j in seq_along(thresholds)){
    
    threshold <- thresholds[j]
    
    d <- scenario_data[
      scenario_data$Observations > threshold,
    ]
    
    average_error <- if(nrow(d) > 0){
      mean(d$AbsolutePercentDifference)
    } else {
      NA_real_
    }
    
    accuracy_summary <- rbind(
      accuracy_summary,
      data.frame(
        Scenario = s,
        Threshold = names(thresholds)[j],
        PostcodeGroups = nrow(d),
        Observations = sum(d$Observations),
        MeanAbsolutePercentDifference = average_error
      )
    )
  }
}


# Display the full numerical summary
print(accuracy_summary, row.names = FALSE)


# Create an easy-to-read report table
# Each n is the number of postcode/property groups
accuracy_report_table <- data.frame(
  Scenario = scenario_names,
  check.names = FALSE
)

for(threshold_name in names(thresholds)){
  
  accuracy_report_table[[threshold_name]] <- vapply(
    scenario_names,
    function(s){
      
      d <- accuracy_summary[
        accuracy_summary$Scenario == s &
          accuracy_summary$Threshold == threshold_name,
      ]
      
      if(is.na(d$MeanAbsolutePercentDifference)){
        return("-")
      }
      
      sprintf(
        "%.2f%% (n=%d)",
        d$MeanAbsolutePercentDifference,
        d$PostcodeGroups
      )
    },
    character(1)
  )
}

accuracy_report_table



#9. Original observed versus fitted report table


# Keep groups with at least five observations
minimum_observations <- 5

eligible_comparisons <- comparison_table[
  comparison_table$Observations >= minimum_observations,
]


# Three postcodes with the most observations
# in each of the four scenarios
report_comparison <- do.call(
  rbind,
  lapply(
    c("Unit1", "Unit2", "House3", "House4"),
    function(s){
      
      d <- eligible_comparisons[
        eligible_comparisons$Scenario == s,
      ]
      
      d <- d[
        order(-d$Observations),
      ]
      
      head(d, 3)
    }
  )
)


report_comparison_table <- data.frame(
  Type = as.character(report_comparison$Scenario),
  Postcode = report_comparison$Postcode,
  N = report_comparison$Observations,
  
  Actual = scales::dollar(
    round(report_comparison$ActualPrice)
  ),
  
  Fitted = scales::dollar(
    round(report_comparison$FittedPrice)
  ),
  
  Difference = scales::dollar(
    round(report_comparison$Difference)
  ),
  
  Percent = sprintf(
    "%+.2f%%",
    report_comparison$PercentDifference
  )
)

rownames(report_comparison_table) <- NULL

report_comparison_table



#10. Monthly temporal prediction results


# All monthly predictions generated by the final model
temporal_predictions <- prediction_results$Temporal


# Average prediction across the SAME postcode grid
# for each scenario and month
temporal_means <- aggregate(
  PredictedPrice ~ Scenario + Month,
  data = temporal_predictions,
  FUN = mean
)

names(temporal_means)[3] <- "MeanPredictedPrice"


# Include ALL months so low-count months remain visible
temporal_summary <- merge(
  temporal_month_counts,
  temporal_means,
  by = c("Scenario", "Month"),
  all.x = TRUE,
  sort = FALSE
)


# Put scenarios and dates in chronological order
temporal_summary <- temporal_summary[
  order(
    match(
      temporal_summary$Scenario,
      temporal_scenarios$Scenario
    ),
    temporal_summary$Month
  ),
]

rownames(temporal_summary) <- NULL


# Percentage changes
temporal_summary$ChangeFromFirstPercent <- NA_real_
temporal_summary$MonthlyChangePercent <- NA_real_


for(s in temporal_scenarios$Scenario){
  
  indices <- which(
    temporal_summary$Scenario == s &
      temporal_summary$EnoughObservations &
      is.finite(temporal_summary$MeanPredictedPrice)
  )
  
  if(length(indices) == 0){
    next
  }
  
  # First eligible month is the reference
  first_price <- temporal_summary$MeanPredictedPrice[
    indices[1]
  ]
  
  temporal_summary$ChangeFromFirstPercent[indices] <-
    100 * (
      temporal_summary$MeanPredictedPrice[indices] /
        first_price - 1
    )
  
  
  # Only calculate consecutive-month changes
  # if BOTH calendar months are eligible
  if(length(indices) >= 2){
    
    for(k in 2:length(indices)){
      
      current <- indices[k]
      previous <- indices[k - 1]
      
      if(temporal_summary$Month[current] ==
         temporal_summary$Month[previous] + 1){
        
        temporal_summary$MonthlyChangePercent[current] <-
          100 * (
            temporal_summary$MeanPredictedPrice[current] /
              temporal_summary$MeanPredictedPrice[previous] - 1
          )
      }
    }
  }
}


# Full monthly results, including low-observation months
temporal_summary



#11. Monthly prediction table for the report


# Only sufficiently represented months have a prediction
# in this report table
report_temporal <- temporal_summary[
  temporal_summary$EnoughObservations &
    !is.na(temporal_summary$MeanPredictedPrice),
]


temporal_report_table <- data.frame(
  Property = report_temporal$Scenario,
  Month = report_temporal$MonthLabel,
  N = report_temporal$Observations,
  
  ActualMean = scales::dollar(
    round(report_temporal$MeanActualPrice)
  ),
  
  PredictedMean = scales::dollar(
    round(report_temporal$MeanPredictedPrice)
  ),
  
  MonthlyChange = ifelse(
    is.na(report_temporal$MonthlyChangePercent),
    "-",
    sprintf(
      "%+.2f%%",
      report_temporal$MonthlyChangePercent
    )
  ),
  
  ChangeFromFirst = sprintf(
    "%+.2f%%",
    report_temporal$ChangeFromFirstPercent
  )
)

rownames(temporal_report_table) <- NULL

print(temporal_report_table, row.names = FALSE)



# 12. Monthly temporal prediction graphs

temporal_plot_data <- report_temporal

# Separate non-consecutive months so the graph does not
# draw misleading lines through omitted months
temporal_plot_data$Segment <- 0L

for(s in temporal_scenarios$Scenario){
  
  indices <- which(temporal_plot_data$Scenario == s)
  
  if(length(indices) == 0){
    next
  }
  
  temporal_plot_data$Segment[indices] <- cumsum(
    c(1, diff(temporal_plot_data$Month[indices]) > 1)
  )
}


# Graph 1: Predicted mean prices over time
temporal_prediction_plot <- ggplot(
  temporal_plot_data,
  aes(
    x = MonthDate,
    y = MeanPredictedPrice
  )
) +
  geom_line(
    aes(group = interaction(Scenario, Segment)),
    linewidth = 0.8
  ) +
  geom_point(size = 2) +
  facet_wrap(
    ~ Scenario,
    scales = "free_y"
  ) +
  scale_x_date(
    date_breaks = "3 months",
    date_labels = "%b %Y"
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(big.mark = ",")
  ) +
  labs(
    title = "Predicted Property Prices Over Time",
    x = "Month",
    y = "Mean Predicted Price"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

temporal_prediction_plot


# Graph 2: Percentage change from first eligible month
temporal_percentage_plot <- ggplot(
  temporal_plot_data,
  aes(
    x = MonthDate,
    y = ChangeFromFirstPercent
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  geom_line(
    aes(group = interaction(Scenario, Segment)),
    linewidth = 0.8
  ) +
  geom_point(size = 2) +
  facet_wrap(~ Scenario) +
  scale_x_date(
    date_breaks = "3 months",
    date_labels = "%b %Y"
  ) +
  scale_y_continuous(
    labels = function(x) paste0(round(x, 1), "%")
  ) +
  labs(
    title = "Change in Predicted Price from First Eligible Month",
    x = "Month",
    y = "Percentage Change"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

temporal_percentage_plot


# Graph 3: Number of observations in every month
# Includes months excluded from prediction summaries
temporal_counts_plot <- ggplot(
  temporal_month_counts,
  aes(
    x = MonthDate,
    y = Observations
  )
) +
  geom_col() +
  geom_hline(
    yintercept = min_month_observations,
    linetype = "dashed"
  ) +
  facet_wrap(
    ~ Scenario,
    scales = "free_y"
  ) +
  scale_x_date(
    date_breaks = "3 months",
    date_labels = "%b %Y"
  ) +
  labs(
    title = "Monthly Observation Counts by Property Type",
    subtitle = "Dashed line shows the minimum required observations",
    x = "Month",
    y = "Number of Observed Sales"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

temporal_counts_plot



#13. Function to save formatted tables as PNG


save_table_image <- function(tab, title, filename){
  
  table_data <- expand.grid(
    Row = seq_len(nrow(tab)),
    Column = seq_len(ncol(tab))
  )
  
  table_data$Text <- as.vector(as.matrix(tab))
  table_data$Y <- nrow(tab) - table_data$Row + 1
  
  table_data$ColumnName <- factor(
    table_data$Column,
    levels = seq_len(ncol(tab)),
    labels = names(tab)
  )
  
  table_plot <- ggplot(
    table_data,
    aes(x = ColumnName, y = Y)
  ) +
    geom_tile(
      aes(fill = factor(Row %% 2)),
      width = 0.98,
      height = 0.95
    ) +
    geom_text(
      aes(label = Text),
      size = 3
    ) +
    scale_fill_manual(
      values = c("white", "grey95"),
      guide = "none"
    ) +
    scale_x_discrete(position = "top") +
    scale_y_continuous(breaks = NULL) +
    labs(title = title) +
    theme_void() +
    theme(
      axis.text.x.top = element_text(
        colour = "black",
        face = "bold",
        size = 10
      ),
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 14
      ),
      plot.margin = margin(12, 12, 12, 12)
    )
  
  print(table_plot)
  
  ggsave(
    filename,
    table_plot,
    width = 14,
    height = max(4, 1.5 + 0.48 * nrow(tab)),
    dpi = 300
  )
}


summary(final_backward_model)





#Results



#Check the default priors used in the final model

# R-INLA version
packageVersion("INLA")

#1. Fixed-effect coefficients and intercept
inla.set.control.fixed.default()[
  c("mean", "prec", "mean.intercept", "prec.intercept")
]

#2. Gaussian likelihood precision
lapply(inla.models()$likelihood$gaussian$hyper,
       function(x) x[c("name", "prior", "param", "fixed")])

#3. RW1 temporal effect
lapply(inla.models()$latent$rw1$hyper,
       function(x) x[c("name", "prior", "param", "fixed")])

#4. Leroux spatial effect (generic1)
lapply(inla.models()$latent$besagproper$hyper,
       function(x) x[c("name", "prior", "param", "fixed")])




#RMSE and residuals plot.
# Individual property evaluation on log-price scale

library(ggplot2)

n_observed <- nrow(model_data)

evaluation_data <- data.frame(
  Type = factor(as.character(model_data$Type),
                levels = c("h", "t", "u"),
                labels = c("House", "Townhouse", "Unit")),
  ActualLogPrice = model_data$LogPrice,
  FittedLogPrice = prediction_fit$summary.linear.predictor$mean[seq_len(n_observed)]
)

stopifnot(all(is.finite(evaluation_data$ActualLogPrice)),
          all(is.finite(evaluation_data$FittedLogPrice)))

evaluation_data$LogResidual <- evaluation_data$ActualLogPrice -
  evaluation_data$FittedLogPrice

evaluation_data$AbsoluteLogError <- abs(evaluation_data$LogResidual)


# Identify the largest 1% of absolute residuals within each property type

evaluation_data$KeepTrimmed <- TRUE

for(t in levels(evaluation_data$Type)) {
  idx <- which(evaluation_data$Type == t)
  cutoff <- quantile(evaluation_data$AbsoluteLogError[idx], 0.99)
  evaluation_data$KeepTrimmed[idx] <-
    evaluation_data$AbsoluteLogError[idx] <= cutoff
}


# Calculate evaluation metrics

calculate_metrics <- function(d, property_type, sample_name) {
  data.frame(
    Sample = sample_name,
    PropertyType = property_type,
    N = nrow(d),
    RMSE = sqrt(mean(d$LogResidual^2)),
    MAE = mean(d$AbsoluteLogError),
    MedianAE = median(d$AbsoluteLogError),
    P95AbsoluteError = unname(quantile(d$AbsoluteLogError, 0.95)),
    MeanResidual = mean(d$LogResidual)
  )
}

make_metrics_table <- function(d, sample_name) {
  results <- lapply(levels(evaluation_data$Type), function(t) {
    calculate_metrics(d[d$Type == t, ], t, sample_name)
  })
  
  results[[length(results) + 1]] <-
    calculate_metrics(d, "Overall", sample_name)
  
  do.call(rbind, results)
}

metrics_table <- rbind(
  make_metrics_table(evaluation_data, "All observations"),
  make_metrics_table(
    evaluation_data[evaluation_data$KeepTrimmed, ],
    "Excluding largest 1%"
  )
)

rownames(metrics_table) <- NULL

metrics_report <- metrics_table
metric_columns <- c("RMSE", "MAE", "MedianAE",
                    "P95AbsoluteError", "MeanResidual")

metrics_report[metric_columns] <- lapply(
  metrics_report[metric_columns], function(x) round(x, 4)
)

print(metrics_report, row.names = FALSE)


# Separate residual plots for each property type

make_residual_plot <- function(property_type) {
  
  d <- evaluation_data[evaluation_data$Type == property_type, ]
  
  residual_limits <- quantile(d$LogResidual, c(0.025, 0.975))
  x_limits <- quantile(d$FittedLogPrice, c(0.01, 0.99))
  y_limits <- quantile(d$LogResidual, c(0.01, 0.99))
  
  ggplot(d, aes(x = FittedLogPrice, y = LogResidual)) +
    geom_point(alpha = 0.08, size = 0.5) +
    geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.6) +
    geom_hline(yintercept = residual_limits, linetype = "dotted",
               colour = "red3", linewidth = 0.8) +
    geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"),
                se = FALSE, colour = "blue", linewidth = 1) +
    coord_cartesian(xlim = x_limits, ylim = y_limits) +
    labs(
      title = paste("Log-Price Residuals:", property_type),
      subtitle = "Blue: Smoothed Trend | Red dotted: Middle 95% of Residuals",
      x = "Fitted Log-Price",
      y = "Log Residual (Observed - Fitted)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5)
    )
}

house_residual_plot <- make_residual_plot("House")
townhouse_residual_plot <- make_residual_plot("Townhouse")
unit_residual_plot <- make_residual_plot("Unit")

print(house_residual_plot)
print(townhouse_residual_plot)
print(unit_residual_plot)


#save.image(file = "capstone_full_workspace.RData")