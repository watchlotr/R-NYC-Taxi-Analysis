#Installing packages ----
install.packages("tidyverse")
install.packages("here")

#Loading packages ----
library(tidyverse)
library(here)

#Importing raw data ----
taxi_trips <- read_csv(here("Data", "Raw", "taxi_trips.csv"),
                       na=c("", "NA"),
                       col_types=cols(VendorID=col_factor(
                         levels=c("1","2","3")
                       ),
                       store_and_fwd_flag=col_factor(
                         levels=c("N", "Y")
                       ),
                       RatecodeID=col_factor(
                         levels=c("1","2","3","4","5","8")
                       ),
                       PaymentType=col_factor(
                         levels=c("1","2","3","4","5","7")
                       ),
                       trip_type=col_factor(
                         levels=c("1","2","3")
                       )))

taxi_time_location <- read_csv(here("Data", "Raw", "taxi_time_location.csv"),
                               na=c("", "NA"),
                               col_types=cols(trip_type=col_factor(
                                 levels=c("pickup", "drop off")
                               ),
                               time=col_datetime(),
                               location_codeID=col_character()
                               ))

taxi_zone_lookup <- read_csv(here("Data", "Raw", "taxi_zone_lookup.csv"),
                             na=c("","NA", "Unknown", "N/A", "NV"),
                             col_types=cols(LocationID=col_character(),
                                            Borough=col_factor(
                                              levels=c("EWR", "Queens", "Bronx",
                                                       "Manhattan", "Staten Island",
                                                       "Brooklyn")
                                            ),
                                            service_zone=col_factor(
                                              levels=c("EWR", "Boro Zone",
                                                       "Yellow Zone", "Airports")
                                            )))

#Renaming column names ----
names(taxi_trips)=str_to_lower(names(taxi_trips)) %>% 
  str_replace("id", "_id")
names(taxi_zone_lookup)=str_to_lower(names(taxi_zone_lookup)) %>% 
  str_replace("id", "_id")
names(taxi_time_location)=str_to_lower(names(taxi_time_location)) %>% 
  str_replace("id", "_id")
  #All column names are now lowercase
  #"id" is now separated within an underscore

names(taxi_trips)[15] <- "payment_type"
  #hardcoding column name, as it didn't contain any spacing



#Filtering for observations from 2021 ----
taxi_time_location <- taxi_time_location %>% 
  filter(year(time)==2021)
  #Keeping observations from 2021 using datetime values

taxi_trips <- taxi_trips %>% 
  filter(unique_id %in% unique(taxi_time_location$unique_id))
  #Keeping observations from 2021 by matching unique_id from taxi_time_location



#Checking for duplicates ----
any(duplicated(taxi_time_location)) #FALSE
any(duplicated(taxi_zone_lookup))#FALSE
any(duplicated(taxi_trips)) #TRUE


taxi_trips <- distinct(taxi_trips)
  #Removed dupe rows from taxi_trips
  #CONSIDER USING UNIQUE()


#Identifying missing values ----
source(here("Programs", "Functions", "missing_count.R"))

missing_data <- bind_rows(missing_count(taxi_time_location),
                          missing_count(taxi_trips),
                          missing_count(taxi_zone_lookup))
  #concatenating the function output for each dataframe
  #produces a tibble with all information on missing data

names(missing_data) <- c("variable", "no_missing", "dataset") 
  #renaming tibble 
missing_data <- arrange(missing_data,
                        desc(no_missing))
  #sorting by descending total number of NA

write_csv(missing_data, here("Reports", "missing_data.csv"))


sum(!is.na(taxi_trips$ehail_fee))
taxi_trips <- taxi_trips %>% 
  select(-ehail_fee)
  #dropping variable 'ehail_fee' as it contained only NA



#Identifying unexpected values ----
taxi_trips <- taxi_trips %>% 
  filter(trip_distance > 0)
  #Filtering out rows where trip_distance is negative

ggplot(taxi_trips,
       aes(x=log(trip_distance))) +
  geom_boxplot() +
  labs(title="The Distribution of the Log of Trip Distance",
       x="Log(Trip Distance) (miles)") +
  scale_y_continuous(labels=NULL) +
  # geom_vline(xintercept = (quantile(log(taxi_trips$trip_distance), 0.75)
  #                          +(1.5*IQR(log(taxi_trips$trip_distance)))),
  #            colour="darkred") +
  # geom_vline(xintercept = (quantile(log(taxi_trips$trip_distance), 0.25)
  #                          -(1.5*IQR(log(taxi_trips$trip_distance)))),
  #            colour="darkred") +
  annotate(geom="rect",
           xmin=5, xmax= 10,
           ymin=-0.3, ymax=-0.1,
           colour="black",
           fill="lightgreen") +
  annotate(geom="text",
           label=glue::glue("
             Median: {round(median(log(taxi_trips$trip_distance)), 2)}
             IQR: {round(IQR(log(taxi_trips$trip_distance)), 2)}
             Min: {round(min(log(taxi_trips$trip_distance)), 2)}
             Max: {round(max(log(taxi_trips$trip_distance)), 2)}
           "),
           x=7.5,
           y=-0.2)
  #Basic boxplot shows the distribution of trip_distance values

taxi_trips <- taxi_trips %>% 
  filter(trip_distance >= (quantile(log(taxi_trips$trip_distance)
                                   ,0.25)-
                          (1.5*IQR(log(taxi_trips$trip_distance)))) &
         trip_distance <= (quantile(log(taxi_trips$trip_distance), 0.75)
                           +(1.5*IQR(log(taxi_trips$trip_distance))))
)
  #Filtering out rows that have 'outlier' travel distances.
  #Outliers determined using the log travel distance. 
  #Identified as values that over 1.5*IQR above the 75th percentile
  #or over 1.5*IQR below the 25th percentile


basic_hist <- function(df,
                       col,
                       bw = NULL){
  ggplot(df,
         aes({{col}}))+
    geom_histogram(binwidth = bw,
                   fill="darkorange")+
    labs(title="test",
         y="Count")
}
#A basic plotting function to create a histogram
#binwidth is the default value unless specified as an argument


#Plotting a series of histograms for numeric columns
#To get a general idea of extreme and unexpected values
basic_hist(taxi_trips, fare_amount, 10) +
  labs(title="The Distribution of Fare Amount",
       x="Fare Amount (GBP)")
basic_hist(taxi_trips, extra, 0.5) +
  labs(title="The Distribution of Extra",
       x="Extra (GBP)")
basic_hist(taxi_trips, mta_tax) +
  labs(title="The Distribution of MTA Tax",
       x="MTA Tax (GBP)")

ggplot(taxi_trips,
       aes(tip_amount)) + 
  geom_boxplot()+
  labs(title="The Distribution of Tip Amount",
       x="Tip Amount (GBP)") +
  scale_y_continuous(labels=NULL) +
  annotate(geom="rect",
           xmin=30, xmax= 60,
           ymin=-0.3, ymax=-0.1,
           colour="black",
           fill="lightgreen") +
  annotate(geom="text",
           label=glue::glue("
             Median: {median(taxi_trips$tip_amount)}
             IQR: {IQR(taxi_trips$tip_amount)}
             Min: {min(taxi_trips$tip_amount)}
             Max: {max(taxi_trips$tip_amount)}
           "),
           x=45,
           y=-0.2)

basic_hist(taxi_trips, improvement_surcharge) +
  labs(title="The Distribution of Improvement Surcharge",
       x="Improvement Surcharge (GBP)")
basic_hist(taxi_trips, total_amount, 10) +
  labs(title="The Distribution of Total Amount",
       x="Total Amount (GBP)")
basic_hist(taxi_trips, congestion_surcharge) +
  labs(title="The Distribution of Congestion Surcharge",
       x="Congestion Surcharge (GBP)")


ggplot(taxi_trips,
       aes(trip_distance)) +
  geom_density(fill="#F7DAE8",
               colour="#F7A8CF") +
  labs(title="The Distribution of Trip Distances",
       x="Trip Distance (miles)",
       y="Density",
       subtitle="Outliers Removed") +
  theme_minimal()




#Exploring taxi trips data ----
numeric_summ <- as_tibble(NULL)
  #Creating an empty tibble template
  
for (name in names(select(taxi_trips, where(is.numeric)))){
    #looping through all numeric columns
  numeric_summ <- bind_rows(numeric_summ,
                            as_tibble(
                              c(Column=name,
                                summarise(taxi_trips, Mean=mean(.data[[name]], na.rm=TRUE),
                                                      Min=min(.data[[name]], na.rm=TRUE),
                                                      Max=max(.data[[name]], na.rm=TRUE)
                                          )
                                )
                              )
    #Creating a vector for each numeric column
    #Each contains the column name, mean, min and max
    #Each vector added as a row in numeric_summ
)
}
character_summ <- as_tibble(NULL)
  #empty tibble template

for (name in names(select(taxi_trips, where(function(x) is.character(x) | is.factor(x))))){
    #looping through non-numeric columns
  character_summ <- bind_rows(character_summ,
                             as_tibble(
                               list(Column=name,
                                 unique_values=n_distinct(taxi_trips[[name]], na.rm=TRUE))
                             ))
  #Creating a vector for each column
  #Each contains the column name and number of unique values
  #Each vector added as a row in character_summ
}




#Transposing ----
taxi_time_location_wide <- pivot_wider(taxi_time_location,
                                        id_cols = "unique_id",
                                        names_from="trip_type",
                                        values_from=c("time","location_code_id"))
  #One observation for each unique ID
  #Each observation contains both the pickup/dropoff time and location

#Changing column names
names(taxi_time_location_wide) <- c("unique_id","pickup_time","dropoff_time",
                                    "pickup_location_code_id",
                                    "dropoff_location_code_id")

taxi_time_location_wide <- taxi_time_location_wide %>% 
  mutate(pickup_year=year(pickup_time),
         pickup_date=date(pickup_time),
         trip_season=case_when(
           pickup_date %within%
             as.interval((dmy("19JUN2021")-dmy("20MAR2021")),
                         dmy("20MAR2021"))~"Spring",
           pickup_date %within%
             as.interval((dmy("21SEP2021")-dmy("20JUN2021")),
                         dmy("20JUN2021"))~"Summer",
           pickup_date %within%
             as.interval((dmy("20DEC2021")-dmy("22SEP2021")),
                         dmy("22SEP2021"))~"Autumn",
           !is.na(pickup_date)~"Winter",
           .default=NA
         ),
         pickup_weekday=wday(pickup_time, label=TRUE, abbr=FALSE),
         pickup_hour=hour(pickup_time),
         trip_duration=as.duration(dropoff_time-pickup_time))
  #New columns created -- pickup year, weekday, hour, and date, pickup season
  #and trip duration

#Merging ----
taxi_trips_nyc <- left_join(taxi_trips,
                            taxi_time_location_wide,
                            by="unique_id",
                            relationship = "one-to-one") %>% 
  #First merge creates a dataframe with one observation per unique ID
  #and now included all details of the date, time and distance of
  #the trip
  left_join(select(taxi_zone_lookup, c(location_id, borough)),
            by=join_by(pickup_location_code_id==location_id),
            relationship="many-to-one") %>% 
  rename(pickup_borough=borough) %>%
  #Second merge adds the column specifying the borough where
  #the passenger was picked up
  left_join(select(taxi_zone_lookup, c(location_id, borough)),
            by=join_by(dropoff_location_code_id==location_id),
            relationship="many-to-one") %>%
  rename(dropoff_borough=borough) %>% 
  mutate(same_borough=(pickup_borough==dropoff_borough))
  #Third merge adds the column specifying dropoff borough

write_csv(taxi_trips_nyc, here("Data","Clean","taxi_trips_nyc.csv"))

