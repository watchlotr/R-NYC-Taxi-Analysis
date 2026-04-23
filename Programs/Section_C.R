#Question1 ----
cost_by_week <- taxi_trips_nyc %>% 
  filter(vendor_id=="1" & total_amount >= 0) %>% 
  group_by(wday(pickup_time, label = TRUE)) %>% 
  summarise(average_spent=mean(total_amount),
            std=sd(total_amount))
  #Filtered by rows where the vendor is the Green Taxi company
  #and where the total amount is a positive value
  #Grouped by days of week and the mean amount spent and
  #the SD of the amount spent calculated by week

names(cost_by_week) <- c("weekday", "average_spent", "std")


ggplot(cost_by_week,
       aes(weekday,
           average_spent)) +
  geom_bar(stat="identity",
           fill="#81D5DE") +
  geom_errorbar(aes(x=weekday,
                    ymin=average_spent-std,
                    ymax=average_spent+std),
                width=0.4) +
  labs(title=glue::glue("The Average Amount Spent with the Green Taxi Vendor
                         Across the Week"),
       x="Weekday",
       y="Average Spent (GBP)") +
  geom_text(aes(label=round(average_spent, 2)),
            vjust=8,
            color="black") +
  theme_minimal()


#Question2 ----
#BY HOUR
taxi_trips_tips <- taxi_trips_nyc %>% 
  filter(tip_amount >= 0)
  #Filtering out where the tip amount is negative

tips_by_hour <- taxi_trips_tips %>% 
  group_by(hour(pickup_time)) %>% 
  summarise(mean_tip=mean(tip_amount),
            std=sd(tip_amount))
  #Grouping by pickup hour and calculating the mean/sd tip each hour
names(tips_by_hour) <- c("hour", "mean_tip", "std")


ggplot(tips_by_hour,
       aes(x=hour,
           y=mean_tip)) +
  geom_bar(stat="identity",
           fill="#AFDEC9") +
  geom_errorbar(aes(x=hour,
                    ymin=mean_tip-std,
                    ymax=mean_tip+std),
                width=0.2) +
  labs(title=glue::glue("The Average Tip Amount Each Hour"),
       x="Hour",
       y="Average Tip (GBP)")




#BY PAYMENT TYPE
tips_by_ptype <- taxi_trips_tips %>% 
  group_by(payment_type) %>% 
  summarise(mean_tip=mean(tip_amount),
            std=sd(tip_amount))
  #Grouping by payment type and calculating the mean and standard
  #deviation of the tip_amount

names(tips_by_ptype) <- c("payment_type", "mean_tip", "std")

ggplot(tips_by_ptype,
       aes(x=payment_type,
           y=mean_tip)) +
  geom_bar(stat="identity",
           fill="#CDAEF5") +
  geom_errorbar(aes(x=payment_type,
                    ymin=mean_tip-std,
                    ymax=mean_tip+std),
                width=0.2) +
  labs(title=glue::glue("The Average Tip Amount by Each Payment Method"),
       x="Payment Method",
       y="Average Tip (GBP)") +
  geom_text(aes(label=round(mean_tip,2)),
            vjust=-0.25,
            hjust=1.6)



#BY NUMBER OF PASSENGERS
tips_by_pax <- taxi_trips_tips %>% 
  filter(!is.na(passenger_count)) %>% 
  group_by(passenger_count) %>% 
  summarise(mean_tip=mean(tip_amount),
            std=sd(tip_amount))
  #filtering out rows with missing passenger count values then
  #grouping by passenger count and calculating the mean/std of
  #the the tip_amount

names(tips_by_pax) <- c("passenger_count", "mean_tip", "std")

ggplot(tips_by_pax,
       aes(x=passenger_count,
           y=mean_tip)) +
  geom_bar(stat="identity",
           fill="#ED85B3") +
  geom_errorbar(aes(x=passenger_count,
                    ymin=mean_tip-std,
                    ymax=mean_tip+std),
                width=0.2) +
  labs(title=glue::glue("The Average Tip Amount by Passenger Count"),
       x="Passenger Count",
       y="Average Tip (GBP)") +
  geom_text(aes(label=round(mean_tip,2)),
            vjust=-0.2,
            hjust=-0.1)
  



#BY PICKUP BOROUGH
tips_by_borough <- taxi_trips_tips %>%
  filter(!is.na(pickup_borough)) %>% 
  group_by(pickup_borough) %>% 
  summarise(mean_tip=mean(tip_amount),
            std=sd(tip_amount))
  #Filtering out rows that have no pickup_borough data then grouping
  #by pickup_borough and calculating the mean/std of the tip_amount

names(tips_by_borough) <- c("pickup_borough", "mean_tip", "std")

ggplot(tips_by_borough,
       aes(x=pickup_borough,
           y=mean_tip)) +
  geom_bar(stat="identity",
           fill="#CFBF69") +
  geom_errorbar(aes(x=pickup_borough,
                    ymin=mean_tip-std,
                    ymax=mean_tip+std),
                width=0.2) +
  labs(title=glue::glue("The Average Tip Amount by Pickup Borough"),
       x="Pickup Borough",
       y="Average Tip (GBP)") +
  geom_text(aes(label=round(mean_tip,2)),
            vjust=-0.2,
            hjust=-0.1)



#TRIP DISTANCE
ggplot(taxi_trips_tips,
       aes(x=trip_distance,
           y=tip_amount)) +
  geom_point(alpha=0.3,
             colour="#D18A77") +
  geom_smooth(colour="#5439FA") +
  labs(title="Tip Amount against Trip Distance",
       x="Trip Distance (miles)",
       y="Tip Amount (GBP)")



#Question3 ----
taxi_trips_no_neg <- taxi_trips_nyc %>% 
  filter(if_any(where(is.numeric),
                function(x) x >= 0))
  #Removing rows where there are any negative values 

vendor_rev <- taxi_trips_no_neg %>% 
  group_by(vendor_id) %>% 
  summarise(total_revenue=sum(total_amount))
  #Grouping the data by vendor_id and calculating the total revenue
  #for each vendor

ggplot(vendor_rev,
       aes(vendor_id,
           total_revenue)) +
  geom_bar(stat = "identity",
           fill="#9C305F") +
  labs(title="Total Revenue by Taxi Vendor",
       x="Vendor ID",
       y="Total Revenue (GBP)") +
  geom_text(aes(label=total_revenue),
            vjust=1.5,
            color="white")
  #Bar showing the total revenue of each vendor




taxi_trips_abs <- taxi_trips %>% 
  mutate(across(is.numeric,
                function(x) x <- abs(x)))
  #SAME PROCESS, however now negative values are turned into
  #their absolute values. This analysis is now assuming
  #that negative values are meant to be positive.

vendor_rev2 <- taxi_trips_abs %>% 
  group_by(vendor_id) %>% 
  summarise(total_revenue=sum(total_amount))

ggplot(vendor_rev2,
       aes(vendor_id,
           total_revenue)) +
  geom_bar(stat = "identity",
           fill="#8C4D66") +
  labs(title="Total Revenue by Taxi Vendor",
       x="Vendor ID",
       y="Total Revenue (GBP)") +
  geom_text(aes(label=total_revenue),
            vjust=1.5,
            color="white")


#Question4 ----
valid_trips <- taxi_trips_nyc %>% 
  filter(payment_type!="7") %>% 
  group_by(vendor_id) %>% 
  summarise(total_rides = n())
  #Filtering our voided trips and calculating the number of trips
  #for each vendor

ggplot(valid_trips,
       aes(vendor_id,
           total_rides)) +
  geom_bar(stat="identity",
           fill="#839FCC") +
  labs(title="The Total Number of Rides for Each Vendor",
       x="Vendor ID",
       y="Total Number of Rides") +
  geom_text(aes(label=total_rides),
            vjust=1.5,
            color="white")


#Question5 ----
time_series <- taxi_trips_nyc %>% 
  filter(vendor_id %in% c(1,2)) %>%
  group_by(pickup_date, vendor_id) %>% 
  summarise(revenue=sum(total_amount))
  #Filtering for trips provided by Green Taxi and Uber then
  #calculating the total revenue for both providers across time

ggplot(time_series,
       aes(x=pickup_date,
           y=revenue,
           colour=vendor_id)) +
  geom_line()
  #There is only ONE trip that occurred in June and August,
  #so they will be filtered in the final graph


time_series2 <- taxi_trips_nyc %>% 
  filter(vendor_id %in% c(1,2),
         pickup_date %within% interval(dmy("01JUL2021"),
                                       dmy("31JUL2021"))) %>% 
  group_by(pickup_date, vendor_id) %>% 
  summarise(revenue=sum(total_amount))
  #This time, filtering for only the trips in July

ggplot(time_series2,
       aes(x=pickup_date,
           y=revenue,
           colour=vendor_id)) +
  geom_line() +
  labs(title="Total Revenue through 2021 for Green Taxi and Uber",
       x="Pickup Date",
       y="Total Revenue (GBP)",
       colour="Vendor ID") +
  theme_light()



#Question6 ----
green_by_type <- taxi_trips_no_neg %>% 
  filter(vendor_id=="1") %>% 
  group_by(trip_type) %>% 
  summarise(total_revenue=sum(total_amount))
  #Filtering for trips provided by Green Taxi then grouping by
  #trip_type and calculating the total_revenue for each type

ggplot(green_by_type,
       aes(x=trip_type,
           y=total_revenue)) +
  geom_bar(stat="identity",
           fill="#83CCC0") +
  labs(title="Total Revenue for Green Taxi by Trip Type",
       x="Trip Type",
       y="Total Revenue (GBP)") +
  geom_text(aes(label=total_revenue),
            vjust=-0.3)

#Question7 ----
green_by_borough <- taxi_trips_nyc %>%
  filter(vendor_id=="1",
         !is.na(pickup_borough)) %>% 
  group_by(pickup_borough) %>%
  summarise(total_trips=n())
  #Filtering for trips by the Green Taxi and filtering out rows with
  #missing pickup_borough data.
  #Then grouping by borough and calculating the number of trips from each

ggplot(green_by_borough,
       aes(pickup_borough,
           total_trips)) +
  geom_bar(stat="identity",
           fill="#334D96") +
  labs(title="The Frequency of Pickup Borough Locations for Green Taxi",
       x="Pickup Borough",
       y="Total Trips") +
  geom_text(aes(label=total_trips),
            vjust=-0.3) +
  theme_classic()


by_borough <- taxi_trips_nyc %>%
  filter(!is.na(pickup_borough)) %>% 
  group_by(vendor_id,
           pickup_borough) %>%
  summarise(total_trips=n())
  #Same process, however now including all vendors. Data is grouped
  #by vendor_id and borough

ggplot(by_borough,
       aes(pickup_borough,
           total_trips,
           fill=vendor_id)) +
  geom_bar(stat="identity",
           position=position_dodge(preserve="single")) +
  labs(title="The Total Number of Trips from Each Borough Across all Vendors",
       x="Pickup Borough",
       y="Total Number of Trips",
       fill="Vendor ID") +
  scale_fill_brewer(palette="Set2")

#Question8 ----
vendor_ts <- taxi_trips_nyc %>% 
  group_by(hour(pickup_time), vendor_id) %>% 
  summarise(total_trips=n())
  #Grouping the dataset by hour of day and vendor_id, then
  #calculating the total rides per hour for each vendor

names(vendor_ts) <- c("hour", "vendor_id", "total_trips")

ggplot(vendor_ts,
       aes(hour,
           total_trips,
           colour=vendor_id)) +
  geom_line() +
  theme_minimal() +
  labs(title="The Frequency of Trips by Hour for each Taxi Vendor",
       x="Hour",
       y="Number of Trips",
       colour="Vendor ID")

#Question9 ----
vendor_disputed <- taxi_trips_nyc %>% 
  group_by(vendor_id) %>% 
  summarise(total_trips=n())
  #Calculating the total number of trips for each vendor

v_d <- taxi_trips_nyc %>% 
  filter(payment_type=="4") %>% 
  group_by(vendor_id) %>% 
  summarise(total_disputed=n())
  #Calculating the total number of DISPUTED trips for each vendor

vendor_disputed <- left_join(vendor_disputed,
                         v_d,
                         by="vendor_id",
                         relationship = "one-to-one")
  #Merging the two subsetted dataframes

vendor_disputed <- vendor_disputed %>% 
  mutate(prop_disputed=(total_disputed / total_trips))
  #Calculating the proportion of trips that are disputed
  #for each vendor

ggplot(vendor_disputed,
       aes(x=vendor_id,
           y=prop_disputed)) +
  geom_bar(stat="identity",
           fill="#B0686E") +
  labs(title="The Proportion of Trips that are Disputed for each Taxi Vendor",
       x="Vendor ID",
       y="Proportion") +
  geom_text(aes(label=round(prop_disputed,4)),
            vjust=-0.2)

            