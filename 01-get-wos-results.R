# DOESNT WORK
# 01-get-wos-results.R ---------------#
# Search WoS
# Get results
# Save
# (Code from J. Gephart // GitHub)
# ------------------------------------#

## Load packages
library(here)
library(tidyverse)
library(wosr)
library(ggplot2)

## 

# Must have IP-based access to WOS API or login/password
SID <- wosr::auth(username = NULL, password = NULL)

test <- httr::content(SID)


# Break up request
years <- rep(2008:2019)
years <- sort(years)

search_p1 <- c('"climate varia*" OR "environment* varia*" OR "shock*" OR "propagat*" OR "weather" OR "extreme event*" OR "disaster*"')

search_p2<- c('"crop*" OR "livestock" OR "fish*" OR "food*"')

search_p3 <- c('"production" OR "nutrition*" OR "security" OR "diet*" OR "access" OR "availability" OR "system" OR "supply" OR "trade" OR "price transmission" OR "price volatility"')

search_p4 <- c('"food web*"')

queries <- paste("TS = (((", search_p1, ") AND (", search_p2, ") AND (", search_p3, ")) NOT (", search_p4, ")) AND PY = ", sep = "")

queries <- paste(queries, years, sep = "")

names(queries) <- (paste("search", 1:length(queries), sep = ""))

refs <- pull_wos_apply(queries, sid = SID)

#saveRDS(refs, file = "refs_search6_28Jun19.rds")




# Convert list to dataframe
df <- data.frame(publication = refs$publication)

#write.csv(df, "food_variability_refs_28Jun19.csv", row.names = FALSE)

# CHECK: (doesn't work)
pull_wos(queries[1],
         sid = auth(NULL, NULL))

