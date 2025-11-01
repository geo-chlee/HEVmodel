# Load necessary library
library(httr)

load("d:/data_discharge/tbl_fmt2.rdata")
site_list<-unique(tbl_fmt2$site_no)
i<- 1
for (stn_no in site_list){
# Define the API URL
url <- paste0("https://waterservices.usgs.gov/nwis/site/?site=",stn_no,"&format=rdb")

# Download and read the content
response <- GET(url)
content_text <- content(response, "text")

# Read as lines
lines <- unlist(strsplit(content_text, "\n"))

# Remove comment lines (starting with "#")
data_lines <- lines[!grepl("^#", lines)]

# Read the cleaned data into a data frame
# First line: header, Second line: format, Remaining lines: data
if (i==1){
df <- read.table(text = paste(data_lines[c(1,3)], collapse = "\n"), 
                 header = TRUE, sep = "\t", stringsAsFactors = FALSE)
}else{
  df<- rbind(df,read.table(text = paste(data_lines[c(1,3)], collapse = "\n"), 
                           header = TRUE, sep = "\t", stringsAsFactors = FALSE))
}
i<-i+1
} # end loop

# Print the result
print(df)

df$site_no_full <- site_list

# Merge Site information

library(dplyr)
stn_info <- read.csv("d:/data_discharge/station_list.csv")

df_complete <- left_join(stn_info,df,by=join_by(STAID==site_no))
df_complete <- df_complete[!is.na(df_complete$dec_lat_va),]

# Export
#write.csv(df_complete,"d:/data_discharge/station_list_georef.csv",row.names=F)



