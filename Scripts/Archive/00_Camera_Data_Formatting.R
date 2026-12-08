# ARCHIVED - not part of the reproducible pipeline.
# Original pre-processing script: reads an exiftool metadata export of the camera
# photographs (Cabilla_photo_T10_metadata.csv, not included in this repository) and
# creates the blank scoring sheet (15-minute bins, empty species columns) that was
# then filled in by hand. Kept for provenance; it contains local drive paths.

install.packages("tidyverse")
library(tidyverse)
cam_meta <- read.csv(
  "D:/Cabilla/Data/Sheets/metadata/Cabilla_photo_T10_metadata.csv", #file path
  quote = "",
  stringsAsFactors = FALSE
 ,fileEncoding = "UTF-16LE")

#seperate directory column into area Transect and Cam
cam_meta_split <- cam_meta %>%
  extract(
    Directory,
    into = c("Location", "Transect", "Cam"),
    regex = ".*Cabilla[/\\\\](Ancient|Secondary|Pasture)[/\\\\](T[0-9]+)[/\\\\]([^/\\\\]+).*",
    remove = FALSE)

#reformat timestamp into correct format and add columns for just time and date
cam_meta_split <- cam_meta_split %>%
  mutate(
    DateTime = ymd_hms(gsub("^(\\d{4}):(\\d{2}):(\\d{2})", "\\1-\\2-\\3", DateTimeOriginal)),
    Date = format(DateTime, "%d/%b/%y"),
    Time = format(DateTime, "%H:%M:%S"),
    Timestamp = format(DateTime, "%d/%b/%y %H:%M:%S") ) %>%
  select(!c(DateTimeOriginal, CreateDate,ModifyDate,DateTime,Make,Model,Directory,SourceFile))

#add 15 minute bins
cam_meta_org <- cam_meta_split %>% 
  select(FilePath, FileName, Location, Transect, Cam, Timestamp, Date, Time) %>%
  mutate(
    Timestamp_dt = dmy_hms(Timestamp),
    bin_start_dt = floor_date(Timestamp_dt, unit = "15 minutes"),
    bin_end_dt = bin_start_dt + minutes(15) - seconds(1),
    Bin15 = hour(bin_start_dt) * 4 + minute(bin_start_dt) / 15 + 1,
    bin_start = format(bin_start_dt, "%H:%M:%S"),
    bin_end = format(bin_end_dt, "%H:%M:%S") ) %>%
  select(-Timestamp_dt, -bin_start_dt, -bin_end_dt)

#add species we might see
cam_meta_org <- cam_meta_org %>%
  mutate(
    APSY = NA,
    MIAG = NA,
    MYGL = NA,
    SOAR = NA,
    SOMI = NA,
    NEFO = NA,
    RANO = NA,
    MUER = NA,
    SCCA = NA,
    Comments = "")

cabilla_clean<-cam_meta_org
view(cabilla_clean)
write.csv(
  cabilla_clean,
 "C:/Users/jk814/Downloads/cabilla_T10_clean.csv",
  row.names = FALSE,
  na = "")

