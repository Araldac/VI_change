###############################################################################
# Project: Intersnship UNIL 2025
# Athor: Aitana
# Description: Trade Data add the trade information for each observation
# Date: 03/12/2025
###############################################################################

## Load arguments ####
args <- commandArgs(trailingOnly = TRUE)
occurrences <-args[1]
sumimport <- args[2]
territories <- args[3] # territories that belong to another country, and that country
output <- args[4]


################################################################################
#Functions
################################################################################

"assign_trade"<-function(data, sum_import){
  country_data<-unique(data$ISO)

  for (c in country_data){
    if (c %in% sum_import$ISO3){
    data$trade[data$ISO == c & data$S =="S1"]<-sum_import$Sum[sum_import$year == 1970 & sum_import$ISO3 ==c]
    data$trade[data$ISO == c & data$S =="S2"]<-sum_import$Sum[sum_import$year == 2014 & sum_import$ISO3 ==c]
    }
    else {
      data$trade[data$ISO == c & data$S =="S1"]<-NA
      data$trade[data$ISO == c & data$S =="S2"]<-NA 
      
    }
  }
  
  return(data)
}

################################################################################
#Code
################################################################################

#### #### Read data #### ####
LH_C_B <- read.csv(occurrences)
all_c_year_sumimport <- read.csv(sumimport)

#### #### Re-assign ISo and BEN #### #### 
# Re-assign some of the countries name
LH_C_B$ISO[LH_C_B$ISO == "TUSC"] <- "ITA"
LH_C_B$ISO[LH_C_B$ISO == "NA"] <- NA

 LH_C_B$ISO[LH_C_B$BEN== "BEN20190"]<-"IDN" #Malaku Islands as Indonesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20594"]<-"IDN" #Riau Islands as Indonesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20570"]<-"IDN" #Lesser Sunda Islands as Indonesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20568"]<-"RUS" #Kuril islands as Russian Empire USSR
 LH_C_B$ISO[LH_C_B$BEN== "BEN20560"]<-"GRC" #ionian silands as greece
 LH_C_B$ISO[LH_C_B$BEN== "BEN20561"]<-"MEX" #ISlas Marias as mexico
 LH_C_B$ISO[LH_C_B$BEN== "BEN20345"]<-"PNG" #Bismark archipelago as papua new guinea
 LH_C_B$ISO[LH_C_B$BEN== "BEN20607"]<-"PNG" #Trobriand islands aS papua new guinea
 LH_C_B$ISO[LH_C_B$BEN== "BEN20569"]<-"LA" #Lesser Antilles islands
 LH_C_B$ISO[LH_C_B$BEN== "BEN20126"]<-"ATF" #Europa Island: French Southern Territories (merged with France below)

 # Other island regions with no country code in Antmaps (ISO "NA"), assigned to their country as above.
 # Without this they get no trade value, and since most of their points are presences,
 # the missing value itself would become a signal for presence
 LH_C_B$ISO[LH_C_B$BEN== "BEN20555"]<-"ECU" #Galapagos Islands as Ecuador
 LH_C_B$ISO[LH_C_B$BEN== "BEN20011"]<-"IND" #Andaman and Nicobar Islands as India
 LH_C_B$ISO[LH_C_B$BEN== "BEN20586"]<-"JPN" #Ogasawara Islands as Japan
 LH_C_B$ISO[LH_C_B$BEN== "BEN20587"]<-"JPN" #Oki Islands as Japan
 LH_C_B$ISO[LH_C_B$BEN== "BEN20597"]<-"JPN" #Satsunan Islands as Japan
 LH_C_B$ISO[LH_C_B$BEN== "BEN20606"]<-"AUS" #Torres Strait Islands as Australia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20588"]<-"ITA" #Pantelleria Island as Italy
 LH_C_B$ISO[LH_C_B$BEN== "BEN20589"]<-"ITA" #Pelagie Islands as Italy
 LH_C_B$ISO[LH_C_B$BEN== "BEN20591"]<-"ITA" #Pontine Islands as Italy
 LH_C_B$ISO[LH_C_B$BEN== "BEN20610"]<-"ITA" #Tuscan Archipelago as Italy
 LH_C_B$ISO[LH_C_B$BEN== "BEN20556"]<-"TUN" #Galite Islands as Tunisia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20553"]<-"IDN" #Enggano Island as Indonesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20567"]<-"IDN" #Krakatau Islands as Indonesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20605"]<-"IDN" #Thousand Islands (north of Jakarta) as Indonesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20573"]<-"PNG" #Louisiade Archipelago as Papua New Guinea
 LH_C_B$ISO[LH_C_B$BEN== "BEN20546"]<-"RUS" #Commander Islands as Russia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20593"]<-"MEX" #Revillagigedo Islands as Mexico
 LH_C_B$ISO[LH_C_B$BEN== "BEN20571"]<-"KIR" #Line Islands as Kiribati
 LH_C_B$ISO[LH_C_B$BEN== "BEN20590"]<-"KIR" #Phoenix Islands as Kiribati
 LH_C_B$ISO[LH_C_B$BEN== "BEN20536"]<-"PYF" #Austral Islands as French Polynesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20557"]<-"PYF" #Gambier Islands as French Polynesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20577"]<-"PYF" #Marquesas Islands as French Polynesia
 LH_C_B$ISO[LH_C_B$BEN== "BEN20609"]<-"PYF" #Tuamotu Islands as French Polynesia
 # Mascarene Islands: Reunion lies west of 56.5 E, Mauritius and Rodrigues east of it
 LH_C_B$ISO[LH_C_B$BEN== "BEN20578" & LH_C_B$decimallongitude <  56.5]<-"REU" #Reunion (merged with France below)
 LH_C_B$ISO[LH_C_B$BEN== "BEN20578" & LH_C_B$decimallongitude >= 56.5]<-"MUS" #Mauritius and Rodrigues
 LH_C_B$ISO[LH_C_B$BEN== "BEN20543"]<-"IOT" #Chagos Archipelago: British Indian Ocean Territory (merged with the UK below)
 # No usable trade data, and not part of another country: left without a trade value
 LH_C_B$ISO[LH_C_B$BEN== "BEN20273"]<- NA #Micronesia (Yap): almost no FSM data in the trade data
 LH_C_B$ISO[LH_C_B$BEN== "BEN20542"]<- NA #Caroline Islands: almost no FSM data in the trade data
 LH_C_B$ISO[LH_C_B$BEN== "BEN20599"]<- NA #Senkaku Islands (uninhabited, disputed)

 # Lesser Antilles: the trade table's "LA" only covers the independent islands (Antigua and
 # Barbuda, Barbados, Dominica, Grenada, Saint Kitts and Nevis, Saint Lucia, Saint Vincent).
 # Points on the other islands of this Antmaps region get their own territory's code,
 # using a box of longitude and latitude around each island. Sint Maarten, Saba, Sint Eustatius
 # and Bonaire get Curacao's code: until 2010 their trade is in the Netherlands Antilles series,
 # which the trade table gives to Curacao (see Trade_HistoricalInterpolated.R)
 la_islands <- read.table(header = TRUE, text = "
   ISO lon_min lon_max lat_min lat_max name
   GLP -61.85  -61.00  15.80   16.55   Guadeloupe
   MTQ -61.25  -60.80  14.35   14.90   Martinique
   BLM -62.92  -62.78  17.85   17.97   Saint_Barthelemy
   MAF -63.17  -63.05  18.045  18.13   Saint_Martin_French_part_west
   MAF -63.05  -62.98  18.058  18.13   Saint_Martin_French_part_east
   CUW -63.17  -63.05  17.98   18.045  Sint_Maarten_Dutch_part_west
   CUW -63.05  -62.98  17.98   18.058  Sint_Maarten_Dutch_part_east
   CUW -63.30  -62.90  17.45   17.68   Saba_and_Sint_Eustatius
   CUW -68.45  -68.15  12.00   12.35   Bonaire
   CUW -69.20  -68.70  12.00   12.40   Curacao
   ABW -70.10  -69.85  12.40   12.65   Aruba
   VIR -65.10  -64.65  18.25   18.375  Saint_Thomas_and_Saint_John
   VIR -64.95  -64.55  17.65   17.80   Saint_Croix
   VGB -64.85  -64.25  18.375  18.80   British_Virgin_Islands
   VGB -64.65  -64.25  18.25   18.375  British_Virgin_Islands_south_of_Tortola
   AIA -63.45  -62.90  18.15   18.62   Anguilla
   MSR -62.27  -62.10  16.65   16.85   Montserrat
 ")
 for (k in seq_len(nrow(la_islands))) {
   on_island <- LH_C_B$BEN %in% "BEN20569" &
     LH_C_B$decimallongitude >= la_islands$lon_min[k] & LH_C_B$decimallongitude <= la_islands$lon_max[k] &
     LH_C_B$decimallatitude >= la_islands$lat_min[k] & LH_C_B$decimallatitude < la_islands$lat_max[k]
   LH_C_B$ISO[on_island] <- la_islands$ISO[k]
 }

 # Territories that belong to another country and have no trade data of their own for both
 # periods were merged with their country in the trade table (Trade_HistoricalInterpolated.R),
 # so their points get the country's code, and its trade (e.g. Reunion -> France)
 territories_df <- read.csv(territories)
 owner_of <- setNames(territories_df$owner, territories_df$ISO3)
 merged <- LH_C_B$ISO %in% names(owner_of) & ! LH_C_B$ISO %in% all_c_year_sumimport$ISO3
 cat("Points given the trade of the country their territory belongs to:\n")
 print(table(LH_C_B$ISO[merged]))
 LH_C_B$ISO[merged] <- unname(owner_of[LH_C_B$ISO[merged]])


# check the data
cat("For S1 :\n")
cat("       -Presences", sum(nrow(LH_C_B[LH_C_B$S == "S1" & LH_C_B$Occurrence == 1, ])), "\n")
cat("       -Absences", sum(nrow(LH_C_B[LH_C_B$S == "S1" & LH_C_B$Occurrence == 0, ])), "\n" )
cat("\n")
cat("For S2 :\n")
cat("       -Presences", sum(nrow(LH_C_B[LH_C_B$S == "S2" & LH_C_B$Occurrence == 1, ])), "\n")
cat("       -Absences", sum(nrow(LH_C_B[LH_C_B$S == "S2" & LH_C_B$Occurrence == 0, ])), "\n" )


# apply trade information
LH_C_B_PP <- assign_trade(LH_C_B, all_c_year_sumimport)
cat("\nPoints without a trade value, by country code:\n")
print(table(LH_C_B_PP$ISO[is.na(LH_C_B_PP$trade)], useNA = "ifany"))


write.csv(LH_C_B_PP,  output)