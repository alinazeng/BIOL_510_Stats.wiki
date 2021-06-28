## Libraries			
			
     library(plyr)			
     library(dplyr)			
     library(tidyr)			
     library(lubridate)		# generate doy	
     library(weathermetrics)			
     library(ggplot2)			
     library(dygraphs)			
     library(Cairo)			
     library(webshot)			
     library(svglite)		# export svgs	
     library(viridis)			
			

***


### set working directory										
     setwd("C:/Users/alina/Documents/git/~")										
										
### import data										
     d <- read.csv("input/individual_phenometrics_data.csv", header=TRUE) 										
										
### export data										
     write.csv(phenos_cleaned, file="output/clean_treespotters_allphenodata_May_18.csv", row.names=FALSE)					

***


# Commands													
													
## housekeeping													
     rm(list=ls()) 													
     options(stringsAsFactors = FALSE)											
													
													
													
## rename													
     bb <- rename(d, lat=Latitude,long=Longitude,elev=Elevation_in_Meters, 		
						
             year=First_Yes_Year, month=First_Yes_Month, 		
						
             day=First_Yes_Day, doy=First_Yes_DOY, 			
					
             numYs=Multiple_Observers, phase=Phenophase_Description, 	
							
             id=Individual_ID, genus=Genus, species=Species)								
												
													
## select													
     bb.pheno<- dplyr::select(bb, genus, species, Common_Name, phase, lat, long, elev, year, doy, numYs, id)								
													
## ifelse													
     bb.pheno$phase<-ifelse(bb.pheno$phase=="Breaking leaf buds", "budburst", bb.pheno$phase)	
												
     bb.pheno$phase<-ifelse(bb.pheno$phase=="Leaves", "leafout", bb.pheno$phase)			
										
     bb.pheno$phase<-ifelse(bb.pheno$phase=="Flowers or flower buds", "flowers", bb.pheno$phase)													
													
     phenos$yr.end <- ifelse(phenos$year%in%c(2016, 2020), 366, 365)													
																									
													
## filter													
     bb.pheno<-filter(bb.pheno, numYs>0) # number of observers greater than zero							
													
## duplicated													
     doy_pheno<-doy_pheno[!duplicated(doy_pheno),]													
													
## slice													
     doy_pheno <- bb.pheno%>% 		
											
     group_by(id, phase, year) %>%   ## group by id, phase, year so that the first Yes will be recorded by individuals according to phases and years
													
     slice (which.min(doy))			# I group each individual by phenophase and year to find the first observation (using the slice function)										
													
## subset													
     colstokeep<-c("genus", "species", "id","year", "phase","lat", "long", "elev", "doy")
													
     phenos<-`subset`(doy_pheno, select=colstokeep)													



## last														
     phenos$last.obs<-ave(phenos$leafdrop, phenos$id, phenos$year, FUN=last)														> > ave()-> looks at all the arguments it contains, and call the function at this end														
     phenos$last.obs<-ifelse(is.na(phenos$last.obs), ave(phenos$col.leaves, phenos$id, phenos$year, `FUN=last`), phenos$last.obs)														
> > if last observation for leaf drop is NA, then record the last day for leaf changing color														
														
## is.na														
     phenos<-phenos[!is.na(phenos$budburst),]														
     phenos<-phenos[!is.na(phenos$leafout),]														
     phenos<-phenos[!is.na(phenos$last.obs),]														
														
## getting rid of rows														
     phenos_cleaned <- subset(phenos,phenos$leafout != "282")														
														
## getting rid of columns														
     names <- dplyr::select(names, -c(4:19))														
     names <- dplyr::select(names, -Scientific_Name)														
														
## joining columns using paste														
     phenodata$scientific_names <- with(phenodata, `paste`(genus, species, sep = " ")														
														
## separate column														
     library(tidyr)														
     names <- names %>% 														
     tidyr::separate(Plant_Nickname, c("Plant_ID", "Species_Nickname"), sep = ", ", 														
                  remove = FALSE) 														
														
## group_by														
     phenodata_grouped <- `group_by`(phenodata, scientific_names, year)														
														
## summarize														
     summary_bb <- summarise(phenodata_grouped, bb_mean = mean(budburst, na.rm=TRUE))														
     summary_flower <- summarise(phenodata_grouped, flower_mean = mean(flowers, na.rm=TRUE))														
     summary_fruit <- summarise(phenodata_grouped, fruit_mean = mean(fruits, na.rm=TRUE))														
														
## full_join														
     pheno_means <- (full_join(full_join(full_join(full_join(full_join														
                        (full_join(summary_bb, summary_flower),summary_fruit), 		
												
                         summary_leafout), summary_col.leaves),summary_leafdrop), 
														
                         summary_last_obs ))														
													
														
## round														
     pheno_means <- pheno_means %>% mutate_if(is.numeric, ~round(., 0))               # https://stackoverflow.com/questions/27613310/rounding-selected-columns-of-data-table-in-r														
														
     pheno_means$bb_mean <- round(pheno_means$bb_mean, digits=0)														
     pheno_means$flower_mean <- round(pheno_means$flower_mean, digits=0)														
     pheno_means$fruit_mean <- round(pheno_means$fruit_mean, digits=0)														
     pheno_means$leafout_mean <- round(pheno_means$leafout_mean, digits=0)														
														
														
### Important: need to use Plant_ID to reassign Peters Hill Route														
     d[d$Plant_ID %in% c("1323-82*A","16611*F","16611*J","16611*K",														
                                                      "16611*O","689-2010*A","611-2010*A","22099*A","12651*I","17538*A",														
                                                      "1104-81*A"), ]$Route_Name <- "Peters Hill Route"  														
														
## case_when														
     d <- d %>%   # overwriting our data frame 														
       mutate(Route_Name =   # creating our new column	
													
           case_when(Genus == "Fagus" ~ "Beech Route",			
											
                     Genus == "Betula" ~ "Birch Route",		
												
                     Genus == "Carya" ~ "Hickory Route",	
													
                     Genus %in% c("Tilia", "Aesculus") ~ "Linden North Woods Route",	
													
                     Genus == "Acer" ~ "Maple Route",			
											
                     Genus == "Quercus" ~ "Oak Route",			
											
                     Genus %in% c("Vaccinium","Viburnum","Hamamelis") ~ "Shrub Route"))														
														

### count observations															
     indiv_obs  <- d %>%								
     group_by(Individual_ID) %>%								
     summarise("indiv_obs#" = length(Individual_ID))								
															
### make a column for year when given YYYY-MM-DD								
     bb$Observation_Date <-` as.Date`(bb$Observation_Date)								
								
     bb <- mutate (bb,								
                year = as.numeric(format(bb$Observation_Date, format = "%Y")),		
						
                month = as.numeric(format(bb$Observation_Date, format = "%m")),		
						
                day = as.numeric(format(bb$Observation_Date, format = "%d")))								
								
### count using table								
     pheno_grouped <- bb.pheno %>% group_by(phase)						# when grouping is needed	
	
     occurence <- as.data.frame(table(unlist(pheno_grouped$Phenophase_Status)))								
								
     occurence <- as.data.frame(table(unlist(bb.pheno$Phenophase_Status)))								
								
### changing mm/dd/yyyy into yyyy-mm-dd								
     data$yyyy_mm_dd <- as.Date(data$mmddyyyy,"%m/%d/%Y")								
								
### convert time to year, month, date								
     data <- mutate (data,								
                year = as.numeric(format(data$yyyy_mm_dd, format = "%Y")),	
							
                month = as.numeric(format(data$yyyy_mm_dd, format = "%m")),	
							
                day = as.numeric(format(data$yyyy_mm_dd, format = "%d")))								
								
### create a column for DOY using yday								
     data <- data %>% 								
     mutate("doy"=yday(yyyy_mm_dd))								
								
### convert temperature to Celsius								
     data$daily_temp_C <- fahrenheit.to.celsius(data$daily_temp_F)		
						
     data$daily_temp_soil_C <- fahrenheit.to.celsius(data$daily_temp_soil_F)		
			
     data$daily_dew_point_C <- fahrenheit.to.celsius(data$daily_dew_point_F)								
								
								
### Using Dygraph package for fun								
     dygraph(temp2015, main = "Arnold Arboretum Daily Temperature, 2015", 								
        xlab = "Day of Year", ylab = "Temperature (\u00B0C)" )		
     webshot("file:///C:/Users/alina/Downloads/temp2015_dygraph.html", "lala.png")						
> > too bad Idk how to export this kind of interactive plots other than to HTML								
> > at the moment I only know to take a screenshot of the html, which isnt helpful								
    								

### quantile														
    datsummcl <-														
    ddply(cl, c("Scientific_Names", "phase", "year", "id"),														
        summarise,														
        quant5 = quantile(doy, 0.05, na.rm=TRUE),														
        quant50 = quantile(doy, 0.5, na.rm=TRUE),														
        quant95 = quantile(doy, 0.95, na.rm=TRUE),														
    )														
														
    datsummuncl <-														
       ddply(uncl, c("Scientific_Names", "phase", "year", "id"),														
        summarise,														
        quant5 = quantile(doy, 0.05, na.rm=TRUE),														
        quant50 = quantile(doy, 0.5, na.rm=TRUE),														
        quant95 = quantile(doy, 0.95, na.rm=TRUE),														
    )														
														
### merge														
    dat <- merge(datsummcl, datsummuncl,														
             by=c("Scientific_Names", "phase", "year", "id"),														
             suffixes=c("clean", "unclean"), all.x=TRUE, all.y=TRUE)	