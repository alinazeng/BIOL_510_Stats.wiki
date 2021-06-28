## starter							
	png(filename="Temp_140_2015.png", 										
	    type="cairo", ### this helps with resolution, love it!!											
	    units="in", 											
	    width=8, 											
	    height=6, 											
	    res=300)											
												
## end
        dev.off()

## save to svg	
       library(svglite)	


### plot temeperature using lines														
    ggplot(temp2015, aes(x = doy, y = Temperature)) +  ### will need to see how to plot multiple lines at once														
    geom_line(color = 6,    														
            lwd = 0.8,      														
            linetype = 1)+														
    scale_x_continuous(limits = c(0, 140))+					# only plot a portion of interest									
    geom_smooth()+ 														
    theme_classic()+														
    labs(title = "Arnold Arboretum Daily Temperature, 2015", 														
       subtitle = "Boston,Massachusetts",														
       caption = "Data from Arnold Arboretum Weather Database", 														
       x = "\n Day of Year", y = "Temperature (\u00B0C) \n")     # \n adds space before x and after y axis text														
													
														
### reorder rows														
    order <- c("Breaking leaf buds","Leaves","Increasing leaf size", 														
           "Colored leaves","Falling leaves","Flowers or flower buds","Open flowers",														
           "Pollen release","Fruits","Ripe fruits","Recent fruit or seed drop")														
														
    obs_pheno$pheno_refined <- factor(obs_pheno$pheno_refined,                                    # Change ordering manually														
                                  levels = order)   # works here														
    obs_pheno <- obs_pheno  %>% arrange(factor("pheno_refined", levels = order))														
    obs_pheno$pheno_refined <- factor(obs_pheno$pheno_refined,                                    # Change ordering manually														
                                  levels = order)														
														
### plot bars														
    ggplot(obs_pheno, aes(x = pheno_refined, y = pheno_obs., colour = pheno_refined, fill = pheno_refined)) +														
      geom_bar(position = position_dodge(), stat = "identity") +														
      geom_hline(aes(yintercept = mean(pheno_obs.)),       # Adding a line for mean observation						
             colour = "#9A32CD", linetype = "dashed", size=0.75, show.legend = F) +           # Changing the look of the line                      														
      theme_minimal() +														
      scale_fill_brewer(palette = "PiYG", direction = -1)+   # reverse the order														
      scale_color_brewer(palette = "PiYG", direction = -1)+  										
      ylab("Number of observations\n") +                             														
      xlab("Phenophase")  +														
      coord_cartesian(ylim = c(0, 21000))+						# define axis limit
      theme(axis.text.x = element_text(size = 10, angle = 45, vjust = 1, hjust = 1),  # Angled labels, so text doesn't overlap										
        axis.text.y = element_text(size = 12),														
        axis.title = element_text(size = 14, face = "plain"),                      														
        panel.grid = element_blank(),  														
        legend.position = "none",														
        plot.margin = unit(c(1,1,1,1), units = , "cm"))+														
      labs(title = "Number of Observations for Each Phenophase",														
       #  caption = "placeholder",														
       subtitle = "Mean number of observations in purple dash line")														
														
   ` ggsave(file="test.svg", width=10, height=8)`						# saving svg
														
## facet														
    png(filename="observations_of_each_phenophase_on_each_species_version1_June2.png", 														
    type="cairo", 														
    units="in", 														
    width=14, 														
    height=10, 														
    res=300)														
    ggplot(spp_obs_pheno, aes(x = Scientific_Names, y = pheno_spp_obs., color = Scientific_Names), fill = Scientific_Names) +														
      geom_bar(position = position_dodge(), stat = "identity") +														
      geom_hline(aes(yintercept = mean(pheno_spp_obs.)),       # Adding a line for mean observation														
             colour = "#9A32CD", linetype = "dashed", size=0.5, show.legend = F) +														
      geom_text(aes(label =pheno_spp_obs), size = 3.5, vjust = -0.75, fontface = "bold")+				# add text on top of bar
      theme_classic() +														
        ylab("Number of observations\n") +                             														
        xlab("\n Species")  +														
        facet_wrap(~ pheno_refined, scales = "free_y") +   							# scales = "free_y" # scales = "fixed"
        theme(axis.text.x = element_text(size = 7, angle = 45, vjust = 1, hjust = 1),  # Angled labels, so text doesn't overlap														
              axis.text.y = element_text(size = 10),	# OR 		axis.text.y=element_blank(), 			# hide y axis label
        axis.title = element_text(size = 14, face = "plain"),                      														
        panel.grid = element_blank(),                                          														
        legend.position = "none" ,										# no legend
        plot.margin = unit(c(1,1,1,1), units = , "cm"))+														
        guides(col=guide_legend("Species")) + 						# Set legend title and labels with a scale function
        labs(title = "Number of Observations for Each Phenophase on Each Species",														
       caption = "Species as x-axis",														
       subtitle = "Mean number of observations in dash purple line")														
      dev.off()														
														
### as.character														
      observer_year$observerID <- as.character(observer_year$observerID)	
													
      observer_total <- select(observer_year,c(observerID,observation_total))	
													
      observer_total <- unique(observer_total)														
														
### as.factor														
      observer_year$year <- as.factor(observer_year$year)														
														
### make boxplots														
      png(filename="observations_of_each_indiv_across_years_boxplot.png", 														
    type="cairo", 														
    units="in", 														
    width=8, 														
    height=6, 														
    res=300)														
      ggplot(observer_year, aes(year, observation_year)) +														
        geom_boxplot(fill = "#EEEE00", alpha = 0.8, colour = "#008B45") +														
        # geom_smooth()+														
        theme_classic() +  														
        theme(axis.text.x = element_text(size = 12, angle = 0)) +														
        labs(x = "\n Year", 														
       y = "Number of observation contributed by individual Tree Spotters \n",														
       title = "Contribution of Individual Tree Spotters over 2015-2020")			#  caption = "Bars listed in ascending order")														
      # subtitle = "Out of 334180 observations, 66963 of them document observation of a phenophase occurring")														
      dev.off()														
														
														
## loop and list						
		png(filename="testresolution22.png", 						
		    type="cairo",    ### this helps with resolution A LOT (windows sux)						
		    units="in", 						
		    width=14, 						
		    height=12, 						
		    res=300)						
		# skeleton for plot						
		par(mai=c(1,3,.1,.1), omi=c(1.2,.1,.1,.2))						
		plot(8,10, type="p", cex=.8,pch=21, col="white", bty="L", xlab="Day of Year",						
		     ylab=" ", ylim=c(1,52.5), yaxt='n',xlim=c(80,350),las=1)						
		axis(side=2,at=c(seq(from =3.5, to = 52.5, by = 3.5)),						
		     labels=(paste(rev(df$scientific_names))),las=1, font=3)						
													
														
### to loop the process, first need to create a list of dataframes to perform the loop on. 														
     data_list <- split(df, seq(nrow(df))) 														
														
### populate the plot														
			species <- df$scientific_name																	
			y<-rev(seq(from =3.5, to = 52.5, by = 3.5))																	
			for(i in 1:length(species)){																	
			  lines(c(data_list[[i]]$leafout_mean,data_list[[i]]$col.leaves_mean),c(y[i],y[i]), col="seagreen",lwd=5)																	
			  lines(c(data_list[[i]]$bb_mean,data_list[[i]]$leafout_mean),c(y[i],y[i]), col="palegreen", lwd=5)																	
			  lines(c(data_list[[i]]$col.leaves_mean,data_list[[i]]$leafdrop_mean),c(y[i],y[i]), col="yellow2",lwd=5)																	
			  lines(c(data_list[[i]]$fruit_mean,data_list[[i]]$fruit_ripe_mean),c(y[i]-0.55,y[i]-0.55),col="lightgray", lwd=6)																	
			  lines(c(data_list[[i]]$flower_mean,data_list[[i]]$fruit_mean),c(y[i]-0.55,y[i]-0.55), col="orchid", lwd=5)																	
			  lines(c(data_list[[i]]$fruit_ripe_mean,data_list[[i]]$fruit_drop_mean),c(y[i]-0.55,y[i]-0.55), col="darkorchid", lwd=5)}																	
			legend(300,45, legend=c("budburst","leafout", "senescence","in flower","fruit developing", "ripe fruit"), lty=1.75,lwd=2,col=c("palegreen","seagreen","yellow","orchid","gray","darkorchid"), cex=1.05)																	
			dev.off()																	
																				
														
														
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
														
    png(filename="option1_budburst_5.png", 														
    type="cairo", 														
    units="in", 														
    width=8, 														
    height=6, 														
    res=300)														
    ggplot(subset(dat, phase=="budburst"),														
       aes(quant5clean, quant5unclean, group=year, color=year)) +														
      geom_point() +														
        theme_classic()+														
        scale_color_brewer(palette = "Paired")+  														
        geom_abline(intercept = 0, slope = 1) + 			
        facet_wrap(Scientific_Names~., scales="free")+														
        guides(col=guide_legend("Year")) + 														
        abs(  x = "\n 5% Quantile Clean", 														
          y = "5% Quantile Unclean \n",														
          title = "Budburst",														
          #  caption = "placeholder")														
          subtitle = "5% Quantile")														
          dev.off()														
