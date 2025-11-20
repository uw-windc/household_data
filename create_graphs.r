# install needed packages
list.of.packages <- 
  c("tidyverse")

new.packages <- 
  list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]

if(length(new.packages)) 
  install.packages(new.packages, repos = "http://cran.rstudio.com/")

lapply(list.of.packages, library, character.only = TRUE)

shares.plot = function(
        file_path,
        cps.vars.plot = rbind(
                c("hretval","retirement income"),
                c("hdstval","retirement distributions"),
                c("hpenval","pension income"),
                c("hannval","annuities")
                ),
        state_level = FALSE
        ) {
    shares = read.csv(file.path(file_path))

    cps.vars.plot = data.frame(source=cps.vars.plot[,1],
                            description=cps.vars.plot[,2],
                            stringsAsFactors=FALSE)


    #shares_plot = left_join(subset(shares,source %in% cps.vars.plot$source),
    #                        cps.vars.plot,by="source")

    shares_plot = left_join(shares,cps.vars.plot,by="source")

    shares_plot$description = factor(shares_plot$description,
                                    rev(cps.vars.plot$description))
    shares_plot$year = factor(shares_plot$year)

    categories <- factor(c("hh1","hh2","hh3","hh4","hh5"))
    shares_plot$hh = factor(shares_plot$hh,rev(levels(categories)))
    shares_plot$r = factor(shares_plot$r)

    if (!state_level) {
        state_shares <- subset(shares_plot, r %in% "US")
    }
    else {
        state_shares <- subset(shares_plot, !(r %in% "US"))
    }
        


    p = ggplot(state_shares)

    if (state_level) {
        p = p + geom_bar(aes(y=r,x=value,fill=hh),stat="identity")+
            facet_grid(year~description, scales="free")
    }else {
        p = p + geom_bar(aes(y=year,x=value,fill=hh),stat="identity")+
            facet_wrap(~description,nrow=4)
    }
        
    p = p +         
        scale_fill_brewer(palette="Set3") 
        labs(y="Year",x="Share of Total") +
        guides(fill=guide_legend(title="Household Categories",reverse=TRUE))+
        theme(axis.line.x      = element_line(colour="black"),
                axis.line.y      = element_line(colour="black"),
                panel.grid.major = element_blank(),
                panel.grid.minor = element_blank(),
                panel.border     = element_blank(),
                panel.background = element_blank(),
                legend.box.just  = "left",
                legend.key       = element_blank())
    return(p)
}

nipa.cps.plot = function(nipa_cps_path) {

    nipa_cps = read.csv(nipa_cps_path)

    p = ggplot(nipa_cps)+
        geom_bar(aes(x=year,y=pct_diff,fill=category),position="dodge",stat="identity",color="black")+
        scale_fill_brewer(palette="Set3") +
        labs(title="CPS vs. NIPA: Aggregate Income Categories", 
            x="Year",y="% Difference from NIPA")+
        guides(fill=guide_legend(title="Income Category",reverse=FALSE))+
        facet_wrap(~category, ncol=4, scales="fixed")+
        theme(axis.line.x      = element_line(colour="black"),
                axis.line.y      = element_line(colour="black"),
                axis.text.x      = element_text(angle=90),
                panel.grid.major = element_blank(),
                panel.grid.minor = element_blank(),
                panel.border     = element_blank(),
                panel.background = element_blank(),
                legend.box.just  = "left",
                legend.key       = element_blank())

    return(p)
}

nipa.windc.plot = function(nipa_windc_path) {

    nipa_windc = read.csv(nipa_windc_path)

    p = ggplot(subset(nipa_windc, !(windc %in% NA)))+
    geom_bar(aes(x=year,y=pct_diff,fill=category),position="dodge",stat="identity",color="black")+
    scale_fill_brewer(palette="Set3") +
    labs(title="WiNDC vs. NIPA: Aggregate Income Categories", 
        x="Year",y="% Difference from NIPA",
        subtitle="Difference in capital income -- foreign capital ownership, capital gains.") +
    guides(fill=guide_legend(title="Income Category",reverse=TRUE))+
    theme(axis.line.x      = element_line(colour="black"),
            axis.line.y      = element_line(colour="black"),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            panel.border     = element_blank(),
            panel.background = element_blank(),
            legend.box.just  = "left",
            legend.key       = element_blank())

    return(p)
}

counts.plot = function(file_path, state_level = FALSE) {
    count_plot <- read.csv(file.path("cps", paste0("cps_asec_income_counts.csv")))

    ## characterize factors
    categories <- factor(c("hh1","hh2","hh3","hh4","hh5"))
    count_plot$hh = factor(count_plot$hh,rev(levels(categories)))
    count_plot$r = factor(count_plot$r)
    count_plot$year = factor(count_plot$year)

    ## separate shares
    if (!state_level) {
        count_plot <- subset(count_plot, r %in% "US")
    }else{
        count_plot <- subset(count_plot, !(r %in% "US"))
    }

    p = ggplot(count_plot)

    if (state_level) {
        p = p +
            geom_bar(aes(y=r,x=n,fill=hh),stat="identity")+
            labs(y="State",x="Number of Observations") + 
            facet_wrap(~year,nrow=1)
    }else{
        p = p + 
            geom_bar(aes(y=year,x=n,fill=hh),stat="identity")+
            labs(y="Year",x="N")
    }

    p = p + 
        scale_fill_brewer(palette="Set3") +    
        guides(fill=guide_legend(title="Quintile",reverse=TRUE))+
        theme(axis.line.x      = element_line(colour="black"),
                axis.line.y      = element_line(colour="black"),
                panel.grid.major = element_blank(),
                panel.grid.minor = element_blank(),
                panel.border     = element_blank(),
                panel.background = element_blank(),
                legend.box.just  = "left",
                legend.key       = element_blank())

    return(p)
}

