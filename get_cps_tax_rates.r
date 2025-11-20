
# ------------------------------------------------------------------------------
# grab labor and capital income tax rates from taxsim v35
# ------------------------------------------------------------------------------

cat("constructing income tax rates...\n")

# taxes defined:
#  tl                   tax rate - labor income tax
#  tfica                tax rate - fica tax
#  tk                   tax rate - capital income tax
#  tp                   tax rate - payroll tax
#  tc                   tax rate - consumption tax
#
# personal income taxes:
#  uses data from the cps to drive nber's taxsim model to obtain earnings
#  weighted average effective marginal labor income tax rates by state and
#  implan household groupings. personal income taxes on capital income are
#  aggregated to national level effective marginal tax rates.
#
# corporate income tax:
#  hard coded from cbo study on effective tax rate.
#
# payroll tax:
#  the payroll tax is set to zero in the default version of the model. both the
#  employee and employer parts of the fica tax are defined using tfica to
#  capture the cap on social security taxes, but this tax rate is kept in the
#  model in case there is a future need to break out medicare taxes from fica.
#
# consumption tax:
#  the consumption tax rate is set to zero in the default version of the model.
#  sales and excise taxes are included in the implan defined production tax
#  rates.
#
# notes on using the cps with nber's taxsim:
#  1. requires the cpsR package to easily grab the cps data from census and 
#     import into r
#
#  2. uses the cps imputation of non-salt deductions for federal taxes when
#     possible
#
#  3. it is not clear if child cares expenses are included in the cps imputed
#     deductions so we include them by sharing them out to tax units in a
#     household based on share of dependents younger than 13
#
#  4. there have been concerns previously raised about the validity of the cps
#     variable linking dependents to tax filer (dep_stat) and the number of
#     non-filers/non-dependents with earnings. we have looked at both and in the
#     2021 asec version they appear reasonable but one should proceed with
#     caution.
#
#  5. we produce the rate disaggregated to the state level for use with our
#     application as they are aggregated up to a much more aggregated resolution
#     both in terms of space and households later in our workstream. care should
#     be taken using the rates at the state level, especially for the lowest
#     income household groups.
#



# ------------------------------------------------------------------------------
# set general parameters
# ------------------------------------------------------------------------------

# year of tax data calculated
year = 2016


# install needed packages
list.of.packages <- 
  c("tidyverse","cpsR","survey","bea.R")

new.packages <- 
  list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]

if(length(new.packages)) 
  install.packages(new.packages, repos = "http://cran.rstudio.com/")

lapply(list.of.packages, library, character.only = TRUE)


# cps and bea api keys
cps.key = "a69b1c9f95e30d420fcef94d191d649a340ca7f3"
bea.key = "12C8FE9E-DF75-4515-B170-296AB4E9AB93"

# household income bins in 2016 data

hh.inc = read.csv("cps/household_income_bins.csv")
hh.inc = hh.inc[ hh.inc[['year']] == year, ]
hh.inc$year = NULL

# national taxable capital income by type from irs soi 1040 line item totals
# https://www.irs.gov/pub/irs-soi/16inlinecount.pdf
# thousands of dollars
# hard coded as these are only available as a pdf
interest            = 96640233
ordinary.dividends  = 254065327
qualified.dividends = 202033967
prop.income         = 706486715
cap.gains.1040      = 614215455
business.income     = 328082028

# personal exemption for the tax year under consideration
pexemp = 4050

# standard deduction for head of household for the tax year under consideration
hh.std.deduct = 9300

# standard deduction for single or married filing separately
si.std.deduct = 6300

# standard deduction for married filing jointly for the tax year under
# consideration
mar.std.deduct = 12600

# url for nber's taxsim
taxsim_url = "https://taxsim.nber.org/taxsim35/redirect.cgi"  # version 35



# ------------------------------------------------------------------------------
# load the cps asec data
# ------------------------------------------------------------------------------

# list of cps march supplement variables needed to create the sample returns
# ptotval (total income), dbtn_val, ann_val, pnsn_val (pension/ira distributions),
# cap_val (used to impute capital gains tax) not available in 2017 asec
cps_vars = c("dep_stat", "filestat", "agi", "a_maritl", "ptotval", "ss_val",
             "ssi_val", "h_year", "gestfips", "a_age", "h_seq", "a_lineno",
             "a_spouse", "wsal_val", "semp_val", "frse_val", "hiemp", "phip_val",
             "rtm_val", "div_val", "int_val", "rnt_val", "oi_val", "ed_val",
             "srvs_val", "dsab_val", "uc_val", "paw_val", "wc_val", "vet_val",
             "csp_val", "fin_val", "tax_inc", "marsupwt", "statetax_a",
             "htotval", "prop_tax")

# download and process the cps march supplement for the year after the benchmark
# year since income questions on the supplement are for the previous year
cpsasec = get_asec(year+1, vars = cps_vars, key = cps.key, tibble=FALSE)

# remove entries that have missing values
h_ids = cpsasec %>%
        filter(semp_val == -9999 |
               frse_val == -9999 |
               rnt_val == -9999 |
               htotval == -9999) %>%
        select(h_seq)
print(paste0("Removing ", 
             signif(nrow(h_ids)/length(unique(cpsasec$h_seq))*100,2), 
             "% of households due to missing data"))
cpsasec = cpsasec %>%
          filter(!(h_seq %in% h_ids$h_seq))

# on rare occasion there can be households that have wages that are order of 
# magnitudes above the total household income, while theoretically possible
# the cps asec entries meeting this criteria appear to have inconsistencies that
# can't explain the relative magnitudes and are therefore, dropped
h_ids = cpsasec %>%
        filter(wsal_val > 0 & wsal_val > 100*htotval) %>%
        select(h_seq)
print(paste0("Removing ",
             signif(nrow(h_ids)/length(unique(cpsasec$h_seq))*100,2), 
             "% of households due to inconsistent income data"))
cpsasec = cpsasec %>%
          filter(!(h_seq %in% h_ids$h_seq))



# ------------------------------------------------------------------------------
# check for clear problems with filestat and dep_stat
# ------------------------------------------------------------------------------

# concerns have previously been raised about the number of non-filers in the cps
# here we check the percentage of non-filer that are not declared as dependents
# and also have income that would suggest that maybe they should be filing

# check the number of dependents also listed as filers - some may be legit, but
# worth checking
print(paste0("Percent of dependents listed as filers: ",
             signif(sum(cpsasec$dep_stat>0 & cpsasec$filestat<6)/
                      sum(cpsasec$dep_stat>0)*100,2),"%"))

# check the number of dependents also listed as filers but with income less
# than the standard deduction - not impossible but a concern if this is large
print(paste0("Percent of dependents listed as filers w/ income less than ",
             "standard deductino: ",
             signif(sum(cpsasec$dep_stat>0 & cpsasec$filestat<6 &
                          cpsasec$agi<hh.std.deduct)/
                      sum(cpsasec$dep_stat>0)*100,2),"%"))

# number of non filers that are also not a dependent
non.filer.non.dependent = sum(cpsasec$filestat==6 & cpsasec$dep_stat==0)

# number of single or head of households that are non filers and not a dependent
# and whose income obviously exceeds the threshold for filing - this doesn't
# distinguish between single and head of household so may falsely throw away
# issues for singles
single.issues = sum(cpsasec$a_maritl>3 & cpsasec$filestat==6 &
                      cpsasec$dep_stat==0 &
                      (cpsasec$ptotval-cpsasec$ss_val-cpsasec$ssi_val)>
                      (pexemp+hh.std.deduct))

# number of married persons that are non filers and not a dependent
# and whose income obviously exceeds the threshold for filing - this assumes
# all married couple file jointly
married.issues = sum(cpsasec$a_maritl<=3 & cpsasec$filestat==6 &
                       cpsasec$dep_stat==0 &
                       (cpsasec$ptotval-cpsasec$ss_val-cpsasec$ssi_val)>
                       (pexemp*2+mar.std.deduct))

print(paste0("Percent of non-filer non-dependent cases that may be problems: ",
             signif((married.issues+single.issues)/
                      non.filer.non.dependent,2)*100,"%"))



# ------------------------------------------------------------------------------
# state and year
# ------------------------------------------------------------------------------

# taxsimid  case id (arbitrary, but must be a non-negative numeric)
# just use the row in the cps asec data so we can map it back if needed
cpsasec$taxsimid = 1:nrow(cpsasec)

# yeartax   year
# asec data is for the preceeding year so set the tax year to the previous year
cpsasec$yeartax = cpsasec$h_year-1

# state     soi codes
# add the state soi code to the data using the fips codes
cpsasec$state = factor(cpsasec$gestfips,levels=c( 1L, 2L, 4L, 5L, 6L, 8L, 9L,
                                                  10L,11L,12L,13L,15L,16L,17L,
                                                  18L,19L,20L,21L,22L,23L,24L,
                                                  25L,26L,27L,28L,29L,30L,31L,
                                                  32L,33L,34L,35L,36L,37L,38L,
                                                  39L,40L,41L,42L,44L,45L,46L,
                                                  47L,48L,49L,50L,51L,53L,54L,
                                                  55L,56L),
                       labels=1:51)



# ------------------------------------------------------------------------------
# create marital status and ages
# ------------------------------------------------------------------------------

# mstat     marital status
#             1. single or head of household (unmarried)
#             2. joint (married)
#             6. separate (married)
#             8. dependent taxpayer (typically child with income)
#             head of household status is determined by taxsim
cpsasec$mstat = 1
cpsasec$mstat[cpsasec$filestat %in% 1:3] = 2
cpsasec$mstat[cpsasec$filestat==5 & cpsasec$dep_stat>0] = 8
cpsasec$mstat[cpsasec$filestat==6] = 0

# make sure that any dependent filing a tax return is not counted as a dependent
# on anyone else's tax return by removing them as a dependent
cpsasec$dep_stat[cpsasec$filestat<6] = 0

# page      age of primary taxpayer
cpsasec$page = cpsasec$a_age

# find the record associated with each spouse - doing this once allows for
# faster processing later on when we need reference spouses
cpsasec$id = cpsasec$h_seq*10000+cpsasec$a_lineno
temp = merge(data.frame(id=cpsasec$id),
             data.frame(id=cpsasec$h_seq*10000+cpsasec$a_spouse,
                        x=1:nrow(cpsasec)),
             sort=FALSE,all.x=TRUE)
names(temp)[names(temp)=="x"] = "spouse_row"
cpsasec = merge(cpsasec,temp,all.x=TRUE,sort=FALSE)

# sage      age of spouse (or zero)
cpsasec$sage = cpsasec$a_age[cpsasec$spouse_row]
cpsasec$sage[is.na(cpsasec$sage)] = 0

# make sure that spouse age is populated for anyone filing jointly
if (any(cpsasec$filestat<=3 & cpsasec$sage==0))
  warning("not all spouse ages populated")

# make sure that spouse age is not populated for anyone not filing jointly
if (any(cpsasec$filestat %in% c(4,5) & cpsasec$sage>0,na.rm=TRUE))
  warning("not all married couples filing jointly")

# make sure that spouse age of a spouse matches the primary's age
if (any(cpsasec$page!=cpsasec$sage[cpsasec$spouse_row],na.rm=TRUE))
  warning("mismatch in spouse ages")



# ------------------------------------------------------------------------------
# get number of dependents by age
# ------------------------------------------------------------------------------

# this is not the most straightforward way to code this process, but using a for
# loop here or sapply is painfully slow

# get the row of the person claiming each dependent and store that with the
# dependent record
temp = merge(data.frame(id=(cpsasec$h_seq*10000+
                              cpsasec$dep_stat)[cpsasec$dep_stat>0]),
             data.frame(id=cpsasec$h_seq*10000+cpsasec$a_lineno,
                        x=1:nrow(cpsasec)),
             sort=FALSE)$x
cpsasec$dep_row = NA
cpsasec$dep_row[cpsasec$dep_stat>0] = temp

# default to zero dependents
cpsasec$depx = 0
cpsasec$dep13 = 0
cpsasec$dep17 = 0
cpsasec$dep18 = 0

# depx      number of dependents (personal exemptions)
temp = aggregate(rep(1,nrow(cpsasec)),by=list(cpsasec$dep_row),sum)
cpsasec$depx[temp$Group.1] = temp$x

# dep13     number of children under 13 (dependent care credit)
dep_row = cpsasec$dep_row[cpsasec$a_age<13]
temp = aggregate(rep(1,length(dep_row)),by=list(dep_row),sum)
cpsasec$dep13[temp$Group.1] = temp$x

# dep17     number of children under 17 (child credit)
dep_row = cpsasec$dep_row[cpsasec$a_age<17]
temp = aggregate(rep(1,length(dep_row)),by=list(dep_row),sum)
cpsasec$dep17[temp$Group.1] = temp$x

# dep18     number of children under 18 (eitc)
dep_row = cpsasec$dep_row[cpsasec$a_age<18]
temp = aggregate(rep(1,length(dep_row)),by=list(dep_row),sum)
cpsasec$dep18[temp$Group.1] = temp$x

# populate dependents for spouses if married and not primary
cpsasec$depx = pmax(cpsasec$depx,cpsasec$depx[cpsasec$spouse_row],na.rm=TRUE)
cpsasec$dep13 = pmax(cpsasec$dep13,cpsasec$dep13[cpsasec$spouse_row],na.rm=TRUE)
cpsasec$dep17 = pmax(cpsasec$dep17,cpsasec$dep17[cpsasec$spouse_row],na.rm=TRUE)
cpsasec$dep18 = pmax(cpsasec$dep18,cpsasec$dep18[cpsasec$spouse_row],na.rm=TRUE)

# verify that dependent count is the same across spouses
vars = c("depx","dep13","dep17","dep18")
if (any(cpsasec[,vars]!=cpsasec[cpsasec$spouse_row,vars],na.rm=TRUE))
  warning("dependent counts not equal across spouses")



# ------------------------------------------------------------------------------
# income
# ------------------------------------------------------------------------------

# pwages    wage and salary income of primary taxpayer (include self-employment)
cpsasec$pwages = cpsasec$wsal_val+cpsasec$semp_val+cpsasec$frse_val-
                 cpsasec$hiemp*cpsasec$phip_val
#cpsasec$pwages = pmax(cpsasec$pwages, 0)

# swages    wage and salary income of spouse (include self-employment)
cpsasec$swages = cpsasec$pwages[cpsasec$spouse_row]
cpsasec$swages[is.na(cpsasec$swages)] = 0

# dividends dividend income (qualified dividends only for 2003 on)
# dividends are split between qualified dividends and other property income,
# which includes ordinary dividends, based on 1040 line item totals
cpsasec$dividends = cpsasec$div_val*qualified.dividends/
  (qualified.dividends+ordinary.dividends)

# intrec    interest received (+/-)
cpsasec$intrec = cpsasec$int_val

# cps stopped imputing capital gains in 2010
# stcg      short term capital gains or losses (+/-)
# ltcg      long term capital gains or losses (+/-)
cpsasec$stcg = 0
cpsasec$ltcg = 0

# otherprop other property income, including unearned partnership and s-corp
#           income, rent, non-qualified dividends, capital gains distributions
#           on form 1040 other income or loss not otherwise enumerated here
cpsasec$otherprop = cpsasec$rnt_val+cpsasec$div_val*ordinary.dividends/
  (qualified.dividends+ordinary.dividends)

# nonprop   other non-property income (not subject to medicare niit) such as
#           alimony, fellowships, state income tax refunds (itemizers only),
#           adjustments and items such as alimony paid, keogh and ira
#           contributions foreign income exclusion nols can be entered here as
#           negative income (+/-)
cpsasec$nonprop = cpsasec$oi_val+cpsasec$ed_val

# pensions  taxable pensions and ira distributions
# cpsasec$pensions = cpsasec$ann_val+cpsasec$dbtn_val+cpsasec$pnsn_val
cpsasec$pensions = cpsasec$rtm_val

# gssi      gross social security benefits
# include social security (ss), supplemental social security (ssi), survivors
# benefits (srvs), and disability (dsab)
cpsasec$gssi = cpsasec$ss_val+cpsasec$ssi_val+cpsasec$srvs_val+cpsasec$dsab_val

# ui        unemployment compensation received
cpsasec$ui = cpsasec$uc_val

# transfers other non-taxable transfer income such as welfare, workers comp,
#           veterans benefits, child support that would affect eligibility for
#           state property tax rebates but would not be taxable at the federal
#           level
# include public assistance and welfare (paw), workers compensation (wc),
# vetrans benefits (vet), child support (csp), and financial assistance (fin)
cpsasec$transfers = cpsasec$paw_val+cpsasec$wc_val+cpsasec$vet_val+
  cpsasec$csp_val+cpsasec$fin_val

# add spouses non-earnings income together
vars = c("dividends","intrec","otherprop","nonprop","pensions","gssi","ui",
         "transfers")
for (v in vars) {
  spouse = cpsasec[cpsasec$spouse_row,v]
  spouse[is.na(spouse)] = 0
  cpsasec[,v] = cpsasec[,v]+spouse
}

# make sure that spouse wage of a spouse matches the primary's wage
if (any(cpsasec$pwage!=cpsasec$swage[cpsasec$spouse_row],na.rm=TRUE))
  warning("mismatch in spouse wages")

# verify that spouses have the same non-wage income
if (any(cpsasec[,vars]!=cpsasec[cpsasec$spouse_row,vars],na.rm=TRUE))
  warning("non-wage income not equal across spouses")



# ------------------------------------------------------------------------------
# get the number of tax filers per household
# ------------------------------------------------------------------------------

# property tax is only available for households so we distribute evenly over tax
# filing units per household - therefore, we need to get the number of distinct
# tax filing unit per household

# aggregate the number of filers per household by filing type
hh_num = aggregate(rep(1,nrow(cpsasec)),
                   by=list(cpsasec$h_seq,cpsasec$filestat),sum)
names(hh_num) = c("h_seq","filestat","count")

# aggregate all joint filers into a single group with code 1
hh_num$filestat[hh_num$filestat<=3] = 1
hh_num = aggregate(hh_num$count,
                   by=list(hh_num$h_seq,hh_num$filestat),sum)
names(hh_num) = c("h_seq","filestat","count")

# divide joing filer count by 2 to get to filing units
hh_num$count[hh_num$filestat==1] = hh_num$count[hh_num$filestat==1]/2

# remove non-filers from final count by zeroing them out
hh_num$count[hh_num$filestat==6] = 0

# final count of filing units per household
hh_num = aggregate(hh_num$count,by=list(hh_num$h_seq),sum)
names(hh_num) = c("h_seq","h_filer_count")
cpsasec = merge(cpsasec,hh_num,all.x=TRUE,sort=FALSE)



# ------------------------------------------------------------------------------
# deductions
# ------------------------------------------------------------------------------

# rentpaid  rent paid (used only for calculating state property tax rebates)
# not available in the cps
cpsasec$rentpaid = 0

# proptax   real estate taxes paid. this is a preference for the amt and is is
#           also used to calculate state property tax rebates
# household value is split evenly between tax filing units
cpsasec$proptax = cpsasec$prop_tax/cpsasec$h_filer_count

# otheritem other itemized deductions that are a preference for the alternative
#           minimum tax. these would include other state and local taxes
#           (line 8 of schedule a) plus local income tax and preference share of
#           medical expenses
cpsasec$otheritem = 0

# childcare child care expenses
# the cps includes this information at the household level but assume 0 and use
# the amount implicitly included in the census imputed deductions instead
cpsasec$childcare = 0

# applicability amounts for the personal exemption phase out
# *** the personal exemption is currently 0 under the TCJA so this doesn't 
# *** matter but would need to be updated if that changes
cpsasec$pexemp_cap = 250000*(cpsasec$mstat==8)+
                     275000*(cpsasec$mstat==1)+
                     300000*(cpsasec$mstat==2)

# define the personal exemption amount for each filer including the phase out
cpsasec$pexemp = (cpsasec$depx+1)*pexemp*
                 pmax((1-pmax(cpsasec$agi-cpsasec$pexemp_cap,0)/2500*.02),0)

# mortgage  deductions not included in otheritem and not a preference for the
#           amt, including (on schedule a for 2009), such as deductible medical
#           expenses, motor vehicle taxes paid, home mortgage interest,
#           charitable contributions, casualty or theft losses
# use the census imputation when possible
cpsasec$mortgage = cpsasec$agi-cpsasec$tax_inc-cpsasec$pexemp

# add the standard deductions to the dataset
cpsasec$std_deduct = si.std.deduct*(cpsasec$mstat==8)+
                     hh.std.deduct*(cpsasec$mstat==1)+
                     mar.std.deduct*(cpsasec$mstat==2)

# check if there are any cases where the "imputed deductions" are negative
# (i.e., zero taxable income) but that shouldn't be the case based on personal
# exemptions and standard deduction alone - not impossible but a high value
# here would give concern about the imputed deductions
print(paste0("Percent of zero taxable income filers not based on exemptions ",
             "and standard deductions alone: ",
             signif(sum((cpsasec$agi>cpsasec$std_deduct+cpsasec$pexemp &
                           cpsasec$mortgage<0)[cpsasec$mstat>0])/
                      sum((cpsasec$mortgage<0)[cpsasec$mstat>0]),2)*100,"%"))

# remove salt deductions from potential itemized deductions so they are not
# overestimated
cpsasec$mortgage = cpsasec$mortgage-cpsasec$prop_tax-cpsasec$statetax_a

# assume that filers with no apparent taxable income have no itemized deductions
cpsasec$mortgage[cpsasec$mortgage<0] = 0

# populate deductions for spouses if married and not primary
cpsasec$mortgage = pmax(cpsasec$mortgage,cpsasec$mortgage[cpsasec$spouse_row],
                        na.rm=TRUE)



# ------------------------------------------------------------------------------
# function for runing taxsim
# ------------------------------------------------------------------------------

get_results = function(data, taxsim_file) {
  
  # create unique file name for upload to taxsim
  y = regexpr('[0-9][0-9][:punct:][0-9][0-9][:punct:][0-9][0-9]',Sys.time(),TRUE)
  z = y+attr(y,"match.length")-1
  time = unlist(strsplit(substr(Sys.time(),y,z),":"))
  time2 = paste(time,collapse="")
  taxsim_file = paste0(time2,Sys.getpid())
  
  # write the file to be uploaded to taxsim
  write_csv(data, taxsim_file, progress = FALSE)
  
  # upload the taxsim input file and retrieve the results
  req = request(taxsim_url) %>%
        req_body_file(taxsim_file) %>%
        req_perform()
  
  # convert the csv output of taxsim into a tibble
  tax_data = req %>%
             resp_body_raw() %>%
             read_csv(show_col_types = FALSE)
  
  # remove the taxsim input file
  file.remove(taxsim_file)
  
  return(tax_data)
  
}



run_taxsim = function(cpsasec, marginal_type = 11, detail = 0) {
  
  # variables used by taxsim
  taxsim_vars = c("taxsimid","year","state","mstat","page","sage","depx",
                  "dep13","dep17","dep18","pwages","swages","dividends",
                  "intrec","stcg","ltcg","otherprop","nonprop","pensions",
                  "gssi","ui","transfers","rentpaid","proptax","otheritem",
                  "childcare","mortgage")
  
  # create the data set for taxsim
  data = cpsasec %>%
         rename(year = yeartax) %>%
         filter(filestat<6) %>%
         select(all_of(taxsim_vars)) %>%
         mutate(mtr = marginal_type,
                idtl = detail,
                dividends = round(dividends),
                otherprop = round(otherprop))
  
  # using taxsim over ftp runs into both problems with the epa firewall and the
  # newer versions of Rcurl implement retries in a way that doesn't work well 
  # with taxsim where the file doesn't exist until the download is requested.
  # using http through a post of the data file works and doesn't get stopped by
  # the firewall, but the client fails if the file has many more than 1900 rows.
  # so we chunk the operation to get around that, which is slower than it needs 
  # to be but increases the reliability
  chunks = split(seq(nrow(data)), seq(nrow(data)) %/% 1000)
  pb = progress_bar$new(total = length(chunks))
  tax_data = NULL
  for (i in seq_along(chunks)) {
    pb$tick()
    tax_data = rbind(tax_data, get_results(data[chunks[[i]], ], taxsim_file))
  }
  
  return(tax_data)
  
}




# ------------------------------------------------------------------------------
# earnings weighted effective marginal tl tax rates by state and household type
# ------------------------------------------------------------------------------

# run taxsim for marginal taxes on wages and report version
tax_data = run_taxsim(cpsasec, marginal_type = 11, detail = 2)

# total wages tax rate
tax_data$rate = tax_data$frate+tax_data$srate

# merge additional cps data into the taxsim results
tax_data = merge(tax_data,
                 cpsasec[,c("taxsimid","pwages","marsupwt","htotval",
                            "gestfips")],
                 by.x="taxsimid",by.y="taxsimid",sort=FALSE)

# average tax rate
tax_data = tax_data %>%
           rename(agi = v10) %>%
           mutate(tl_avg = case_when(pwages == 0 ~ 0,
                                     pwages != 0 ~ (fiitax+siitax)/htotval))

# adjust the tax rates to account for the fact that taxes are not paid on the
# employers share of fica taxes since they will be multiplied by the full
# compensation in the model, including the employers share
tax_data$rate = tax_data$rate*(1/(1+tax_data$ficar/2/100))
tax_data$tl_avg = tax_data$tl_avg*(1/(1+tax_data$ficar/2/100))
tax_data$ficar = tax_data$ficar*(1/(1+tax_data$ficar/2/100))

# calculate the earnings weighted effective marginal tax rates
# filers with no earnings are given a fica rate of 0 by taxsim even though their
# first dollar of income would be taxed at the statutory rate. this doesn't
# matter for the earnings weighted average but for other averaging methods this
# would need to be taken into consideration
tax_data$tl = tax_data$rate*tax_data$pwages*tax_data$marsupwt
tax_data$tp = tax_data$ficar*tax_data$pwages*tax_data$marsupwt

# calculate the earnings weighted average tax rates. the average tax rate for
# each return is based on total income but the weighting is done via primary
# wages since each joint return show up twice switching the primary and
# secondary wage earners
tax_data$tl_avg = tax_data$tl_avg*tax_data$pwages*tax_data$marsupwt

# add implan household label to each tax unit
bins = c(-Inf,hh.inc$value)
for (i in 1:nrow(hh.inc))
  tax_data$hh[tax_data$htotval>bins[i] &
                tax_data$htotval<=bins[i+1]] = hh.inc$label[i]

# get state average earnings weighted effective marginal tax rates
state.tax = aggregate(tax_data[,c("tl","tp","tl_avg")],
                      by=list(tax_data$gestfips,tax_data$hh),sum)
names(state.tax)[1:2] = c("fips","hh")
state.tax$wgt = aggregate(tax_data$pwages*tax_data$marsupwt,
                          by=list(tax_data$gestfips,tax_data$hh),sum)$x
state.tax$tl = state.tax$tl/state.tax$wgt
state.tax$tp = state.tax$tp/state.tax$wgt
state.tax$tl_avg = state.tax$tl_avg/state.tax$wgt

# add the state abbreviations to the data using the fips codes
state.tax$state = factor(state.tax$fips,levels = c(1L,  2L,  4L,  5L,  6L,
                                                   8L,  9L, 10L, 11L, 12L,
                                                   13L, 15L, 16L, 17L, 18L,
                                                   19L, 20L, 21L, 22L, 23L,
                                                   24L, 25L, 26L, 27L, 28L,
                                                   29L, 30L, 31L, 32L, 33L,
                                                   34L, 35L, 36L, 37L, 38L,
                                                   39L, 40L, 41L, 42L, 44L,
                                                   45L, 46L, 47L, 48L, 49L,
                                                   50L, 51L, 53L, 54L, 55L,
                                                   56L),
                         labels = c("al","ak","az","ar","ca",
                                    "co","ct","de","dc","fl",
                                    "ga","hi","id","il","in",
                                    "ia","ks","ky","la","me",
                                    "md","ma","mi","mn","ms",
                                    "mo","mt","ne","nv","nh",
                                    "nj","nm","ny","nc","nd",
                                    "oh","ok","or","pa","ri",
                                    "sc","sd","tn","tx","ut",
                                    "vt","va","wa","wv","wi",
                                    "wy"))

# limit the fica tax rate to the statutory rate to avoid rounding errors
fica.rate = 15.3
state.tax$tp = pmin(state.tax$tp,fica.rate)

# convert to fractions from percentages
state.tax$tl = state.tax$tl/100
state.tax$tp = state.tax$tp/100

# add the payroll taxes in the the wage income taxes
state.tax$tlp = state.tax$tl+state.tax$tp

# reorder
state.tax$fips = NULL
state.tax = state.tax[,c("state","hh","tl","tp","tl_avg","tlp")]

# dump state labor tax information into a csv file
write.csv(state.tax, file="labor_tax_rates.csv", row.names=FALSE)



# ------------------------------------------------------------------------------
# plot the state by household tax rates
# ------------------------------------------------------------------------------

# set the order of the household labels to be increasing in income
state.tax$hh = factor(state.tax$hh,hh.inc$label)

# convert the tax rate to a percentage
state.tax$tl = state.tax$tl*100
state.tax$tlp = state.tax$tlp*100
state.tax$tl_avg = state.tax$tl_avg*100
state.tax$tp = state.tax$tp*100

# plot the variation in wage tax rates by household types across states
p = ggplot(state.tax)+
  geom_boxplot(aes(x=hh,y=tl))+
  scale_y_continuous(breaks=round(seq(-40,60,by=5),1))+
  labs(y="Effective Marignal Income Tax Rate on Wage Earnings",x="Household")+
  theme(axis.line.x      = element_line(colour="black"),
        axis.line.y      = element_line(colour="black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border     = element_blank(),
        panel.background = element_blank(),
        legend.box.just  = "left",
        legend.key       = element_blank())
p
ggsave(file.path("taxsim_marginal_labor_tax_tl.png"),device="png",width=8,
      height=6, limitsize=FALSE)


# plot the variation in payroll taxes rates by household types across states
p = ggplot(state.tax)+
  geom_boxplot(aes(x=hh,y=tp))+
  scale_y_continuous(breaks=round(seq(-40,60,by=2),1))+
  labs(y="Effective Payroll Tax Rate (FICA) on Wages",
       x="Household")+
  theme(axis.line.x      = element_line(colour="black"),
        axis.line.y      = element_line(colour="black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border     = element_blank(),
        panel.background = element_blank(),
        legend.box.just  = "left",
        legend.key       = element_blank())
p
ggsave(file.path("taxsim_marginal_fica_tax_tfica.png"),device="png",width=8,
      height=6, limitsize=FALSE)

# plot the variation in average tax rates by household types across states
p = ggplot(state.tax)+
  geom_boxplot(aes(x=hh,y=tl_avg))+
  scale_y_continuous(breaks=round(seq(-40,60,by=5),1))+
  labs(y="Average Personal Income Tax Rate",x="Household")+
  theme(axis.line.x      = element_line(colour="black"),
        axis.line.y      = element_line(colour="black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border     = element_blank(),
        panel.background = element_blank(),
        legend.box.just  = "left",
        legend.key       = element_blank())
p
ggsave(file.path("taxsim_average_labor_tax_tl_avg.png"),device="png",width=8,
      height=6, limitsize=FALSE)



# ------------------------------------------------------------------------------
# earnings weighted effective marginal personal income tax rate on capital
# ------------------------------------------------------------------------------

# run taxsim for marginal taxes on interest income
tax_data_k = run_taxsim(cpsasec, marginal_type = 14)
tax_data_k$int = tax_data_k$frate+tax_data_k$srate

# run taxsim for marginal taxes on qualified dividends
# taxsim doesn't appear to have a margin type for dividends (which are defined
# as qualified in taxsim) so use the long term capital gains margin instead
temp = run_taxsim(cpsasec, marginal_type=70)
tax_data_k$div = temp$frate+temp$srate

# run taxsim for marginal taxes on other property income (including ordinary
# dividends)
temp = run_taxsim(cpsasec, marginal_type=17)
tax_data_k$prop = temp$frate+temp$srate

# merge additional cps data into the taxsim results
tax_data_k = merge(tax_data_k,
                   cpsasec[,c("taxsimid","dividends","intrec","marsupwt",
                              "htotval","gestfips","otherprop")],
                   by.x="taxsimid",by.y="taxsimid",sort=FALSE)

# earnings weighted national interest income tax rate
tk.int = sum(tax_data_k$int*tax_data_k$intrec*tax_data_k$marsupwt)/
  sum(tax_data_k$intrec*tax_data_k$marsupwt)

# earnings weighted national qualified dividend income tax rate
tk.div = sum(tax_data_k$div*tax_data_k$dividends*tax_data_k$marsupwt)/
  sum(tax_data_k$dividends*tax_data_k$marsupwt)

# earnings weighted national property income tax rate
tk.prop = sum(tax_data_k$prop*tax_data_k$otherprop*tax_data_k$marsupwt)/
  sum(tax_data_k$otherprop*tax_data_k$marsupwt)



# ------------------------------------------------------------------------------
# corporate income tax rate
# ------------------------------------------------------------------------------

# tax rate - corporate income tax
# from cbo (2017) international comparison of corporate income tax rates
# https://www.cbo.gov/system/files/115th-congress-2017-2018/reports/52419-internationaltaxratecomp.pdf
tk.corp = 18.6



# ------------------------------------------------------------------------------
# effective marginal tax rate of capital income
# ------------------------------------------------------------------------------

# weighted average for the effective marginal tax rate on capital assuming that
# interest and dividend income is taxed both as corporate income and personal
# income and that sole proprietorship and s corporation income is only tax as
# personal income where weights are based on 1040 line item totals
tk = data.frame(r=unique(state.tax$state),
                value=((tk.corp+tk.int)*interest+
                         (tk.corp+tk.div)*qualified.dividends+
                         (tk.corp+tk.prop)*ordinary.dividends+
                         tk.prop*(prop.income+cap.gains.1040+business.income))/
                  (interest+ordinary.dividends+qualified.dividends+
                     prop.income+cap.gains.1040+business.income)/100)

# dump state capital tax information into a csv file
write.csv(tk, file="capital_tax_rates.csv", row.names=FALSE)



# ------------------------------------------------------------------------------
# end
# ------------------------------------------------------------------------------
