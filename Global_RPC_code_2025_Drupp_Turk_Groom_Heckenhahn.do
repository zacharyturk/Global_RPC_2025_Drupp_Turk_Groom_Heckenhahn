********************************************************************************
*Replication code for:
*"Global evidence on the income elasticity of willingness to pay, relative price changes and public natural capital values"
*(Drupp, Turk, Groom, and Heckenhahn, 2025)
********************************************************************************
pwd
graph set window fontface "Times New Roman"
*Import dataset:
*use prepared_WTPlist.dta, clear
import excel "Global_RPC_prepared_WTP_list_2025_Drupp_Turk_Groom_Heckenhahn.xls", sheet("Sheet1") firstrow clear
*
*Encode countries:
encode CountryCode, g(countries)
*
*Generate our two time period groups:
g time_periods=0
replace time_periods=1 if Year<2011
replace time_periods=2 if Year>=2011
*
*It was first considered whether scale could have four categories (plus unknown), but is now condensed down to three:
gen Scale = 0 if ScaleOriginal == 0 | ScaleOriginal == 1
replace Scale = 1 if ScaleOriginal == 2 
replace Scale = 2 if ScaleOriginal == 3
replace Scale = 99 if ScaleOriginal == 99
*Generate an indicator of single observation studies:
bysort StudyID: egen obs_count = count(StudyID)
gen single_obs_studies = obs_count == 1
*
*Generate indicator variables for the four countries making up about 5% of the data or more:
*5% of the data would be: 735*5/100=36.75
tab Country
*bysort Continent: tab Country
g China=0
replace China=1 if Country=="China"
g Nepal=0
replace Nepal=1 if Country=="Nepal"
g South_Korea=0
replace South_Korea=1 if Country=="South Korea"
g United_States=0
replace United_States=1 if Country=="United States"
********************************************************************************
*Generating sample weight bases:
*Note Stata takes the square-root of the sample sizes, see:
* https://www.stata.com/support/faqs/statistics/analytical-weights-with-linear-regression/
*So, for square root of sample size weights use: Sample Size
*This would be square-rooted twice: g sqrtSampleSize=sqrt(SampleSize)
*Some alternative weights:
g squaredSampleSize=SampleSize^2
*Here would be the square-root of inverse sample size:
g InvSampleSize=1/SampleSize
*And this would be 1/sample size:
g squaredInvSampleSize=1/(SampleSize^2)
*
*Prepare dependent variable, including alternatives:
*Natural log of income as our main independent variable of interest:
g logIncome=ln(Income2020USD)
*Natural log of WTP dependent variable of interest. However, ln(x) defined over x>0. This would exclude negative MWTP estimates. 
g logWTP=ln(WTP2020USD)
*We would have one estimate negative estimate reported in study 1031 which is statistically insignificant at standard levels. However, we can retain this by an alternative approach. 
*We re-sign the transformation of the absolute value, which only impacts that one value:
gen logWTPneg=sign(WTP2020USD)*ln(abs(WTP2020USD))
*To test another alternative, we can set the one negative to ln(0.0001):
gen logWTPneg2 = ln(WTP2020USD) if WTP2020USD>0
replace logWTPneg2= ln(0.0001) if WTP2020USD<0
*We also prepare to test top- and bottom-end assumptions in the cases where studies provided income category data instead of mean incomes. The default assumption was that the bottom category be weighted by 0.75, the unbounded top category by 1.5, and all other categories taken at their midpoint values.
*Alternative top end assumptions. E.g., Income1_0 has a weight of 1 on the top categoriy, Income1_1 has a weight of 1.1 on the top and so on:
foreach i in Income1_0 Income1_1 Income1_2 Income1_3 Income1_4 Income1_5 Income1_6 Income1_7 Income1_8 Income1_9{
	g log`i'=ln(`i')
	drop `i'
}
*Alternative bottom end assumptions. E.g., Income0_0 puts no weight on the bottom, Income0_1 puts 0.1 weight on the bottom and so on:
foreach i in Income0_0 Income0_1 Income0_2 Income0_3 Income0_4 Income0_5 Income0_6 Income0_7 Income0_8 Income0_9{
	g log`i'=ln(`i')
	drop `i'
}
********************************************************************************
*Panel data setup:
xtset StudyID
*
*Set the main model specification:
*Set the dependent variable:
global dep_var logWTPneg
*Set up the covariates for the main model:
global main_covariates ///
Year i.GrossNet i.IncomeHhpers i.RepeatedPay i.Method ///
i.Scale i.Vehicle i.Servicescope
*However, xtregre2 does not accept factor variables.
*So, manually generating factor variables for our main model:
foreach j in GrossNet IncomeHhpers RepeatedPay Method Scale Vehicle Servicescope {
	quietly tab `j'	
	forvalues i=1/`r(r)' {
		g `j'`i'=0
		replace `j'`i'=1 if `j'==`i'
	}
}
*Which produces this list:
global factorised_main_covariates ///  /*And add in continuous year*/
Year GrossNet1 GrossNet2 GrossNet3 IncomeHhpers1 IncomeHhpers2 IncomeHhpers3 ///
RepeatedPay1 RepeatedPay2 RepeatedPay3 RepeatedPay4 Method1 Method2 Method3 ///
Scale1 Scale2 Scale3 Scale4 Vehicle1 Vehicle2 Vehicle3 Vehicle4 Vehicle5 Vehicle6 ///
Servicescope1 Servicescope2 Servicescope3 Servicescope4 Servicescope5 ///
Servicescope6 Servicescope7 Servicescope8 Servicescope9
*
*Set the list of ES indicator variables:
global ES_indicators ///
Airqualityregulation Climateregulation Waterregulation Erosionregulation ///
Waterpurificationandwastetre Diseaseregulation Pestregulation Pollination ///
Naturalhazardregulation Spiritualandreligiousvalues Aestheticvalues ///
Recreationandecotourism
*
*Set up alternatives for the specification chart run at the end of the code: 
*Here, we group the ecosystem service types to include/exclude together:
egen ES_types = group(Airqualityregulation Climateregulation ///
Waterregulation Erosionregulation Waterpurificationandwastetre ///
Diseaseregulation Pestregulation Pollination Naturalhazardregulation ///
Spiritualandreligiousvalues Aestheticvalues Recreationandecotourism)
*
*Also, lists of regulating for later use:
global regulating_services ///
Airqualityregulation Climateregulation Waterregulation /// 
Erosionregulation Waterpurificationandwastetre Diseaseregulation Pestregulation ///
Pollination Naturalhazardregulation
*List of cultural services 
global cultural_services ///
Spiritualandreligiousvalues Aestheticvalues Recreationandecotourism
*And also, summary variables for these (at least one):
*Summary variable for regulating services:
g RegulatingServices=0
foreach v of varlist $regulating_services{
replace RegulatingServices=1 if `v'==1
}
*Summary variable for cultural services:
g CulturalServices=0
foreach v of varlist $cultural_services {
replace CulturalServices=1 if `v'==1
}
*
*Here we specify each factor variable as a continuous one to keep the spec chart manageable:
*Note the additional covariates: i.ES_types Age HHsize i.Format i.Continent i.time_periods Forest
global linear_controls_spec_chart Year GrossNet IncomeHhpers RepeatedPay ///
Method Scale Vehicle Servicescope ES_types ///
Age HHsize Format Continent time_periods Forest
*
*List of four country indicator variables where 5% or more of the total dataset:
global big_countries ///
China Nepal South_Korea United_States
********************************************************************************
*Set the main model:
global main_model ///
logIncome $factorised_main_covariates $ES_indicators $big_countries
*
*Set the main sample weight, note that Stata takes its square root:
global main_sample_weight SampleSize
********************************************************************************
*Do a comparison of most marginal, individual, and summary estimates:
*Most marginal prompts:
quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
    if Average_Separate_Qtys!="a" & Average_Separate_Qtys!="s2" & Average_Separate_Qtys!="s3" & Average_Separate_Qtys!="s4", i(StudyID)
estimates save most_marginal_est, replace
*
*Average of qualities:
quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
    if Average_Separate_Qtys!="s1" & Average_Separate_Qtys!="s2" & Average_Separate_Qtys!="s3" & Average_Separate_Qtys!="s4", i(StudyID)
estimates save average_of_est, replace
*
*Separate qualities:
quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
    if Average_Separate_Qtys!="a", i(StudyID)
estimates save all_separate_est, replace
*
estimates clear
foreach i in most_marginal_est average_of_est all_separate_est {
	estimates use `i'
	estimates store `i'
	erase `i'.ster
}
estimates table most_marginal_est average_of_est all_separate_est, ///
    keep(logIncome) b se p stats(N)
*
*Drop non-marginal estimates from studies where marginal and non-marginal (large) changes are included:
drop if Average_Separate_Qtys=="a" | Average_Separate_Qtys=="s2" | Average_Separate_Qtys=="s3" | Average_Separate_Qtys=="s4"
********************************************************************************
*Hausman test on comparable estimates:
*If p<0.05, use FE model.
*Otherwise, if p>=0.05, then use RE as in the Germany paper
xtreg $dep_var $main_model if single_obs_studies==0, fe
estimates store fixed_sub
*
xtreg $dep_var $main_model if single_obs_studies==0, re
estimates store random_sub
*
hausman fixed_sub random_sub
********************************************************************************
*Testing the excludability of the single negative WTP estimate:
quietly xtregre2 logWTP $main_model [aweight = $main_sample_weight], i(StudyID) theta
estimates save pos_wtp, replace
*
quietly xtregre2 logWTPneg $main_model [aweight = $main_sample_weight], i(StudyID) theta
estimates save neg1, replace
*
quietly xtregre2 logWTPneg2 $main_model [aweight = $main_sample_weight], i(StudyID) theta
estimates save neg2, replace
*
estimates clear
foreach i in pos_wtp neg1 neg2 {
	estimates use `i'
	estimates store `i'
	erase `i'.ster
}
estimates table pos_wtp neg1 neg2, keep(logIncome) b se p stats(N)
********************************************************************************
*Data for Table 1: Prepared data set description:
unique StudyID
unique Country
bysort Continent: count
/*
Note continents:
0 = North America 
1 = South America 
2 = Africa 
3 = Europe 
4 = Asia 
5 = Australia 
*/
su Year Income2020USD WTP2020USD SampleSize Age HHsize Forest
********************************************************************************
*Generate scatteplots included in appendix B:
scatter WTP2020USD Income2020USD, mcolor(black) msymbol(o) msize(tiny) ///
xtitle("Annual income (2020 USD)") ///
ytitle("Willingness to pay (2020 USD)")
graph export "Scatterplot.pdf", as(pdf) name("Graph") replace
*	  
scatter logWTPneg logIncome, mcolor(black) msymbol(o) msize(tiny) ///
xtitle("ln(Annual income) (2020 USD)") ///
ytitle("ln(Willingness to pay) (2020 USD)") ///
|| lfit logWTPneg logIncome, lcolor(gs5) ///
legend(off)
graph export "Scatterplot2.pdf", as(pdf) name("Graph") replace
********************************************************************************
*Data for Table 4: Income elasticity of WTP for aggregate ecosystem services
*and accompanying discussion:
*Main model: 
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID) theta 
*
*The elasticity of substitution based on the main model:
di 1/_b[logIncome]
*
*Univariate:
xtregre2 $dep_var logIncome $big_countries [aweight = $main_sample_weight], i(StudyID) theta
*
*MLRE (allowing both slope and intercept flexibility):
mixed $dep_var $main_model || StudyID: logIncome, cluster(StudyID)
********************************************************************************
*Exploring some alternative, less plausible, relationships:
*Generate a quadratic income term:
g Income2020USDquadratic=Income2020USD^2
*
*Generate alternative specification results:
*Main, log-log model:
di "Our standard multivariate log-log model:"
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID) theta
*
*Semi-log model:
di "The semi-log alternative:"
xtregre2 WTP2020USD $main_model [aweight = $main_sample_weight], i(StudyID) theta
*
*Linear model:
di "The linear alternative:"
xtregre2 WTP2020USD Income2020USD $factorised_main_covariates $ES_indicators $big_countries [aweight = $main_sample_weight], i(StudyID) theta
*
*Quadratic model:
di "The quadratic alternative:"
xtregre2 WTP2020USD Income2020USD Income2020USDquadratic $factorised_main_covariates $ES_indicators $big_countries [aweight = $main_sample_weight], i(StudyID) theta
********************************************************************************
*Test the sensitivity to top-end and bottom-end income category assumptions:
*Top end:
foreach i in logIncome1_0 logIncome1_1 logIncome1_2 logIncome1_3 logIncome1_4 logIncome1_5 logIncome1_6 logIncome1_7 logIncome1_8 logIncome1_9{
	quietly xtregre2 $dep_var `i' $factorised_main_covariates $ES_indicators $big_countries ///
	[aweight = $main_sample_weight], i(StudyID) theta
	estimates save `i', replace 
}
estimates clear
foreach i in logIncome1_0 logIncome1_1 logIncome1_2 logIncome1_3 logIncome1_4 logIncome1_5 logIncome1_6 logIncome1_7 logIncome1_8 logIncome1_9 {
	estimates use `i'
	estimates store `i'
	erase `i'.ster
}
estimates table logIncome1_0 logIncome1_1 logIncome1_2 logIncome1_3 logIncome1_4 logIncome1_5 logIncome1_6 logIncome1_7 logIncome1_8 logIncome1_9, keep(logIncome1_*) b se p
*
*Bottom end:
foreach i in logIncome0_0 logIncome0_1 logIncome0_2 logIncome0_3 logIncome0_4 logIncome0_5 logIncome0_6 logIncome0_7 logIncome0_8 logIncome0_9{
	quietly xtregre2 $dep_var `i' $factorised_main_covariates $ES_indicators $big_countries ///
	[aweight = $main_sample_weight], i(StudyID) theta
	estimates save `i', replace 
}
estimates clear
foreach i in logIncome0_0 logIncome0_1 logIncome0_2 logIncome0_3 logIncome0_4 logIncome0_5 logIncome0_6 logIncome0_7 logIncome0_8 logIncome0_9 {
	estimates use `i'
	estimates store `i'
	erase `i'.ster
}
estimates table logIncome0_0 logIncome0_1 logIncome0_2 logIncome0_3 logIncome0_4 logIncome0_5 logIncome0_6 logIncome0_7 logIncome0_8 logIncome0_9, keep(logIncome0*) b se p
********************************************************************************
*Data for Table 5: Heterogeneity of income elasticities of WTP across ecosystem service types:
foreach i in Climateregulation Airqualityregulation Waterregulation Naturalhazardregulation ///
Erosionregulation Waterpurificationandwastetre RegulatingServices ///
Spiritualandreligiousvalues Aestheticvalues Recreationandecotourism Biodiversity ///
CulturalServices ///
Forest{
	di "`i'"
	xtregre2 $dep_var $main_model [aweight = $main_sample_weight] if `i'==1, i(StudyID) theta
}
*Non-forest ecosystem services:
di "Non-forest ecosystem services:"
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] if Forest==0, i(StudyID) theta
********************************************************************************
*Generate Figure 1: Estimates of the income elasticity of WTP for select models and service types:
*Multivariate model:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID) theta
estimates save Full_m, replace
*
*Univariate model:
xtregre2 $dep_var logIncome $big_countries [aweight = $main_sample_weight], i(StudyID) theta
estimates save Uni_m, replace 
*
*Regulating services:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if RegulatingServices==1, i(StudyID) theta
estimates save reg_svc, replace 
*
*Cultural services:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if CulturalServices==1, i(StudyID) theta
estimates save cul_svc, replace 
*
*Forests:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if Forest==1, i(StudyID) theta
estimates save Forests, replace 
*
foreach i in Full_m Uni_m reg_svc cul_svc Forests {
	estimates use `i'
	estimates store `i'
	erase `i'.ster
}
*Combined output:
estimates table Full_m Uni_m reg_svc cul_svc Forests, keep(logIncome) b se p
*
*Plot Figure 1:
coefplot (Uni_m, msymbol(D) aseq(Univariate) mcolor(black) ciopts(color(black) recast(rcap))) ///
(Full_m, msymbol(D) aseq(Multivariate) mcolor(black) ciopts(color(black) recast(rcap))) ///
(reg_svc, msymbol(D) aseq(Regulating svcs) mcolor(black) ciopts(color(black) recast(rcap))) ///
(cul_svc, msymbol(D) aseq(Cultural svcs) mcolor(black) ciopts(color(black) recast(rcap))) ///
(Forests, msymbol(D) aseq(Forests) mcolor(black) ciopts(color(black) recast(rcap))), keep(logIncome) aseq swapnames ///
legend(off) graphregion (fcolor(white) lcolor(white)) plotregion(fcolor(white) lcolor(white)) ///
xtitle("Income elasticity of WTP") xlab(0(0.2)1.2) xline(1, lpattern(solid) lcolor(red))
*
graph export "WB_estimates.pdf", as(pdf) name("Graph") replace
********************************************************************************
*Data for Table 6: Heterogeneity of income elasticities of WTP across continents:
forvalues i=0(1)4{
	di "Continent: " `i'
	xtregre2 $dep_var $main_model [aweight = $main_sample_weight] if Continent==`i', ///
	i(StudyID) theta
}
*Insufficient observations for Australia.
/*
Note continents:
0 = North America 
1 = South America 
2 = Africa 
3 = Europe 
4 = Asia 
5 = Australia 
*/
*Also including MLRE specification at the continent level: 
mixed $dep_var $main_model || Continent: logIncome, cluster(Continent)
********************************************************************************
*Data for Table 7: Heterogeneity of income elasticities of WTP across decades
*based on publication year:
tab time_periods
*If data collection up through 2010:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] if time_periods==1, i(StudyID) theta
*If data collection from 2011 onward:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] if time_periods==2, i(StudyID) theta
********************************************************************************
*Data for Table 8: Income elasticity of WTP for ecosystem services across income brackets
*based on above or below the median income and top and bottom 25%:
su Income2020USD, d
scalar median_income = r(p50)
scalar bottom_25_income = r(p25)
scalar top_25_income = r(p75)
*
*Below the median income:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if Income2020USD<scalar(median_income), i(StudyID) theta
*
*At or above the median income:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if Income2020USD>=scalar(median_income), i(StudyID) theta
*
*Bottom 25% in income:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if Income2020USD<scalar(bottom_25_income), i(StudyID) theta
*
*Top 25% in income:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if Income2020USD>scalar(top_25_income), i(StudyID) theta
********************************************************************************
*Generate Figure 7: Income elasticity of WTP estimates based on alternative statistical models:
*Weighted RE (main model):
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
estimates save w_RE, replace
*
*Unweighted RE:
xtregre2 $dep_var $main_model, i(StudyID)
estimates save u_RE, replace
*
*Weighted FE:
areg $dep_var $main_model [aweight = $main_sample_weight], ab(StudyID) robust
estimates save w_FE, replace
*
*Unweighted FE:
areg $dep_var $main_model, ab(StudyID) robust
estimates save u_FE, replace
*
*MLRE:
mixed $dep_var $main_model || StudyID: logIncome, cluster(StudyID)
estimates save _MLRE, replace
*
*Weighted OLS:
reg $dep_var $main_model [aweight = $main_sample_weight], r
estimates save w_OLS, replace
*
*Unweighted OLS:
reg $dep_var $main_model, r
estimates save u_OLS, replace
*
foreach i in w_RE u_RE w_FE u_FE _MLRE w_OLS u_OLS {
	estimates use `i'
	estimates store `i'
	erase `i'.ster
}
*
*Combined output:
estimates table w_RE u_RE w_FE u_FE _MLRE w_OLS u_OLS, keep(logIncome) b se p
*
*Plot Figure 4:
coefplot (w_RE, msymbol(D) aseq(Weighted RE) mcolor(black) ciopts(color(black) recast(rcap))) ///
(u_RE, msymbol(D) aseq(Unweighted RE) mcolor(black) ciopts(color(black) recast(rcap))) ///
(w_FE, msymbol(D) aseq(Weighted FE) mcolor(black) ciopts(color(black) recast(rcap))) ///
(u_FE, msymbol(D) aseq(Unweighted FE) mcolor(black) ciopts(color(black) recast(rcap))) ///
(_MLRE, msymbol(D) aseq(MLRE) mcolor(black) ciopts(color(black) recast(rcap))) ///
(w_OLS, msymbol(D) aseq(Weighted OLS) mcolor(black) ciopts(color(black) recast(rcap))) ///
(u_OLS, msymbol(D) aseq(Unweighted OLS) mcolor(black) ciopts(color(black) recast(rcap))), keep(logIncome) aseq swapnames ///
legend(off) graphregion (fcolor(white) lcolor(white)) plotregion(fcolor(white) lcolor(white)) ///
xtitle("Income elasticity of WTP") xlab(0(0.2)1.2) xline(1)
*
graph export "WB_alt_est_models.pdf", as(pdf) name("Graph") replace
********************************************************************************
*Generate Figure 8: Income elasticity of WTP estimates by weight selection:
*Recall that Stata takes the square root of whatever weight is specified for the weights.
*Unweighted:
xtregre2 $dep_var $main_model, i(StudyID) theta
estimates save unweighted, replace
*
*Square root of sample size (main weighting method):
xtregre2 $dep_var $main_model [aweight = SampleSize], i(StudyID) theta
estimates save sqrt_ss, replace
*
*Sample size:
xtregre2 $dep_var $main_model [aweight = squaredSampleSize], i(StudyID) theta
estimates save straight_ss, replace
*
*Inverse of square root of sample size:
xtregre2 $dep_var $main_model [aweight = InvSampleSize], i(StudyID) theta
estimates save inv_sqrt_ss, replace
*
*Inverse of sample size:
xtregre2 $dep_var $main_model [aweight = squaredInvSampleSize], i(StudyID) theta
estimates save inv_straight_ss, replace
*
foreach i in unweighted sqrt_ss straight_ss inv_sqrt_ss inv_straight_ss {
	estimates use `i'
	estimates store `i'
	erase `i'.ster
}
*
*Combined output:
estimates table unweighted sqrt_ss straight_ss inv_sqrt_ss inv_straight_ss, keep(logIncome) b se p
*
*Plot Figure sample weight impact:
coefplot (unweighted, msymbol(D) aseq(Unweighted) mcolor(black) ciopts(color(black) recast(rcap))) ///
(sqrt_ss, msymbol(D) aseq(Sqrt(sample size)) mcolor(black) ciopts(color(black) recast(rcap))) ///
(straight_ss, msymbol(D) aseq(Sample size) mcolor(black) ciopts(color(black) recast(rcap))) ///
(inv_sqrt_ss, msymbol(D) aseq(1/sqrt(sample size)) mcolor(black) ciopts(color(black) recast(rcap))) ///
(inv_straight_ss, msymbol(D) aseq(1/sample size) mcolor(black) ciopts(color(black) recast(rcap))) ///(five5, msymbol(D) aseq(sample size squared) mcolor(black) ciopts(color(black) recast(rcap)))
, keep(logIncome) aseq swapnames ///
legend(off) graphregion (fcolor(white) lcolor(white)) plotregion(fcolor(white) lcolor(white)) ///
xtitle("Income elasticity of WTP") xlab(0(0.2)1.2) xline(1)
*
graph export "WB_sample_weighting.pdf", as(pdf) name("Graph") replace
********************************************************************************
*Bring in data on forest types:
merge m:1 CountryCode using "Global_forests_additional_data.dta"
*list CountryCode if _merge == 1
*Countries that don't match are TWN, MAC and HKG, so using values for CHN.
*Store the dominant_forest_type for CHN:
summarize dominant_forest_type if CountryCode == "CHN", meanonly
local chn_type = dominant_forest_type[1]
*Replace TWN and HKG with that value as generally representative of forest types:
replace dominant_forest_type = "`chn_type'" if CountryCode == "TWN" | CountryCode == "HKG" | CountryCode == "MAC"
*Drop the forest dataset entries which do not have a country in the main dataset:
drop if _merge==2
drop _merge
*
*Generate the tropical forest indicator:
g dummy_Tropical=0
replace dummy_Tropical=1 if dominant_forest_type=="Tropical"
*
*Running the model by forest type (Tropical versus Nontropical).
*These results are reported in Appendix F Estimates by Forest Ecological Type:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] if dummy_Tropical==0 & Forest==1, i(StudyID) theta
xtregre2 $dep_var $main_model [aweight = $main_sample_weight] if dummy_Tropical==1 & Forest==1, i(StudyID) theta
*
*Test on whether different by forest type:
gen logIncome_Tropical = logIncome * dummy_Tropical
xtregre2 $dep_var $main_model logIncome logIncome_Tropical ///
    [aweight = $main_sample_weight]  if Forest==1, i(StudyID) theta
********************************************************************************
*Data for Table 10: Relative price changes (RPCs) of ecosystem services:
*Generate Relative Price Changes (RPC) of Ecosystem Services:
scalar gc_GDP_per_capita = 1.82
scalar se_GDP_per_capita = 0.02
*
scalar gc_forest_area = -0.1062
scalar se_forest_area = 0.0354
*
scalar gc_trop_forest_area = -0.4177
scalar se_trop_forest_area = 0.0299
*
scalar gc_nontrop_forest_area = 0.1771 
scalar se_nontrop_forest_area = 0.0270
*
*Growth differences:
scalar gc_ge_reg= 2.83
scalar gc_ge_cul= 2.95
scalar gc_ge_agg= 2.83
scalar gc_ge_for= gc_GDP_per_capita - gc_forest_area
scalar gc_ge_trop_for= gc_GDP_per_capita - gc_trop_forest_area
scalar gc_ge_nontrop_for= gc_GDP_per_capita - gc_nontrop_forest_area
*
*s.e. of growth differences:
scalar se_g_reg= 0.17
scalar se_g_cul= 0.09
scalar se_g_agg= 0.17
scalar se_g_for= sqrt(se_GDP_per_capita^2 + se_forest_area^2)
scalar se_g_trop_for= sqrt(se_GDP_per_capita^2 + se_trop_forest_area^2)
scalar se_g_nontrop_for= sqrt(se_GDP_per_capita^2 + se_nontrop_forest_area^2)
*
*Get elasticities and their standard errors:
*Regulating services:
quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if RegulatingServices==1, i(StudyID)
scalar elas_reg= _b[logIncome]
scalar se_elas_reg= _se[logIncome]
*
*Cultural services:
quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if CulturalServices==1, i(StudyID)
scalar elas_cul= _b[logIncome]
scalar se_elas_cul= _se[logIncome]
*
*Aggregate model:
quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
scalar elas_agg= _b[logIncome]
scalar se_elas_agg= _se[logIncome]
*
*Forests:
quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
if Forest==1, i(StudyID)
scalar elas_for= _b[logIncome]
scalar se_elas_for= _se[logIncome]
*
*Calculate the RPC estimates with 95% CI's:
*Regulating services:
di "Regulating services:"
di round(elas_reg, 0.01)
di round(se_elas_reg, 0.01)
di round(elas_reg*gc_ge_reg,.01)
di round(((elas_reg*gc_ge_reg)+(1.96*sqrt((se_elas_reg/elas_reg)^2+(se_g_reg/gc_ge_reg)^2))),.01)
di round(((elas_reg*gc_ge_reg)-(1.96*sqrt((se_elas_reg/elas_reg)^2+(se_g_reg/gc_ge_reg)^2))),.01)
*
*Cultural services:
di "Cultural services:"
di round(elas_cul, 0.01)
di round(se_elas_cul, 0.01)
di round(elas_cul*gc_ge_cul,.01)
di round(((elas_cul*gc_ge_cul)+(1.96*sqrt((se_elas_cul/elas_cul)^2+(se_g_cul/gc_ge_cul)^2))),.01)
di round(((elas_cul*gc_ge_cul)-(1.96*sqrt((se_elas_cul/elas_cul)^2+(se_g_cul/gc_ge_cul)^2))),.01)
*
*Aggregate ES:
di "Aggregate ES:"
di round(elas_agg, 0.01)
di round(se_elas_agg, 0.01)
di round(elas_agg*gc_ge_agg,.01)
di round(((elas_agg*gc_ge_agg)+(1.96*sqrt((se_elas_agg/elas_agg)^2+(se_g_agg/gc_ge_agg)^2))),.01)
di round(((elas_agg*gc_ge_agg)-(1.96*sqrt((se_elas_agg/elas_agg)^2+(se_g_agg/gc_ge_agg)^2))),.01)
*
*Forest ES:
di "Forest ES:"
di round(elas_for, 0.01)
di round(se_elas_for, 0.01)
di round(elas_for*gc_ge_for,.01)
di round(((elas_for*gc_ge_for)+(1.96*sqrt((se_elas_for/elas_for)^2+(se_g_for/gc_ge_for)^2))),.01)
di round(((elas_for*gc_ge_for)-(1.96*sqrt((se_elas_for/elas_for)^2+(se_g_for/gc_ge_for)^2))),.01)
*
*Additionally, data for Appendix F Estimates by Forest Ecological Type:
*Tropical Forest ES:
di "Tropical Forest ES:"
di round(elas_for, 0.01)
di round(se_elas_for, 0.01)
di round(elas_for*gc_ge_trop_for,.01)
di round(((elas_for*gc_ge_trop_for)+(1.96*sqrt((se_elas_for/elas_for)^2+(se_g_trop_for/gc_ge_trop_for)^2))),.01)
di round(((elas_for*gc_ge_trop_for)-(1.96*sqrt((se_elas_for/elas_for)^2+(se_g_trop_for/gc_ge_trop_for)^2))),.01)
*
*Non-tropical Forest ES:
di "Non-Tropical Forest ES:"
di round(elas_for, 0.01)
di round(se_elas_for, 0.01)
di round(elas_for*gc_ge_nontrop_for,.01)
di round(((elas_for*gc_ge_nontrop_for)+(1.96*sqrt((se_elas_for/elas_for)^2+(se_g_nontrop_for/gc_ge_nontrop_for)^2))),.01)
di round(((elas_for*gc_ge_nontrop_for)-(1.96*sqrt((se_elas_for/elas_for)^2+(se_g_nontrop_for/gc_ge_nontrop_for)^2))),.01)
********************************************************************************
*Save a version of the dataset in medio as the next sensitivity analyses involve modifying the dataset:
save midpoint_dataset.dta, replace
********************************************************************************
*Testing random drops of data to inform Appendix D:
*This is time intensive and so commented out until needed.
/*
use midpoint_dataset.dta, clear
*
*Initial regression on full dataset:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
*Store the coefficient and confidence intervals:
scalar beta_init = _b[logIncome]
scalar se_init = _se[logIncome]
*Calculate 95% confidence interval:
scalar ci_lower = beta_init - invttail(e(df_r), 0.025) * se_init
scalar ci_upper = beta_init + invttail(e(df_r), 0.025) * se_init
* Display initial coefficient and confidence interval:
display "Initial log_income coefficient: " beta_init
display "95% Confidence Interval: [" ci_lower " , " ci_upper "]"
*
*Save the dataset once to keep the original data intact:
tempfile orig_data
save `orig_data', replace
*
*Initialize the results dataset to store the output from subsequent runs:
clear
set obs 0
gen perc_dropped = .
gen iteration = .
gen logIncome_coeff = .
gen beta_init = .
gen ci_lower = .
gen ci_upper = .
*Save as results_drop_analysis:
tempfile results_drop_analysis
save `results_drop_analysis', replace
*
use `orig_data', clear
*Initial regression on full dataset:
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
*
use `results_drop_analysis', clear
set obs 1
*Store the coefficient and confidence intervals:
replace beta_init = _b[logIncome] in 1
replace ci_lower = _b[logIncome] - 1.96 * _se[logIncome] in 1
replace ci_upper = _b[logIncome] + 1.96 * _se[logIncome] in 1
save `results_drop_analysis', replace
*
*Loop over different sampling percentages from 99% down to 10%:
forvalues p = 99(-1)10 {
	di "At `p'"
    *Repeat the sampling and regression for each percentage:
    quietly forvalues i = 1(1)25 {
        *Reload the original data for each iteration:
        use `orig_data', clear
        *Generate a random number to select p% of the data:
        gen rand = runiform()
        *Sample p% of the data by keeping if random value is <= p%
        quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight] ///
            if rand <= `p'/100, i(StudyID)
        *Get the coefficient of interest:
        scalar beta_logIncome = _b[logIncome]
        *Load results_drop_analysis to append the new results:
        use `results_drop_analysis', clear
        *Add a new row (observation) for the new results:
        set obs `=_N + 1'
        *And store the results in the new row:
        replace perc_dropped = 100 - `p' in `=_N'  // This stores 100% - p% dropped
        replace iteration = `i' in `=_N'
        replace logIncome_coeff = beta_logIncome in `=_N'
        *Save the updated results back to results_drop_analysis:
        save `results_drop_analysis', replace
    }
}
*
*Load the combined results:
use `results_drop_analysis', clear
*Replace missing values in beta_init, ci_lower, and ci_upper with the first row's values,
*this if for graphing convenience:
replace beta_init = beta_init[1] if missing(beta_init)
replace ci_lower = ci_lower[1] if missing(ci_lower)
replace ci_upper = ci_upper[1] if missing(ci_upper)
*Drop the first row (initial full dataset row):
drop in 1
*
save `results_drop_analysis', replace
save results_drop_analysis.dta, replace
use results_drop_analysis.dta, clear
*
*Create a new variable for top- and bottom-coding:
gen logIncome_capped = logIncome_coeff
*
*Top-code: Assign a value of 2 to values greater than 2:
replace logIncome_capped = 2 if logIncome_coeff > 2
*
*Bottom-code: Assign a value of 0 to values less than 0:
replace logIncome_capped = 0 if logIncome_coeff < 0
*
*Create new variables to flag points capped at 2 (up) and 0 (down):
gen is_capped_top = (logIncome_coeff > 2)
gen is_capped_bottom = (logIncome_coeff < 0)
*
*Prepare Figure 11: Sensitivity of income elasticity of WTP estimates to randomly dropping data:
twoway (rarea ci_upper ci_lower perc_dropped, fcolor(gs12) lcolor(gs12) lwidth(medium)) ///
(line beta_init perc_dropped, lcolor(red) lwidth(thin)) ///
(scatter logIncome_capped perc_dropped if is_capped_top == 0 & is_capped_bottom == 0, ///
        mcolor(black) msymbol(o) msize(tiny)) /// Regular points
       (scatter logIncome_capped perc_dropped if is_capped_top == 1, ///
        mcolor(red) msymbol(o) msize(tiny)) /// Top-capped points
       (scatter logIncome_capped perc_dropped if is_capped_bottom == 1, ///
        mcolor(red) msymbol(o) msize(tiny)) /// Bottom-capped points
    , ytitle("Income elasticity of WTP") /// 
      xtitle("Percentage of data randomly dropped") ///
      yscale(range(0 2) noextend) /// Force y-axis to 0 to 2 range
	  xscale(range(0 90) noextend) /// Force x-axis to go from 0 to 90
      xlabel(0(20)90) ///
	  legend(order(2 "Full dataset estimate" 1 "95% CI on the full dataset estimate" ///
                   3 "Subset estimates within the range" 4 "Subset estimates outside the range") ///
             position(12) ring(0) colfirst rows(2) size(small) region(fcolor(white)))
*
graph export "Random_drop_analysis.pdf", as(pdf) name("Graph") replace
*/
********************************************************************************			 
*Testing percentage drops at the top of the income:	
*Also a bit computationally intensive so commented out until needed.		 		 		 
/*
use midpoint_dataset.dta, clear		
*	 		 
*Save the dataset once to keep the original data intact:
tempfile orig_data
save `orig_data', replace
*
*Initialize the results dataset to store the output from the different drops:
clear
set obs 0
gen perc_dropped = .
gen logIncome_coeff = .
gen beta_init = .
gen ci_lower = .
gen ci_upper = .
*
*Save it as results_top_end_analysis:
tempfile results_top_end_analysis
save `results_top_end_analysis', replace
*
*Initial regression on full dataset:
use `orig_data', clear
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
use `results_top_end_analysis', clear
set obs 1
*
*Store the coefficient and confidence intervals:
replace beta_init = _b[logIncome] in 1
replace ci_lower = _b[logIncome] - 1.96 * _se[logIncome] in 1
replace ci_upper = _b[logIncome] + 1.96 * _se[logIncome] in 1
*
save `results_top_end_analysis', replace
*
*Rank the data by logIncome:
use `orig_data', clear
egen rank_logIncome = rank(logIncome)
*
*Save the ranked dataset to a different tempfile:
tempfile ranked_data
save `ranked_data', replace
*
*Loop over dropping the top p% of data based on logIncome rank:
forvalues p = 1(1)90 {
    *Reload the ranked data with the rank variable:
    use `ranked_data', clear
    *Calculate the cutoff rank for top p% to drop:
    local cutoff = ceil(_N * `p'/100)
    *Drop the top p% of the data based on logIncome rank:
    drop if rank_logIncome <= `cutoff'
    *Run the regression on the remaining data:
    quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
    *Get the coefficient for logIncome:
    scalar beta_logIncome = _b[logIncome]
    *Load results_top_end_analysis to append the new results:
    use `results_top_end_analysis', clear
    *Add a new row (observation) to receive the new results:
    set obs `=_N + 1'
    *Store results in that new row:
    replace perc_dropped = `p' in `=_N'  // Percentage of data dropped
    replace logIncome_coeff = beta_logIncome in `=_N'
    *Save the updated results back to results_top_end_analysis:
    save `results_top_end_analysis', replace
}
*
*Load the compiled results:
use `results_top_end_analysis', clear
*Prepare comparison for plotting: beta_init, ci_lower, and ci_upper with the first row's values:
replace beta_init = beta_init[1] if missing(beta_init)
replace ci_lower = ci_lower[1] if missing(ci_lower)
replace ci_upper = ci_upper[1] if missing(ci_upper)
*Drop the first row (initial full dataset row):
drop in 1
*
save `results_top_end_analysis', replace 
save results_top_end_analysis.dta, replace
use results_top_end_analysis.dta, clear	 
*
*Create a new variable for top- and bottom-coding:
gen logIncome_capped = logIncome_coeff
*
*Top-code:
replace logIncome_capped = 2 if logIncome_coeff > 2
*
*Bottom-code:
replace logIncome_capped = 0 if logIncome_coeff < 0
*
*Create new variables to flag points capped at 2 (up) and 0 (down):
gen is_capped_top = (logIncome_coeff > 2)
gen is_capped_bottom = (logIncome_coeff < 0)
*
*Prepare Figure 9: Income elasticity of WTP estimates when dropping top income observations:
twoway (rarea ci_upper ci_lower perc_dropped, fcolor(gs12) lcolor(gs12) lwidth(medium)) ///
(line beta_init perc_dropped, lcolor(red) lwidth(thin)) ///
(scatter logIncome_capped perc_dropped if is_capped_top == 0 & is_capped_bottom == 0, ///
        mcolor(black) msymbol(o) msize(tiny)) ///
       (scatter logIncome_capped perc_dropped if is_capped_top == 1, ///
        mcolor(red) msymbol(o) msize(tiny)) ///
       (scatter logIncome_capped perc_dropped if is_capped_bottom == 1, ///
        mcolor(red) msymbol(o) msize(tiny)) ///
    , ytitle("Income elasticity of WTP") ///
      xtitle("Percentage of top income obervations dropped") ///
      yscale(range(0 2) noextend) /// 
	  xscale(range(0 90) noextend) /// 
      xlabel(0(20)90) ///
	  ylabel(0(0.5)2) ///
      legend(order(2 "Full dataset estimate" 1 "95% CI on the full dataset estimate" ///
                   3 "Subset estimates within the range" 4 "Subset estimates outside the range") ///
             position(12) ring(0) colfirst rows(2) size(small) region(fcolor(white)))
*
graph export "Drop_top_incomes_analysis.pdf", as(pdf) name("Graph") replace
*/
********************************************************************************
*Testing percentage drops at the bottom of the income: 	 
*Still computationally intensive, so commented out.
/*
use midpoint_dataset.dta, clear			 
*
*Save the dataset once to keep the original data intact:
tempfile orig_data
save `orig_data', replace
*
*Initialize the results dataset to store the output from the different drops:
clear
set obs 0
gen perc_dropped = .
gen logIncome_coeff = .
gen observations = .
gen beta_init = .
gen ci_lower = .
gen ci_upper = .
*
*Save it as results_bottom_end_analysis:
tempfile results_bottom_end_analysis
save `results_bottom_end_analysis', replace
*
*Initial regression on full dataset:
use `orig_data', clear
xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
*
use `results_bottom_end_analysis', clear
*
set obs 1
*Store the coefficient and confidence intervals:
replace beta_init = _b[logIncome] in 1
replace ci_lower = _b[logIncome] - 1.96 * _se[logIncome] in 1
replace ci_upper = _b[logIncome] + 1.96 * _se[logIncome] in 1
save `results_bottom_end_analysis', replace
*
*Rank the data by logIncome:
use `orig_data', clear
egen rank_logIncome = rank(logIncome)
*
*Save the ranked dataset to a different tempfile:
tempfile ranked_data
save `ranked_data', replace
*
*Loop over dropping the bottom p% of data based on logIncome rank:
forvalues p = 1(1)90 {
    *Reload the ranked data with the rank variable:
    use `ranked_data', clear
    *Calculate the cutoff rank for bottom p% to drop:
    local cutoff = ceil(_N * `p'/100)
    *Drop the bottom p% of the data based on logIncome rank:
    drop if rank_logIncome >= (_N - `cutoff' + 1)
    *Run the regression on the remaining data:
    quietly xtregre2 $dep_var $main_model [aweight = $main_sample_weight], i(StudyID)
    *Get the coefficient on logIncome:
    scalar beta_logIncome = _b[logIncome]
	scalar Observations = e(N)
    *Load results_bottom_end_analysis to append the new results:
    use `results_bottom_end_analysis', clear
    *Add a new row (observation) for the new results:
    set obs `=_N + 1'
    *Store results in the new row:
    replace perc_dropped = `p' in `=_N'  // Percentage of data dropped
    replace logIncome_coeff = beta_logIncome in `=_N'
    replace observations = Observations in `=_N'
    *Save the updated results back to results_bottom_end_analysis:
    save `results_bottom_end_analysis', replace
}
*
*Load the compiled results:
use `results_bottom_end_analysis', clear
*
*Prepare comparison for plotting: beta_init, ci_lower, and ci_upper with the first row's values:
replace beta_init = beta_init[1] if missing(beta_init)
replace ci_lower = ci_lower[1] if missing(ci_lower)
replace ci_upper = ci_upper[1] if missing(ci_upper)
*
*Drop the first row (initial full dataset row):
drop in 1
save `results_bottom_end_analysis', replace
save results_bottom_end_analysis.dta, replace
use results_bottom_end_analysis.dta, clear	 
*
*Create a new variable for top- and bottom-coding:
gen logIncome_capped = logIncome_coeff
*
*Top-code:
replace logIncome_capped = 2 if logIncome_coeff > 2
*
*Bottom-code:
replace logIncome_capped = 0 if logIncome_coeff < 0
*
*Create new variables to flag points capped:
gen is_capped_top = (logIncome_coeff > 2)
gen is_capped_bottom = (logIncome_coeff < 0)
*
*Prepare Figure 10: Income elasticity of WTP estimates when dropping bottom income observations:
twoway (rarea ci_upper ci_lower perc_dropped, fcolor(gs12) lcolor(gs12) lwidth(medium)) ///
(line beta_init perc_dropped, lcolor(red) lwidth(thin)) ///
(scatter logIncome_capped perc_dropped if is_capped_top == 0 & is_capped_bottom == 0, ///
        mcolor(black) msymbol(o) msize(tiny)) /// 
       (scatter logIncome_capped perc_dropped if is_capped_top == 1, ///
        mcolor(red) msymbol(o) msize(tiny)) /// 
       (scatter logIncome_capped perc_dropped if is_capped_bottom == 1, ///
        mcolor(red) msymbol(o) msize(tiny)) /// 
    , ytitle("Income elasticity of WTP") /// 
      xtitle("Percentage of bottom income obervations dropped") ///
      yscale(range(0 2) noextend) ///
  	  xscale(range(0 90) noextend) ///
      xlabel(0(20)90) ///
	  ylabel(0(0.5)2) ///
      legend(order(2 "Full dataset estimate" 1 "95% CI on the full dataset estimate" ///
                   3 "Subset estimates within the range" 4 "Subset estimates outside the range") ///
             position(12) ring(0) colfirst rows(2) size(small) region(fcolor(white)))
*
graph export "Drop_bottom_incomes_analysis.pdf", as(pdf) name("Graph") replace
*/	 
********************************************************************************
*Running the specification chart:
*Also ccomputationally intensive so commented out until needed.	  
*Note that building the specification chart dataset is based on the inclusion versus 
*exclusion of variables over several runs.
/*
*Bringing in the in medio dataset:	 
clear all 
use midpoint_dataset.dta, clear			 
save temp_for_spec.dta, replace
*
*Writing the estimation and storage process as a function:
cap program drop specchart
program specchart
syntax varlist, [replace] spec(string)
	*Save current data:
	tempfile temp
	save "`temp'",replace
	*Dataset framework for storing estimates:
	if "`replace'"!=""{
			clear
			gen beta=.
			gen se=.
			gen spec_id=.
			gen u95=.
			gen u90=.
			gen l95=.
			gen l90=.
			gen r2=.
			gen predictors = ""
			save "estimates.dta",replace
	}	
	else{
		*Loading the dataset:
		use "estimates.dta",clear
	}
	*Add the observation:
	local obs=_N+1
	set obs `obs'
	replace spec_id=`obs' if _n==`obs'
	*Store the estimates:
	replace beta =_b[`varlist'] if spec_id==`obs'
	replace se=_se[`varlist'] if spec_id==`obs'
	replace u95=beta+1.96*se if spec_id==`obs'
	replace u90=beta+1.645*se if spec_id==`obs'
	replace l95=beta-1.96*se if spec_id==`obs'
	replace l90=beta-1.645*se if spec_id==`obs'
	replace r2=e(r2_o) if spec_id==`obs'
	replace predictors= "`spec'" if spec_id==`obs'
	*Store the specification:
	foreach s in `spec'{
		cap gen `s'=1 if spec_id==`obs'
		cap replace `s'=1 if spec_id==`obs'
	}
		save "estimates.dta",replace
		*If system cannot handle the repeated process, add a pause here, e.g.:
		*sleep 50
	use `temp',clear
end
*
set matsize 3000
*Estimate primary and all combination of covariates estimations: 
*Baseline:
xtregre2 $dep_var logIncome $linear_controls_spec_chart $big_countries [aweight = $main_sample_weight], i(StudyID)
*
*Run the program and save the results:
specchart  logIncome,spec(main sample`i' linear) replace
*
*Estimate including all other combinations:
tuples $linear_controls_spec_chart
*
timer clear
timer on 1
quietly forvalues j = 1/`ntuples' {
	xtregre2 $dep_var logIncome `tuple`j'' $big_countries [aweight = $main_sample_weight], i(StudyID)
	*Run the program and save the results for all other combinations of variables:
	cap specchart logIncome,spec(interactions sample`i' linear)
	if _rc != 0 {
		di "Error code: `=_rc'"
		use midpoint_dataset.dta, clear			 
	}
	*Show progress every 500 iterations:
    if mod(`j', 500) == 0 {
		noisily display "Completed `j' out of `ntuples' iterations"
	}
}
timer off 1
timer list
*
*Generating Figure 6: Income elasticity of WTP estimates based on alternative model specifications
*Use our stored specification chart estimates:
use estimates.dta, clear
*
*Sort estimates by coeffiecent size and generate ranking:
sort beta
gen rank=_n
*
save estimates_spec_chart.dta, replace
*	
*Plot the specification chart:
use estimates_spec_chart.dta, clear
tw  (scatter beta rank if main==1, mcolor(red) msymbol(D)  msize(small)) ///  main specification 
   (rbar u95 l95 rank, fcolor(gs6) lcolor(gs12) lwidth(none)) /// confidence interval
   (scatter beta rank, mcolor(black) msymbol(D) msize(small)) ///  point estimates
  (scatter beta rank if main==1, mcolor(red) msymbol(D)  msize(small)) ///  
   ,legend (order(1 "Main specification" 3 "Point estimates" 2 "95% CI") region(lcolor(white)) ///
   pos(12) ring(1) rows(1) size(small) symysize(small) symxsize(small)) ///
   xtitle(" ") ytitle("Income elasticity of WTP", size(small)) ///
   yscale() xscale() ylab(0.2(0.1)1.2, angle(horizontal) labs(3)) xlab("", noticks)  ///
   graphregion (fcolor(white) lcolor(white)) plotregion(fcolor(white) lcolor(white)) yline(1)
*
graph export "WB_specification_graph.pdf", as(pdf) name("Graph") replace
*
*Find the main estimate's ranking within the alternatives (32767 options):
tab rank if main==1
su rank beta
sort beta
quietly su rank if main==1
local main_rank = r(mean)
quietly su rank
local max_rank = r(max)
di "Percentile of main estimate is: " round(100*( `main_rank' / `max_rank' ), 1) 
quietly su beta
di "Minimum estimate is: " round(r(min), 0.01)
di "Maximum estimate is: " round(r(max), 0.01)
*/
********************************************************************************