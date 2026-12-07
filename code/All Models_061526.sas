
/*************************************************************
NAME: Intern.pca_clean
DATE: Feb. 20th, 2024
CREATED BY: Ziad Zakaria 
PURPOSE: DCIS_CVD -- Analysis Dataset
**************************************************************/

libname c "C:\Users\zakariz1\Downloads\CVD";
Option pageno=1;
Option fmtsearch=(c);

PROC IMPORT
DATAFILE="C:\Users\zakariz1\Downloads\CVD\dcis_cvd_cleaned_2024_05_16.xlsx"
OUT=dcis_cvd_dat
DBMS=xlsx
REPLACE;
run;

proc contents data = dcis_cvd_dat; run;

Data dcis_cvd_dat;
	set dcis_cvd_dat;

Format race_ethnicity newrace. race_ethnicity_new raceethd. inc_cat inc_cat. agedxcat1 age_cat. agegroup agegroup. recoded_income income. newincome nwincom. newrurality org_rur. cat_rural rurality. ;

Run;



ods pdf file='C:\Users\zakariz1\Downloads\CVD\Results Outputs\HR_raceeth_2026_06_15.pdf';
***************************************************************
MODEL 2 - Multivariate Models 	- Exposure: race/ethnicity	  *
***************************************************************;

*1) Overall CVD;
proc freq data = dcis_cvd_dat; tables overall_cvd*race_ethnicity_new/list missing;
where All_causes_of_death =1; run;

proc phreg data = dcis_cvd_dat plots=survival;
	class race_ethnicity_new (ref='Non-Hispanic White') yrdxcat1 surgcat1 rad1;
	model pyt*overall_cvd(0) = race_ethnicity_new agedx1 yrdxcat1 surgcat1 rad1/risklimits ;
	title1 "Model 2 - Multivariable-adjusted";
run;
*removed laterality on 02/13/24; 

*2) Heart disease;
proc freq data = dcis_cvd_dat; tables heart_disease*race_ethnicity_new/list missing;
where All_causes_of_death =1; run;

proc phreg data = dcis_cvd_dat plots=survival;
	class race_ethnicity_new (ref='Non-Hispanic White') yrdxcat1 surgcat1  rad1;
	model pyt*heart_disease(0) = race_ethnicity_new agedx1 yrdxcat1 surgcat1 rad1/risklimits ;
run;

*3) Cerebrovascular disease;
proc freq data = dcis_cvd_dat; tables cerebrovascular_disease*race_ethnicity_new/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat plots=survival;
	class race_ethnicity_new (ref='Non-Hispanic White') yrdxcat1 surgcat1  rad1;
	model pyt*cerebrovascular_disease(0) = race_ethnicity_new agedx1 yrdxcat1 surgcat1 rad1/risklimits ;
run;

ods pdf close;
run;





ods pdf file='C:\Users\zakariz1\Downloads\CVD\Results Outputs\HR_income_2026_06_15.pdf';
*****************************************************************
MODEL 2 - Multivariate Models -- Exposure: Household Income
*****************************************************************;

proc freq data = dcis_cvd_dat; tables overall_cvd*recoded_income/list missing;
where All_causes_of_death =1; run;


*1) Overall CVD;
proc phreg data = dcis_cvd_dat  plots=survival;
	class recoded_income(order=internal ref='>=75,000') yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*overall_cvd(0) = recoded_income agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new /risklimits ;
run;
*P-trend;
proc phreg data = dcis_cvd_dat plots=survival;
	class yrdxcat1 surgcat1  rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*overall_cvd(0) = recoded_income agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new /risklimits ;
run;

*2) Heart disease;
proc freq data = dcis_cvd_dat; tables heart_disease*recoded_income/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat plots=survival;
	class recoded_income(order=internal ref='>=75,000')  yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*heart_disease(0) = recoded_income  agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/risklimits ;
run;
*P-trend;
proc phreg data = dcis_cvd_dat plots=survival;
	class yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*heart_disease(0) = recoded_income  agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new/risklimits ;
run;

*3) Cerebrovascular disease;
proc freq data = dcis_cvd_dat; tables cerebrovascular_disease*recoded_income/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat plots=survival;
	class recoded_income(order=internal ref='>=75,000')  yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*cerebrovascular_disease(0) = recoded_income  agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/risklimits ;
run;
*P-trend;
Proc phreg data = dcis_cvd_dat plots=survival;
	class yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*cerebrovascular_disease(0) = recoded_income  agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new/risklimits ;
run;

ods pdf close;
run;




ods pdf file='C:\Users\zakariz1\Downloads\CVD\Results Outputs\HR_rurality_2026_06_15.pdf';
*****************************************************
MODEL 2 - Multivariate Models -- Exposure: Rurality *
*****************************************************;
proc freq data = dcis_cvd_dat; tables overall_cvd*newrurality/list missing;
where All_causes_of_death =1; run;


*1) Overall CVD;
proc phreg data = dcis_cvd_dat plots=survival;
	class newrurality (ref='Metropolitan, > 1 million') yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*overall_cvd(0) = newrurality agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new /risklimits ;
run;



*2) Heart disease;
proc freq data = dcis_cvd_dat; tables heart_disease*newrurality/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat plots=survival;
	class newrurality (ref='Metropolitan, > 1 million') yrdxcat1 surgcat1  rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*heart_disease(0) = newrurality  agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new/risklimits ;
run;

*3) Cerebrovascular disease;
proc freq data = dcis_cvd_dat; tables cerebrovascular_disease*newrurality/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat plots=survival;
	class newrurality (ref='Metropolitan, > 1 million')yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*cerebrovascular_disease(0) = newrurality agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/risklimits ;
run;

ods pdf close;
run;
