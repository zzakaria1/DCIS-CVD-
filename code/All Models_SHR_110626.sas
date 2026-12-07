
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

	if Alive = 1 then status_cvd = 0; *0 = alive;
	else if Alive = 0 and overall_cvd = 1 then status_cvd = 1; *cvd death;
	else if Alive = 0 then status_cvd = 2; *all other death;

	if Alive = 1 then status_hd = 0; *0 = Alive;
	else if Alive = 0 and heart_disease = 1 then status_hd = 1;  *heart disease death; 
	else if Alive = 0 then status_hd = 2; *all other death;


	if Alive = 1 then status_crvd = 0; *0 = Alive;
	else if Alive = 0 and cerebrovascular_disease = 1 then status_crvd = 1; *cerebrovascular diseases death; 
	else if Alive = 0 then status_crvd = 2; *all other death;

	if cat_rural = 1 and newincome = 0 then rural_income_group = "Rural <50K";
    else if cat_rural = 1 and newincome = 1 then rural_income_group = "Rural >=50K";
    else if cat_rural = 0 and newincome = 0 then rural_income_group = "Urban <50K";
    else if cat_rural = 0 and newincome = 1 then rural_income_group = "Urban >=50K";


Format race_ethnicity newrace. race_ethnicity_new raceethd. inc_cat inc_cat. agedxcat1 age_cat. agegroup agegroup. recoded_income income. newincome nwincom. newrurality org_rur. cat_rural rurality. ;

Run;



ods pdf file='C:\Users\zakariz1\Downloads\CVD\DCIS CVD\Results Outputs\Figure1_sHR_raceeth_2026_11_06.pdf';
***************************************************************
MODEL 2 - Multivariate Models 	- Exposure: race/ethnicity	  *
***************************************************************;

*1) Overall CVD;
proc freq data = dcis_cvd_dat; tables overall_cvd*race_ethnicity_new/list missing;
where All_causes_of_death =1; run;

proc phreg data = dcis_cvd_dat;
	class race_ethnicity_new (ref='Non-Hispanic White') yrdxcat1 surgcat1 rad1;
	model pyt*status_cvd(0) = race_ethnicity_new agedx1 yrdxcat1 surgcat1 rad1/eventcode=1 risklimits ;
	title1 "Model 2 - Multivariable-adjusted";
run;
*removed laterality on 02/13/24; 

*2) Heart disease;
proc freq data = dcis_cvd_dat; tables heart_disease*race_ethnicity_new/list missing;
where All_causes_of_death =1; run;

proc phreg data = dcis_cvd_dat;
	class race_ethnicity_new (ref='Non-Hispanic White') yrdxcat1 surgcat1  rad1;
	model pyt*status_hd(0) = race_ethnicity_new agedx1 yrdxcat1 surgcat1 rad1/ eventcode=1 risklimits ;
run;

*3) Cerebrovascular disease;
proc freq data = dcis_cvd_dat; tables cerebrovascular_disease*race_ethnicity_new/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat;
	class race_ethnicity_new (ref='Non-Hispanic White') yrdxcat1 surgcat1  rad1;
	model pyt*status_crvd(0) = race_ethnicity_new agedx1 yrdxcat1 surgcat1 rad1/eventcode=1 risklimits ;
run;

ods pdf close;
run;





ods pdf file='C:\Users\zakariz1\Downloads\CVD\DCIS CVD\Results Outputs\Figure1_sHR_income_2026_11_06.pdf';
*****************************************************************
MODEL 2 - Multivariate Models -- Exposure: Household Income
*****************************************************************;

proc freq data = dcis_cvd_dat; tables overall_cvd*recoded_income/list missing;
where All_causes_of_death =1; run;


*1) Overall CVD;
proc phreg data = dcis_cvd_dat;
	class recoded_income(order=internal ref='>=75,000') yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_cvd(0) = recoded_income agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new/ eventcode=1 risklimits ;
run;
*P-trend;
proc phreg data = dcis_cvd_dat;
	class yrdxcat1 surgcat1  rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_cvd(0) = recoded_income agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new / eventcode=1 risklimits ;
run;

*2) Heart disease;
proc freq data = dcis_cvd_dat; tables heart_disease*recoded_income/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat;
	class recoded_income(order=internal ref='>=75,000')  yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_hd(0) = recoded_income  agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/ eventcode = 1 risklimits ;
run;
*P-trend;
proc phreg data = dcis_cvd_dat;
	class yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_hd(0) = recoded_income  agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new/ eventcode = 1 risklimits ;
run;

*3) Cerebrovascular disease;
proc freq data = dcis_cvd_dat; tables cerebrovascular_disease*recoded_income/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat;
	class recoded_income(order=internal ref='>=75,000')  yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_crvd(0) = recoded_income  agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/eventcode=1 risklimits ;
run;
*P-trend;
Proc phreg data = dcis_cvd_dat;
	class yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_crvd(0) = recoded_income  agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new/ eventcode=1 risklimits ;
run;

ods pdf close;
run;




ods pdf file='C:\Users\zakariz1\Downloads\CVD\DCIS CVD\Results Outputs\Figure1_sHR_rurality_2026_11_06.pdf';
*****************************************************
MODEL 2 - Multivariate Models -- Exposure: Rurality *
*****************************************************;
proc freq data = dcis_cvd_dat; tables overall_cvd*newrurality/list missing;
where All_causes_of_death =1; run;


*1) Overall CVD;
proc phreg data = dcis_cvd_dat;
	class newrurality (ref='Metropolitan, > 1 million') yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_cvd(0) = newrurality agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new / eventcode=1 risklimits ;
run;



*2) Heart disease;
proc freq data = dcis_cvd_dat; tables heart_disease*newrurality/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat;
	class newrurality (ref='Metropolitan, > 1 million') yrdxcat1 surgcat1  rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_hd(0) = newrurality  agedx1 yrdxcat1 surgcat1  rad1 race_ethnicity_new/ eventcode=1 risklimits ;
run;

*3) Cerebrovascular disease;
proc freq data = dcis_cvd_dat; tables cerebrovascular_disease*newrurality/list missing;
where All_causes_of_death =1; run;


proc phreg data = dcis_cvd_dat;
	class newrurality (ref='Metropolitan, > 1 million')yrdxcat1 surgcat1 rad1 race_ethnicity_new(ref='Non-Hispanic White');
	model pyt*status_crvd(0) = newrurality agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/ eventcode=1 risklimits ;
run;

ods pdf close;
run;


proc freq data = dcis_cvd_dat; table rural_income_group/list missing; run;



ods pdf file='C:\Users\zakariz1\Downloads\CVD\DCIS CVD\Results Outputs\Figure1D_sHR_2026_11_06.pdf';
**************
Joint Models *
**************;

*1) Overall CVD;
proc phreg data=dcis_cvd_dat;
    class rural_income_group (ref='Urban >=50') yrdxcat1 surgcat1 rad1 race_ethnicity_new (ref='Non-Hispanic White');
    model pyt*status_cvd(0) = rural_income_group agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/ eventcode=1 risklimits;
    hazardratio rural_income_group;
    title1 "Fine and Gray Model for Overall CVD Mortality";
run;

*2) Heart disease;
proc phreg data=dcis_cvd_dat;
    class rural_income_group (ref='Urban >=50') yrdxcat1 surgcat1 rad1 race_ethnicity_new (ref='Non-Hispanic White');
    model pyt*status_hd(0) = rural_income_group agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/ eventcode=1 risklimits;
    hazardratio rural_income_group;
    title1 "Fine and Gray Model for Heart Disease Mortality";
run;

*3) Cerebrovascular disease;
proc phreg data=dcis_cvd_dat;
    class rural_income_group (ref='Urban >=50') yrdxcat1 surgcat1 rad1 race_ethnicity_new (ref='Non-Hispanic White');
    model pyt*status_crvd(0) = rural_income_group agedx1 yrdxcat1 surgcat1 rad1 race_ethnicity_new/ eventcode=1 risklimits;
    hazardratio rural_income_group;
    title1 "Fine and Gray Model for Heart Disease Mortality";
run;

ods pdf close;
run;
