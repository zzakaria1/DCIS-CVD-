/*************************************************************
NAME: DCIS_CVD_clean_Dataset
DATE: May 16th, 2024
CREATED BY: Ziad Zakaria 
PURPOSE: DCIS_CVD -- Clean dataset
**************************************************************/


libname c "C:\Users\zakariz1\Downloads\CVD";
Option pageno=1;
Option fmtsearch=(c);

PROC IMPORT
DATAFILE="C:\Users\zakariz1\Downloads\CVD\dcis_cvd_cleaned_2024_05_16.xlsx"
OUT=c.clean_dcis_cvd
DBMS=xlsx
REPLACE;
run;


*different files for programs for exclusion, reading in data, data management and set exclusion file,  ;
Proc format library=c ;
	value age_cat  0 = '<40'
		           1 = '40-49'
		           2 = '50-59'
		           3 = '60-69'
		           4 = '>70';

	value income   0 = '<50,000'
				   1 = '50,000 to 59,999'
				   2 = '60,000 to 69,999'
				   3 = '70,000 to 74,999'
				   4 = '>=75,000';

	value agegroup 0 = '<65'
				   1 = '65+';

	value nwincom  0 = "<$50,000"
				   1 = "$50,000+";

	value inc_cat  0 = "<$70,000"
                   1 = "$70,000+";

	value rurality 0 = 'Metropolitan area'
				   1 = 'Non-metropolitan area';

	value org_rur  0 =  'Non-metropolitan, not adjacent to metropolitan'
    			   1 =	'Non-metropolitan, adjacent to metropolitan'
   				   2 =  'Metropolitan, < 250,000'
    			   3 =  'Metropolitan, 250,000 to 1 million'
                   4 =  'Metropolitan, > 1 million';

	value newrace  0 = 'Non-Hispanic White'
				   1 = 'Hispanic (All Races)'
				   2 = 'Non-Hispanic American Indian/Alaska Na'
				   3 = 'Non-Hispanic Asian or Pacific Islander'
				   4 = 'Non-Hispanic Black';

	value raceethd 0 = 'Non-Hispanic White'
				   1 = 'Hispanic (All Races)'
				   2 = 'Non-Hispanic American Indian/Alaska Na'
				   3 = 'Non-Hispanic Asian American'
				   4 = 'Non-Hispanic Native Hawaiian and other Pacific Islander'
				   5 = 'Non-Hispanic Black';
Run;

proc freq data=c.clean_dcis_cvd;
where event =1;
tables cod;
run; 


Data c.clean_dcis_cvd;
	set c.clean_dcis_cvd;

	*create cat variable for age ;
    agedxcat1 = .;
    agedxcat1 = agedx1; 
	if agedx1 <= 40 then agedxcat1 = 0;
	if 40 < agedx1 <= 49 then agedxcat1 = 1;
	if 49 < agedx1 <= 59 then agedxcat1 = 2;
	if 59 < agedx1 <= 69 then agedxcat1 = 3;
	if 69 < agedx1 then agedxcat1 = 4;
	
	agegroup = .;
	if agedx1 <=65 then agegroup = 0;
	if agedx1 >=65 then agegroup = 1;
	
	recoded_income = .;
	if medianhouseholdincomeinflationad in ( '< $35,000' '$35,000 - $39,999'  '$40,000 - $44,999' '$45,000 - $49,999') then recoded_income = 0;
  	if medianhouseholdincomeinflationad in ( '$50,000 - $54,999'  '$55,000 - $59,999') then recoded_income = 1;
    if medianhouseholdincomeinflationad in ( '$60,000 - $64,999'  '$65,000 - $69,999') then recoded_income = 2;
    if medianhouseholdincomeinflationad in ( '$70,000 - $74,999') then recoded_income = 3;
    if medianhouseholdincomeinflationad in ('$75,000+') then recoded_income = 4;
	
	*income <$50k and >=70k;
	newincome = .;
	if medianhouseholdincomeinflationad in ('< $35,000' '$35,000 - $39,999'  '$40,000 - $44,999' '$45,000 - $49,999') then newincome = 0;
	if medianhouseholdincomeinflationad in ('$50,000 - $54,999'  '$55,000 - $59,999' '$60,000 - $64,999'  '$65,000 - $69,999' '$70,000 - $74,999' '$75,000+') then newincome = 1;
	
	*Income <$70k and >70K;
    inc_cat = .;
	if medianhouseholdincomeinflationad in ('< $35,000' '$35,000 - $39,999'  '$40,000 - $44,999' '$45,000 - $49,999' '$50,000 - $54,999'  '$55,000 - $59,999' '$60,000 - $64,999'  '$65,000 - $69,999') then inc_cat = 0;
	if medianhouseholdincomeinflationad in ('$70,000 - $74,999' '$75,000+') then inc_cat = 1;
	

	newrurality = .;
	if ruralurbancontinuumcode in ('Counties in metropolitan areas ge 1 million pop') then newrurality =4;
	if ruralurbancontinuumcode in ('Counties in metropolitan areas of 250,000 to 1 million pop') then newrurality =3;
	if ruralurbancontinuumcode in ('Counties in metropolitan areas of lt 250 thousand pop')then newrurality =2;
	if ruralurbancontinuumcode in ('Nonmetropolitan counties adjacent to a metropolitan area') then newrurality =1;
	if ruralurbancontinuumcode in ('Nonmetropolitan counties not adjacent to a metropolitan area' ) then newrurality = 0;

	cat_rural = .;
	if ruralurbancontinuumcode in ('Counties in metropolitan areas ge 1 million pop' 'Counties in metropolitan areas of 250,000 to 1 million pop' 'Counties in metropolitan areas of lt 250 thousand pop')then cat_rural =0;
	if ruralurbancontinuumcode in ('Nonmetropolitan counties adjacent to a metropolitan area' 'Nonmetropolitan counties not adjacent to a metropolitan area' ) then cat_rural = 1;

	*race/ethnicity numeric; 
	race_ethnicity = .;
	If raceeth in ("Non-Hispanic White")  then race_ethnicity = 0;
	If raceeth in ("Hispanic (All Races)") then race_ethnicity = 1;
	If raceeth in ("Non-Hispanic American Indian/Alaska Na") then race_ethnicity = 2;
	If raceeth in ("Non-Hispanic Asian or Pacific Islander") then race_ethnicity = 3;
	If raceeth in ("Non-Hispanic Black") then race_ethnicity = 4;
	

	race_ethnicity_new = .;

  	if raceeth in ("Non-Hispanic White") then race_ethnicity_new = 0;
  	if raceeth in ("Hispanic (All Races)") then race_ethnicity_new = 1;
  	if raceeth in ("Non-Hispanic American Indian/Alaska Na") and raceethd in ("American Indian/Ala") then race_ethnicity_new = 2;
  	if raceeth in ("Non-Hispanic Asian or Pacific Islander") and raceethd in ("Chinese" "Hawaiian" "Japanese" "Korean (1988+)" "Asian Indian (2010+" 
                  "Asian Indian or Pak"  "Filipino" "Vietnamese (1988+)" "Pakistani (2010+)" "Other Asian (1991+)" "Thai (1994+)" "Laotian (1988+)"
				  "Hmong (1988+)" "Kampuchean (1988+)"
                    ) then race_ethnicity_new = 3;
  	if raceeth in ("Non-Hispanic Asian or Pacific Islander") and raceethd in ("Hawaiian" "Micronesian, NOS (1" "Chamorran (1991+)" "Guamanian, NOS (199" "Polynesian, NOS (19" 
                    "Tahitian (1991+)" "Samoan (1991+)" "Tongan (1991+)" "Melanesian, NOS (19" "Fiji Islander (1991" "New Guinean (1991+)" "Pacific Islander, N" ) then race_ethnicity_new = 4;
 	if raceeth in ("Non-Hispanic Black") then race_ethnicity_new = 5;

	*binary variables for heart disease and cerebrovascular disease;
	Alive = 0;
	All_causes_of_death = 0;
	Overall_CVD = 0;
	heart_disease = 0;
    cerebrovascular_disease = 0;
	breast_cancer = 0;
	othermortality=0;

	
	if cod in ("Alive") and event = . then alive = 1; 
	if cod in ("Accidents and Adverse Effects" "Acute Lymphocytic Leukemia" "Acute Monocytic Leukemia" "Acute Myeloid Leukemia" "Aleukemic, Subleukemic and NOS" "Alzheimers (ICD-9 and 10 only)" "Anus, Anal Canal and Anorectum"
				"Aortic Aneurysm and Dissection" "Atherosclerosis" "Bones and Joints" "Brain and Other Nervous System" "Breast" "Cerebrovascular Diseases (I60-I69)" "Certain Conditions Originating in Perinatal P"
				"Cervix Uteri" "Chronic Liver Disease and Cirrhosis" "Chronic Lymphocytic Leukemia" "Chronic Myeloid Leukemia" "Chronic Obstructive Pulmonary Disease and All" "Colon excluding Rectum" "Complications of Pregnancy, Childbirth, Puerp"
				"Congenital Anomalies" "Corpus Uteri" "Diabetes Mellitus" "Diseases of Heart (I00-I09,I11,I13,I20-I51)" "Esophagus" "Eye and Orbit" "Gallbladder" "Gum and Other Mouth" "Hodgkin Lymphoma" 
				"Homicide and Legal Intervention" "Hypertension without Heart Disease" "In situ, benign or unknown behavior neoplasm" "Intrahepatic Bile Duct" "Kidney and Renal Pelvis" "Larynx" "Liver" "Lung and Bronchus"
				"Melanoma of the Skin" "Miscellaneous Malignant Cancer" "Myeloma" "Nasopharynx" "Nephritis, Nephrotic Syndrome and Nephrosis" "Non-Hodgkin Lymphoma" "Non-Melanoma Skin" "Nose, Nasal Cavity and Middle Ear""Oropharynx"
				"Other Acute Leukemia" "Other Biliary" "Other Cause of Death" "Other Digestive Organs" "Other Diseases of Arteries, Arterioles, Capil" "Other Endocrine including Thymus" "Other Female Genital Organs" "Other Infectious and Parasitic Diseases"
				"Other Lymphocytic Leukemia" "Other Myeloid/Monocytic Leukemia" "Other Oral Cavity and Pharynx" "Other Urinary Organs" "Ovary" "Pancreas" "Peritoneum, Omentum and Mesentery" "Pleura" "Pneumonia and Influenza" "Prostate"
				"Rectum and Rectosigmoid Junction" "Retroperitoneum" "Salivary Gland" "Septicemia" "Small Intestine" "Soft Tissue including Heart" "State DC not available or state DC available" "Stomach" "Stomach and Duodenal Ulcers" "Suicide and Self-Inflicted Injury"
				"Symptoms, Signs and Ill-Defined Conditions" "Thyroid"	"Tongue" "Tonsil" "Trachea, Mediastinum and Other Respiratory Or" "Tuberculosis" "Ureter" "Urinary Bladder" "Uterus, NOS" "Vagina" "Vulva") and event=1 then All_causes_of_death = 1;
	/*Define Overall CVD */
	if cod in ("Hypertension without Heart Disease" "Diseases of Heart (I00-I09,I11,I13,I20-I51)" "Cerebrovascular Diseases (I60-I69)" "Atherosclerosis"
			"Aortic Aneurysm and Dissection" "Other Diseases of Arteries, Arterioles, Capil" ) and event=1 then Overall_CVD = 1;
    /* Define heart disease */
    if cod in ("Diseases of Heart (I00-I09,I11,I13,I20-I51)") and event =1 then heart_disease = 1;
	*add and if event = 1 ; 

    /* Define cerebrovascular disease */
    if cod in ("Cerebrovascular Diseases (I60-I69)") and event =1 then cerebrovascular_disease = 1;

	/* Define Breast Cancer Outcome */
	if cod in ("Breast") and event =1 then breast_cancer = 1;

	/*Define other mortality (non-cvd and non-bc deaths) */
	if  event=1 and breast_cancer=0 and Overall_CVD=0 then othermortality=1;

	if lat1 in ("Bilateral, single primary", "Only one side - side unsp", "Paired site, but no infor") then lat1_2 = "Other/Unknown";
    else lat1_2=lat1;

   /* Check conditions and assign values to right_left_radio */
  	if lat1_2 = 'Right - origi' and rad1 = 'Yes' then right_left_radio = 'Right';
  	else if lat1_2 = 'Left - origin' and rad1 = 'Yes' then right_left_radio = 'Left';
	else if lat1_2 = 'Other/Unknown' and rad1 = 'Yes' then right_left_radio = 'None/Unknown';
	else if rad1 = 'None/Unknown' then right_left_radio = 'None/Unknown'; 

Label  pyt = 'Person Time Years'
	   chemo1 = 'Chemotherapy'
	   rad1   = 'Radiotherapy'
	   lat1_2 = 'Laterality';

Format race_ethnicity newrace. race_ethnicity_new raceethd. inc_cat inc_cat. agedxcat1 age_cat. agegroup agegroup. recoded_income income. newincome nwincom. newrurality org_rur. cat_rural rurality. ;
Run; *overal population 158,072;


*checking the number of events;
proc freq data=c.clean_dcis_cvd;
tables Alive All_causes_of_death Overall_CVD heart_disease cerebrovascular_disease breast_cancer othermortality/ missing;
run; 

*crosstabing the old and new;
proc freq data=c.clean_dcis_cvd; tables agegroup*agedx1; run;
proc freq data=c.clean_dcis_cvd; tables raceethd*race_ethnicity_new; run;
proc freq data=c.clean_dcis_cvd; tables medianhouseholdincomeinflationad*inc_cat; run;
proc freq data=c.clean_dcis_cvd; tables medianhouseholdincomeinflationad*newincome; run;

/*proc export data = c.clean_dcis_cvd*/
/*	outfile = "C:\Users\zakariz1\Downloads\CVD\dcis_cvd_cleaned_2024_07_01.xlsx"*/
/*	dbms = xlsx replace;*/
/*	sheet = "DCIS_CVD";*/
/*run;*/

proc contents;
run;
*check frequency for events of interest;
proc freq data=c.clean_dcis_cvd; tables ruralurbancontinuumcode*newrurality; run;
proc freq data=c.clean_dcis_cvd; tables race_ethnicity*race_ethnicity_new; run; 
proc freq data=c.clean_dcis_cvd; tables medianhouseholdincomeinflationad; where newrurality = 1; run; 
