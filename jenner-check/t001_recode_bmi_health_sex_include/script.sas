***Mock rows shaped like the NHANES 2015-2016 variables the script reads (data.bmx_i, huq_i, demo_i, pah_i merged)***;
data workdata1;
  input SEQN BMDBMIC HUQ010 HUQ030 RIAGENDR RIDAGEYR WTSA2YR;
  datalines;
83732 3 2 7 1 5 10177.2
83733 1 5 2 1 5 0
83734 . 4 1 1 10 0
83735 . 5 7 1 10 7562.0
83736 4 2 . 1 21 0
83737 1 5 . 1 14 44166.1
83738 1 5 2 2 20 22278.1
83739 4 3 3 1 8 18425.3
83740 3 5 7 2 17 0
83741 . 4 2 2 7 28193.4
83742 1 9 . 2 13 37690.3
83743 4 1 1 2 18 8575.0
83744 3 7 . 2 12 44414.5
83745 1 4 3 1 22 11440.3
83746 2 7 2 2 15 0
83747 4 4 . 2 7 50060.4
83748 4 3 7 1 7 13321.4
83749 2 1 7 1 11 13012.2
83750 3 5 . 2 7 33352.0
83751 1 4 . 2 15 10694.5
83752 4 1 2 1 9 11046.1
83753 1 1 1 1 20 0
83754 1 9 2 2 7 57550.7
83755 3 4 1 1 18 59620.6
83756 3 1 2 1 13 31324.2
83757 2 5 1 1 19 0
83758 . 3 1 2 19 0
83759 . 5 . 2 10 0
83760 2 9 7 1 9 0
83761 1 9 3 2 11 15650.5
83762 4 9 3 2 5 0
83763 3 2 7 1 18 23920.4
83764 1 9 1 2 9 14818.7
83765 3 1 7 2 15 0
83766 2 2 1 1 21 0
83767 . 9 . 2 14 0
83768 1 9 1 1 16 0
83769 1 3 2 2 19 18229.7
83770 . 4 2 1 14 41436.1
83771 4 9 . 1 20 13351.0
;
run;

***RECODE AND CLEAN DATA***;

***BMI - Child***;
***This had to be recoded because the expected cell count was too low for the chi-square. I re-coded underweight as "missing";
***And I collapsted "Obese" and "overweight";
data workdata1; set workdata1;
if BMDBMIC=1 then bmi4=0;
if BMDBMIC=2 then bmi4=0;
if BMDBMIC=3 then bmi4=1;
if BMDBMIC=4 then bmi4=1;
if BMDBMIC=. then bmi4=.;
*check to see if recoding worked correctly;
proc freq; tables BMDBMIC*bmi4/list;
run;


***General Health Condition for Use***;
***Collapsted "poor" and "fair" health because of expected cell counts less than 5 for the chi-sq;
data workdata1; set workdata1;
if HUQ010=1 then generalhealth5=0;
if HUQ010=2 then generalhealth5=1;
if HUQ010=3 then generalhealth5=2;
if HUQ010=4 then generalhealth5=3;
if HUQ010=5 then generalhealth5=3;
if HUQ010=7 then generalhealth5=.;
if HUQ010=9 then generalhealth5=.;
if HUQ010=. then generalhealth5=.;
proc freq; tables HUQ010*generalhealth5/list;
run;

***Routine Place to go for Healthcare***;
***This had to be recoded to collapse "yes" and "more than 1 place" because of "more than one place" had too few for the chi-square;
data workdata1; set workdata1;
if HUQ030=1 then routinecare3=0;
if HUQ030=2 then routinecare3=1;
if HUQ030=3 then routinecare3=0;
if HUQ030=7 then routinecare3=.;
if HUQ030=9 then routinecare3=.;
if HUQ030=. then routinecare3=.;
proc freq; tables HUQ030*routinecare3/list;
run;

***Sex***;
data workdata1; set workdata1;
if RIAGENDR=1 then sex2=0;
if RIAGENDR=2 then sex2=1;

if sex2=0 then sex2_1=0;
if sex2=1 then sex2_1=1;
*check to see if recoding worked correctly* *proc freq; *tables RIAGENDR*sex2/list;
run;

***CREATE A DOMAIN FOR COMPLEX SURVEY ANALYSIS CALLED 'INCLUDE'. Do not include people younger than 6, older than 19, and with a subsample A weight of zero.
Those with zero-value weights do not have laboratory tests according to NHANES, and their data can not be imputed with an output***;
data workdata1; set workdata1; 
if WTSA2YR>0 and ridageyr >=6 and ridageyr <=19 
then include=1; else include=0;
run;

proc means data = workdata1 n nmiss;
  *var _numeric_;
  var include;
RUN ;

