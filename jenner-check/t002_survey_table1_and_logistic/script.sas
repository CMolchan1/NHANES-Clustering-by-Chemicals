***Mock rows with the layout of FinalDataNoAsthma (one row per child, cluster 1-3 from the k-means step, NHANES design variables)***;
data FinalDataNoAsthma;
  input SEQN include cluster svi sex2 ridageyr bmi4 generalhealth5 routinecare3 race6 sdmvstra sdmvpsu WTSA2YR;
  datalines;
1 1 1 0.473 0 14 0 2 1 0 131 1 53577.5
2 1 1 0.508 0 18 0 3 1 5 130 1 58534.8
3 1 3 0.508 0 17 . 2 0 3 131 2 12542.4
4 1 1 0.428 0 16 1 0 0 6 130 2 40390.2
5 1 1 0.22 0 12 1 1 0 1 132 1 43847.8
6 1 2 0.722 0 11 . 3 1 6 133 2 5994.5
7 1 1 0.919 0 7 0 2 1 0 132 2 54824.4
8 1 2 0.676 1 12 0 3 1 0 131 2 20348.4
9 1 2 0.634 1 7 . 1 0 2 131 2 52452.6
10 1 3 0.915 0 6 . 1 0 1 133 1 19404.2
11 0 3 0.759 1 13 . 1 1 2 131 1 49202.3
12 1 3 0.978 1 9 1 0 1 6 132 1 32225.1
13 1 1 0.832 0 12 1 0 0 0 133 2 8889.8
14 1 1 0.381 1 15 0 2 0 3 132 2 15194.4
15 1 2 0.973 1 9 0 2 0 2 132 2 15062.7
16 1 2 0.201 0 7 1 0 0 3 132 2 37274.0
17 1 3 0.586 0 16 . 3 1 6 133 1 59160.1
18 1 3 0.825 1 17 . 1 0 6 131 2 37123.4
19 1 1 0.96 1 19 1 0 0 6 131 1 34229.4
20 1 2 0.748 0 16 . 0 1 2 131 2 49507.0
21 1 1 0.65 1 13 1 0 1 6 132 1 20802.6
22 1 1 0.652 1 15 . 1 0 3 130 1 8336.4
23 1 3 0.709 1 13 1 3 0 5 132 1 15958.8
24 1 2 . 1 10 1 1 0 0 130 2 36981.0
25 0 1 0.632 1 7 . 2 0 3 131 2 54373.8
26 1 1 0.682 1 10 . 1 1 2 133 2 25685.8
27 1 2 0.12 0 17 0 2 1 2 130 2 8573.8
28 1 2 0.854 1 7 0 2 0 1 133 1 58407.1
29 1 2 0.428 0 18 . 3 0 6 133 2 9431.7
30 1 1 0.286 0 14 0 1 1 3 133 2 23901.5
31 1 3 0.656 1 13 . 3 0 1 132 2 40376.3
32 1 2 0.453 1 18 1 3 0 5 130 1 15582.4
33 1 1 0.368 0 6 . 3 1 3 130 1 46021.2
34 1 1 0.574 1 8 . 1 0 2 131 2 54323.5
35 1 2 0.849 0 8 0 3 1 5 133 2 31940.3
36 0 3 0.972 0 18 0 1 0 1 130 2 33730.1
37 1 1 . 0 9 . 0 1 1 130 2 39456.0
38 1 2 0.583 1 10 0 0 0 5 133 1 21583.7
39 0 3 0.242 0 14 0 0 1 6 133 2 40730.7
40 1 3 0.081 0 16 1 2 0 3 130 1 6875.4
41 1 2 0.797 0 9 1 1 1 1 132 2 17694.5
42 1 2 0.624 0 9 1 3 0 5 131 2 13051.1
43 1 3 0.052 0 8 1 3 1 6 133 1 11226.3
44 1 1 0.525 1 6 1 3 1 2 130 1 29333.9
45 1 1 0.956 0 14 0 3 1 2 130 1 50210.4
46 1 2 0.542 1 9 1 2 1 0 133 1 39741.4
47 1 1 0.803 0 10 0 0 1 2 131 2 19977.3
48 1 3 0.276 0 17 . 0 0 1 130 2 10899.4
49 1 2 0.133 1 8 0 2 0 5 133 2 17987.8
50 1 3 . 0 12 0 1 1 0 132 2 40725.0
51 1 2 0.988 1 15 0 1 0 3 133 2 32416.1
52 1 2 0.891 0 17 . 0 1 2 133 1 20366.8
53 1 2 0.247 0 9 0 2 0 2 132 2 8564.2
54 1 1 0.101 1 6 0 0 1 1 132 1 51230.6
55 1 1 0.19 0 7 1 1 1 5 132 1 19297.2
56 1 3 0.218 1 11 0 0 0 2 130 1 7103.0
57 1 2 0.185 1 7 0 0 1 5 131 1 31592.9
58 1 3 0.639 0 16 0 3 1 3 133 1 59353.1
59 0 2 0.884 1 12 0 2 0 3 132 2 45041.7
60 1 1 0.82 1 15 1 3 0 1 131 1 5815.9
;
run;

***Re-Code Cluster Data for a Binary Outcome***;
data FinalDataNoAsthma; set FinalDataNoAsthma;
if cluster=1 then cluster3=0;
if cluster=2 then cluster3=1;
if cluster=3 then cluster3=1;
run;
proc freq; tables cluster3*cluster; run;

proc surveymeans data=FinalDataNoAsthma;
strata sdmvstra;
cluster sdmvpsu;
weight WTSA2YR;
domain include;
domain cluster;
var RIDAGEYR;
run;

proc surveymeans data=FinalDataNoAsthma;
strata sdmvstra;
cluster sdmvpsu;
weight WTSA2YR;
domain include;
domain cluster;
var svi;
run;

*Overall group difference testing;
proc surveyreg data=FinalDataNoAsthma;
strata sdmvstra;
cluster sdmvpsu;
weight WTSA2YR;
domain include;
class cluster;
model ridageyr=cluster/ANOVA;
run;

proc surveyreg data=FinalDataNoAsthma;
strata sdmvstra;
cluster sdmvpsu;
weight WTSA2YR;
domain include;
class cluster;
model svi=cluster/ANOVA;
run;

proc surveyfreq data=FinalDataNoAsthma;
strata sdmvstra;
cluster sdmvpsu;
weight WTSA2YR;
  table include*sex2*cluster /cl chisq;
  run;

  proc surveylogistic data=FinalDataNoAsthma;
	class cluster3 (param=ref ref='0');
	strata sdmvstra;
	cluster sdmvpsu;
	weight WTSA2YR;
	domain include;
	model cluster3(event='0')= svi / link=glogit DF=INFINITY CLPARM VADJUST=none COVB CORRB RSQUARE STB;
	run;

***Run the full model, contolling for Age and Sex, which are not factors in the SVI***;
proc surveylogistic data=FinalDataNoAsthma;
	strata sdmvstra;
	cluster sdmvpsu;
	weight WTSA2YR;
	domain include;
	model cluster3(event='0')= svi sex2 ridageyr bmi4/ DF=INFINITY CLPARM VADJUST=none COVB CORRB RSQUARE STB;
	run;
