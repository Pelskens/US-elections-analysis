/* Sample rows standing in for US_County_Level_Presidential_Results_12-16_.csv */
data presidential_election;
	infile datalines;
	input FIPS county_name :$20. per_gop_2016 AGE775214 RHI125214 EDU685213
		LFE305213 PVY020213 POP060210 INC110213;
datalines;
1001 County01 0.2273 15.5 48.7 32.1 25.7 7.6 294.8 33480
1003 County02 0.3344 11.9 44.1 11.4 31.5 15.3 393.1 43394
1005 County03 0.4248 10.7 95.0 29.4 34.5 14.7 566.6 81508
1007 County04 0.2645 19.6 57.9 38.2 26.6 10.0 110.4 52344
1009 County05 0.3004 16.4 43.6 10.2 28.6 10.5 495.2 48849
1011 County06 0.3459 17.9 86.1 33.9 26.5 11.4 273.3 82508
1013 County07 0.1842 21.4 56.7 44.3 23.4 8.6 657.9 39119
1015 County08 0.3753 20.4 84.3 29.2 21.3 25.3 603.1 65662
1017 County09 0.2195 20.0 66.5 39.1 24.5 26.8 524.0 33640
1019 County10 0.3989 10.3 87.7 18.5 28.4 14.5 893.8 57702
1021 County11 0.3559 13.7 46.8 10.2 17.6 22.9 155.4 53457
1023 County12 0.2425 14.2 71.9 40.7 32.3 24.0 407.0 54918
1025 County13 0.2741 13.5 91.3 43.4 18.5 9.3 326.1 44000
1027 County14 0.2550 24.3 40.2 23.5 26.3 14.1 240.2 71430
1029 County15 0.3592 21.7 75.8 33.0 33.0 7.2 466.4 82471
1031 County16 0.1865 13.1 46.0 31.5 16.3 7.4 362.1 39738
1033 County17 0.4087 15.5 43.0 8.0 17.0 9.3 309.3 31530
1035 County18 0.2734 22.7 54.6 20.9 17.5 14.0 138.0 89586
1037 County19 0.4485 14.0 68.1 11.2 21.9 8.2 422.1 79731
1039 County20 0.4343 17.9 70.6 13.4 15.5 17.9 856.1 88710
1041 County21 0.4526 21.6 80.4 17.7 18.3 14.1 777.7 61956
1043 County22 0.2505 22.3 87.1 44.4 31.1 24.8 204.6 74392
1045 County23 0.3490 14.2 70.0 21.2 15.6 6.6 207.9 45550
1047 County24 0.2024 13.3 94.3 44.6 22.3 27.0 405.3 43611
1049 County25 0.2386 17.2 51.9 31.1 31.8 25.8 181.1 69179
1051 County26 0.3456 12.7 92.8 36.9 24.6 22.5 596.2 77348
1053 County27 0.3226 24.2 86.4 44.0 23.0 14.7 302.6 73488
1055 County28 0.4019 24.7 92.5 37.8 31.5 9.2 140.3 69436
1057 County29 0.4995 19.7 71.8 12.8 34.4 6.3 318.6 61595
1059 County30 0.4679 13.6 87.9 15.8 20.9 11.5 785.2 65186
1061 County31 0.4342 16.9 64.3 12.8 22.1 26.0 237.1 65001
1063 County32 0.3045 16.6 69.1 27.7 15.4 17.5 826.4 40986
1065 County33 0.4213 18.3 86.4 14.4 29.5 16.4 8.5 49559
1067 County34 0.2377 21.6 46.2 28.7 20.5 11.5 706.9 60463
1069 County35 0.2928 17.6 84.1 41.8 27.3 15.8 507.7 60730
1071 County36 0.1805 24.1 67.7 42.8 32.5 21.4 482.3 45576
1073 County37 0.3820 16.6 94.7 39.1 17.4 9.0 505.8 34353
1075 County38 0.3501 19.9 85.5 41.2 29.3 9.4 604.2 38579
1077 County39 0.5120 17.3 96.1 16.1 23.0 27.0 795.1 89392
1079 County40 0.3651 20.8 69.9 20.5 21.4 10.3 391.2 31169
1081 County41 0.5280 17.7 65.5 8.7 27.5 13.3 500.9 33857
1083 County42 0.3088 14.1 46.1 17.8 30.6 6.9 874.7 37773
1085 County43 0.3675 23.8 92.9 38.3 18.0 11.7 382.9 64236
1087 County44 0.3952 19.5 79.9 23.7 33.8 7.6 56.5 78098
1089 County45 0.5437 15.1 89.7 10.5 24.1 25.0 79.9 63184
1091 County46 0.4011 10.8 70.6 16.8 18.2 8.4 120.7 42106
1093 County47 0.2833 12.7 57.7 36.1 25.0 12.4 284.2 50820
1095 County48 0.3988 24.0 82.5 28.4 24.5 10.2 18.7 36377
1097 County49 0.3614 17.6 65.1 26.3 22.9 24.4 737.9 71265
1099 County50 0.3574 10.8 81.0 31.5 22.0 14.9 749.9 37789
1101 County51 0.4433 22.6 83.0 17.5 16.7 9.6 68.3 82232
1103 County52 0.2781 13.9 57.0 25.0 23.9 9.5 221.8 87707
1105 County53 0.3520 15.3 71.7 17.0 21.2 27.2 875.5 30064
1107 County54 0.3258 11.3 51.7 26.7 20.3 6.1 455.0 53971
1109 County55 0.2395 17.9 41.3 19.3 26.7 11.1 42.3 75032
1111 County56 0.2722 20.9 62.6 20.1 18.0 27.7 791.8 68593
1113 County57 0.2695 22.2 88.4 41.0 29.7 19.8 44.2 38358
1115 County58 0.3281 20.2 86.7 38.6 32.9 18.8 752.3 71600
1117 County59 0.2700 22.5 41.8 12.9 17.1 13.9 210.8 63512
1119 County60 0.3890 17.5 68.4 8.1 30.0 23.5 614.2 62112
;
run;

/* Selection, renaming, labeling of variables */
/* 29 observations from Alaska removed */
/* In this state residential votes are counted by buroughs, not by county  */
data election;
	set presidential_election;
	where county_name NE "Alaska";
	LogPop = log(POP060210);
	Income = INC110213/1000;
	keep FIPS
		per_gop_2016 
		county_name
		AGE775214 
		RHI125214 
		EDU685213 
		LFE305213 
		PVY020213 
		POP060210 
		LogPop 
		Income; 
	rename per_gop_2016 = GOP 
		county_name = County 
		AGE775214 = Plus65 
		RHI125214 = White 
		EDU685213 = Bachelor 
		LFE305213 = Travel 
		PVY020213 = Poverty 
		POP060210 = PopDensity;
	label per_gop_2016 = GOP votes (percent) 
		Income = Median household income  (1000$)
		AGE775214 = Persons 65 years and over (percent) 
		RHI125214 = White alone (percent) 
		EDU685213 = Bachelors degree or higher (percent) 
		LFE305213 = Mean travel time to work (minutes) 
		PVY020213 = Persons below poverty level (percent) 
		POP060210 = Population per square mile 
		LogPop = Log-population per square mile;
run; 
/* Define key variables using macro's */
%let independent_vars = Income Plus65 White Bachelor Travel Poverty LogPop;
%let ID = FIPS;
/* Randomly assign observations to TRAINING or VALIDATION sample set */
proc surveyselect data=election rate=.5 seed=12345 
	outall out=election_selected noprint;
data election_training (drop=Selected);
	set election_selected;
	where Selected=1;
data election_validation (drop=Selected);
	set election_selected;
	where Selected=0;
run;
data election_validation;
	set election_validation;
	wortelGOP=sqrt(GOP);
	logGOP=log(GOP);
	GOP_inv=1/GOP;
run;

proc stdize data=election_validation method=mean out=centelectionval;
	var White Bachelor LogPop Poverty Travel;
run;

data centelectionval2;
	set centelectionval;
	IntWhitePoverty=White*Poverty;
	IntWhiteTravel=White*Travel;
	IntLogPopTravel=LogPop*Travel;
	IntPovertyTravel=Poverty*Travel;
	IntWhiteLogPop=White*LogPop;
	IntLogPopPoverty=LogPop*Poverty;
	IntWhiteBach=White*Bachelor;
	IntBachPoverty=Bachelor*Poverty;
run;

proc reg data=centelectionval2;
	model GOP=White Bachelor LogPop Poverty Travel / VIF AIC Cp PRESS r;
	id FIPS;
run;

/* PREDICTIVE CAPABILITY of the model with MSPR */
/* PRess = 16.34 and SSE = 16.18 */
/* This means the model is validated */
/* MSE (0.01) is a good indicator of the predictive capability of the model */

data pred_data;
	set centelectionval2;
	GOPpred=0.64181+White*(0.00405)+Bachelor*(-0.00833)+LogPop*(-0.02137)+Poverty*(-0.00172)+Travel*(0.00144);
data preddiff;
	set pred_data end=last;
	pred_diff=((GOP-GOPpred)**2)/1566;
proc summary data=preddiff;
	var pred_diff;
	output out=totals sum=;
run;
