/* Mock input standing in for the PROC IMPORT of studentsdata.csv plus the
   pre-processing steps: a 100-row sample of the CSV, with the columns already
   named raceEthnicity, prepCourse, ..., and totalScore and passed derived. */
data GSDATA.studentsdata;
	infile datalines dsd dlm='|' truncover;
	length gender $ 6 raceEthnicity $ 8 prntEduLvl $ 20 lunch $ 14 prepCourse $ 10;
	input gender raceEthnicity prntEduLvl lunch prepCourse mathScore readingScore writingScore;
	totalScore = round(((mathScore + writingScore + readingScore)/3),1);
	passed = (mathScore > 60);
	datalines;
female|group_B|bachelors_degree|standard|none|72|72|74
male|group_C|associates_degree|standard|none|58|54|52
female|group_C|associates_degree|free_reduced|none|54|58|61
female|group_D|masters_degree|standard|none|62|70|75
male|group_B|associates_degree|free_reduced|none|57|56|57
male|group_B|associates_degree|standard|none|65|54|57
male|group_D|high_school|standard|none|88|78|75
female|group_C|associates_degree|standard|none|69|80|71
female|group_B|associates_degree|standard|none|47|49|50
female|group_C|bachelors_degree|standard|none|65|72|74
female|group_D|bachelors_degree|standard|none|65|67|62
male|group_E|associates_degree|standard|completed|66|63|64
male|group_C|high_school|standard|none|84|77|74
male|group_D|high_school|free_reduced|none|63|57|56
male|group_C|bachelors_degree|standard|none|58|55|48
male|group_E|associates_degree|free_reduced|completed|100|100|93
male|group_D|associates_degree|free_reduced|none|66|62|64
female|group_C|bachelors_degree|standard|completed|96|100|100
female|group_C|bachelors_degree|free_reduced|completed|43|51|54
male|group_C|masters_degree|free_reduced|completed|62|68|75
female|group_C|bachelors_degree|standard|none|77|88|87
female|group_B|bachelors_degree|free_reduced|none|78|79|76
male|group_E|high_school|standard|completed|81|80|76
female|group_C|high_school|free_reduced|none|34|42|39
female|group_E|masters_degree|free_reduced|none|45|56|54
male|group_D|associates_degree|standard|none|80|75|77
female|group_D|high_school|standard|none|56|52|55
male|group_C|high_school|standard|none|68|60|53
female|group_C|masters_degree|free_reduced|completed|65|81|81
female|group_D|associates_degree|standard|completed|88|92|95
male|group_B|bachelors_degree|free_reduced|none|73|56|57
male|group_E|associates_degree|standard|completed|97|82|88
male|group_B|associates_degree|free_reduced|none|67|62|60
male|group_B|associates_degree|standard|none|80|76|64
male|group_B|bachelors_degree|standard|none|66|60|57
female|group_D|masters_degree|standard|completed|77|82|91
female|group_E|high_school|standard|none|75|86|79
male|group_E|associates_degree|standard|completed|62|56|53
female|group_C|high_school|standard|none|61|73|63
male|group_D|high_school|free_reduced|none|75|74|66
female|group_B|high_school|standard|none|58|62|59
female|group_D|masters_degree|free_reduced|completed|85|95|100
female|group_C|associates_degree|free_reduced|none|57|78|67
female|group_C|associates_degree|standard|none|85|89|95
female|group_D|high_school|free_reduced|completed|52|57|56
male|group_E|high_school|standard|none|84|73|69
female|group_D|high_school|standard|completed|57|58|64
male|group_C|high_school|standard|none|61|56|55
female|group_B|associates_degree|standard|none|73|83|76
female|group_C|associates_degree|free_reduced|none|53|61|62
male|group_B|high_school|standard|completed|72|65|68
female|group_C|associates_degree|standard|completed|68|86|84
female|group_D|masters_degree|standard|none|55|64|70
male|group_C|high_school|standard|none|70|74|71
male|group_D|high_school|standard|completed|68|64|66
male|group_B|bachelors_degree|free_reduced|none|55|59|54
female|group_C|associates_degree|standard|none|91|86|84
female|group_D|bachelors_degree|free_reduced|none|29|41|47
male|group_B|high_school|standard|completed|73|69|68
male|group_C|high_school|standard|completed|75|69|68
male|group_C|high_school|standard|completed|72|67|64
male|group_E|associates_degree|standard|none|53|45|40
male|group_B|bachelors_degree|free_reduced|none|48|51|46
male|group_D|bachelors_degree|free_reduced|none|68|68|67
female|group_D|bachelors_degree|free_reduced|none|63|73|78
female|group_E|high_school|standard|none|74|76|73
female|group_D|masters_degree|standard|none|54|60|63
female|group_C|masters_degree|free_reduced|none|40|58|54
female|group_E|bachelors_degree|standard|none|37|45|38
male|group_B|bachelors_degree|free_reduced|none|62|63|56
male|group_B|high_school|standard|none|79|60|65
male|group_D|high_school|standard|none|41|52|51
female|group_D|associates_degree|standard|none|59|70|65
male|group_D|associates_degree|standard|none|90|87|85
female|group_C|high_school|free_reduced|none|66|76|68
female|group_D|high_school|standard|none|67|72|74
female|group_C|associates_degree|standard|none|49|53|53
female|group_D|associates_degree|standard|completed|57|78|79
female|group_D|associates_degree|free_reduced|completed|42|61|58
female|group_C|high_school|standard|none|76|76|74
female|group_B|associates_degree|free_reduced|completed|68|77|80
male|group_D|bachelors_degree|standard|none|80|73|72
female|group_C|bachelors_degree|free_reduced|none|50|60|59
female|group_C|high_school|free_reduced|none|53|72|64
male|group_B|high_school|standard|none|52|48|49
female|group_D|associates_degree|free_reduced|none|46|56|57
male|group_C|associates_degree|free_reduced|none|68|65|61
female|group_E|associates_degree|free_reduced|completed|57|68|73
female|group_E|high_school|free_reduced|none|41|45|40
male|group_D|bachelors_degree|free_reduced|completed|61|70|76
female|group_C|associates_degree|free_reduced|completed|56|68|70
male|group_B|associates_degree|free_reduced|completed|58|57|53
male|group_C|masters_degree|standard|completed|91|85|85
female|group_B|bachelors_degree|standard|none|97|97|96
female|group_E|masters_degree|free_reduced|none|81|86|87
male|group_E|associates_degree|free_reduced|completed|78|74|72
female|group_C|bachelors_degree|free_reduced|none|43|62|61
male|group_D|bachelors_degree|free_reduced|none|55|46|44
male|group_D|high_school|free_reduced|none|44|51|48
male|group_D|masters_degree|standard|none|85|84|89
;
run;

*Q2;
*2.a) logistic regression with prepCourse;
proc glimmix data=GSDATA.studentsdata ;
	class prepCourse;
	model passed(ref="0")= prepCourse/ dist=binary link=logit solution ;
run;

* 2.b) logistic regression;
proc glimmix data=GSDATA.studentsdata ;
	class gender raceEthnicity prntEduLvl lunch prepCourse;
	model passed(ref="0")= gender raceEthnicity prntEduLvl lunch prepCourse / dist=binary link=logit solution;
run;

*2.c) same odds for all race/Ethnicity groups;
proc glimmix data=GSDATA.studentsdata ;
	class raceEthnicity;
	model passed = raceEthnicity /dist = binary link=logit solution;
run;

* 2.d) add interactions between prntEduLvl and prepCourse;
proc glimmix data=GSDATA.studentsdata ;
	class gender raceEthnicity prntEduLvl lunch prepCourse;
	model passed(ref="0")= gender raceEthnicity prntEduLvl lunch prepCourse prepCourse*prntEduLvl / dist=binary link=logit solution ;
run;
