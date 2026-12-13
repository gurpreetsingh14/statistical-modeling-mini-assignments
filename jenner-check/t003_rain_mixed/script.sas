/* Mock input standing in for the PROC IMPORT of weatherAUS_clean.csv:
   the first 19 days of each of the five stations, with the columns the models use. */
data GSDATA.raindata;
	infile datalines dsd dlm='|' truncover;
	length Location $ 16 WindDir3pm $ 3 RainTomorrow $ 3;
	input Location day MinTemp MaxTemp Rainfall Evaporation Sunshine WindDir3pm Humidity3pm RainTomorrow;
	datalines;
SydneyAirport|1|18.6|26.5|0|11|12.3|ENE|48|No
SydneyAirport|2|18.1|25.3|0|6.8|3.3|SE|57|No
SydneyAirport|3|19.9|24.3|0|8|0|SSE|75|Yes
SydneyAirport|4|20.2|25.4|3.6|6.4|0.7|NE|94|Yes
SydneyAirport|5|17.6|21|51.2|0|0|SE|91|Yes
SydneyAirport|6|17.2|19.2|35.6|8|0|SSE|93|Yes
SydneyAirport|7|16.9|22.3|36.4|2|7.6|SSW|78|No
SydneyAirport|9|18.7|26|0|7|8.6|ENE|49|No
SydneyAirport|10|19.1|28.8|0|8|12.2|NE|49|No
SydneyAirport|11|21.1|34.6|0|9|12.1|NE|44|No
SydneyAirport|12|23.7|33.6|0|10.6|4.4|S|84|No
SydneyAirport|13|21.1|31.1|0|6|11|ENE|58|No
SydneyAirport|15|14.3|20.4|27.4|12.2|2.7|SSE|74|Yes
SydneyAirport|16|14.4|22.9|7|6|7.2|SSE|49|No
SydneyAirport|17|16.3|25.1|0.4|5.6|11.8|SE|48|No
SydneyAirport|18|17.2|27.6|0|7|13.5|ENE|50|No
SydneyAirport|19|19.1|33.3|0|8|13|NE|39|No
MelbourneAirport|1|20.2|28.7|0|15|2.8|SSE|37|No
MelbourneAirport|2|15.7|27.5|0|8|9|S|56|No
MelbourneAirport|3|16.2|28.2|0|8.2|7.8|SSE|41|No
MelbourneAirport|4|14.3|24.5|0|6.4|1.5|ENE|61|No
MelbourneAirport|5|14.1|25.6|0.2|4.2|6.6|E|46|No
MelbourneAirport|6|15.5|25.3|0|5.4|6.1|S|56|No
MelbourneAirport|7|14.6|23.4|0|6.2|11|S|50|No
MelbourneAirport|8|13.4|22.8|0|7.4|8.6|S|51|No
MelbourneAirport|9|16.1|24.1|0|6.8|8.1|SSE|54|No
MelbourneAirport|10|15.7|32.1|0|6|10.7|SSE|26|No
MelbourneAirport|11|16.7|38.3|0|11.6|6.7|NW|13|No
MelbourneAirport|12|15.1|30.3|0.4|7.8|12.2|SSE|46|No
MelbourneAirport|13|15.3|43.6|0|7.6|10.3|NW|12|No
MelbourneAirport|14|16.5|18|0.8|17.6|1.1|SSW|79|Yes
MelbourneAirport|15|11.4|19.7|1.4|4.2|5.6|S|49|No
MelbourneAirport|16|8.7|25|0.6|5.4|13.3|SSE|34|No
MelbourneAirport|17|12.4|32.8|0|8.6|11.5|NE|20|No
MelbourneAirport|18|20.6|36.5|0|13.6|12.7|NNE|12|No
MelbourneAirport|19|13.3|33.5|0|13.8|7.6|S|30|Yes
Mildura|1|24.7|35.7|0|11.4|1.1|W|21|No
Mildura|2|18.7|33.8|0|11.4|6|S|29|No
Mildura|3|19.7|34.1|0|9.2|8.1|SE|25|Yes
Mildura|4|17.5|28.1|24.8|10|2.8|SSW|50|Yes
Mildura|5|16.4|31.6|6.2|5.8|11|SW|29|No
Mildura|6|17|33.5|0|8|13|S|25|No
Mildura|10|17.5|40.4|0|8.4|12.3|W|8|No
Mildura|11|21.7|41.1|0|12.6|7.7|NW|9|No
Mildura|12|21.5|41.1|0|12.2|12|ESE|16|No
Mildura|13|24.8|44.5|0|12.2|8.7|W|9|No
Mildura|14|17.9|23.1|0|16|3|SSW|36|No
Mildura|15|10.7|27.8|0.2|5.2|11.6|SSE|19|No
Mildura|16|12.5|32.2|0|12.4|10.6|SE|19|No
Mildura|17|17.9|35.7|0|8|13.1|S|14|No
Mildura|18|21.3|39|0|8.4|12.4|N|13|No
Mildura|19|19.7|41.1|0|11.8|11.3|NNW|11|No
Watsonia|1|19.5|28.1|0|15|2.8|SW|49|No
Watsonia|2|16.7|28.8|0|8|9|SSE|42|No
Watsonia|3|16.8|28.2|0|8.2|7.8|SE|41|No
Watsonia|5|17|25.7|0.6|4.2|6.6|NE|58|No
Watsonia|6|15.9|28.4|0.8|5.4|6.1|SW|54|No
Watsonia|7|14.5|23.7|0|6.2|11|SW|52|No
Watsonia|10|14.3|35.3|0|6|10.7|SSE|20|No
Watsonia|11|16.3|37.7|0|11.6|6.7|WNW|15|Yes
Watsonia|12|15.7|29.5|2.2|7.8|12.2|SW|47|No
Watsonia|13|15.3|43.8|0|7.6|10.3|WNW|17|Yes
Watsonia|14|15|17.6|4|17.6|1.1|SW|66|No
Watsonia|15|12.1|20.8|1|4.2|5.6|SW|42|No
Watsonia|16|8.8|25|0|5.4|13.3|WSW|41|No
Watsonia|17|12.8|32.7|0|8.6|11.5|NNW|22|No
Watsonia|18|16.4|35.8|0|13.6|12.7|NNW|15|No
Watsonia|19|15.3|35.6|0|13.8|7.6|SW|27|No
Brisbane|1|19.1|30.8|0|10.4|11.5|E|46|No
Brisbane|2|18.5|30.1|0|8.8|11.9|ENE|43|No
Brisbane|3|21|28|0|8.8|0.9|E|55|Yes
Brisbane|4|18.5|26.8|8.8|4|0.5|ENE|69|Yes
Brisbane|7|21.6|30|0|8|13|ENE|53|No
Brisbane|9|19.4|30.3|0|9.6|12.6|ENE|54|No
Brisbane|10|20.6|30.7|0|7.8|10.4|E|57|No
Brisbane|12|22.3|31.4|0|8|12.7|NE|53|No
Brisbane|13|21.8|30.9|0|6.8|11.3|ENE|50|No
Brisbane|14|20.3|31.1|0|7.8|12.7|NE|53|No
Brisbane|15|21.9|31.9|0|9.2|10.8|E|58|No
Brisbane|16|18.7|26.4|1|8.8|0|ESE|53|No
Brisbane|17|18|28.3|0|6.2|10.1|SE|45|No
Brisbane|18|19.7|28.6|0|9|12.4|E|45|No
Brisbane|19|18.4|29.9|0|9.2|12.7|NE|49|No
;
run;

*For raindata;
data GSDATA.raindata;
	set GSDATA.raindata;
	if RainTomorrow = "Yes"
		then RainTomorrow = 1; 
	else RainTomorrow = 0; 
run; 

*Q3 a)[only used by us to get the SAS output presented in the homework] ;
proc mixed data=GSDATA.raindata method=reml covtest;
	class WindDir3pm Location; 
	model Rainfall =  MaxTemp Humidity3pm WindDir3pm  /solution cl; 
	repeated / subject=Location type=cs r=1 rcorr=1;  
run;  

* 3.b) Fitting Basic Linear Regression;
proc mixed data=GSDATA.raindata method=reml ;
	class WindDir3pm; 
	model Rainfall = MinTemp MaxTemp Evaporation Humidity3pm Sunshine WindDir3pm/solution cl; 
run;  

* 3.d) Structuring our days;
data temp;
	set GSDATA.raindata; 
	tcat=day; 
run; 

* Regression with an AR(1) correlation structure on the errors;
proc mixed data=temp method=reml covtest; 
	class WindDir3pm tcat Location; 
	model Rainfall = MinTemp MaxTemp Humidity3pm WindDir3pm day /solution cl; 
	repeated tcat / subject=Location type=ar(1) r=1 rcorr=1;  
run;  

* 3.e) Regression with an CS correlation structure on the errors;
proc mixed data=temp method=reml covtest; 
	class WindDir3pm tcat Location; 
	model Rainfall = MinTemp MaxTemp Humidity3pm WindDir3pm day /solution cl; 
	repeated tcat / subject=Location type=cs r=1 rcorr=1; 
run; 
