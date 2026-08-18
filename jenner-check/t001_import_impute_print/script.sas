/* Mock vehicle data shaped like sashelp.cars but with this repo's column
   names (Vehicle_Type, Drive_Wheels, MPG___City, MPG___Hwy, Width, ...).
   Substitutes for the original PROC IMPORT of a local xlsx file the
   repo's script expects at /folders/myfolders/xlsx datasets/Vehicle Data.xlsx.
   A few numeric cells are left missing (.) to exercise the imputation logic. */
data vehicle_data;
  length Vehicle_Type $10 Drive_Wheels $5;
  input Vehicle_Type $ Drive_Wheels $ MSRP Engine_Size Number_of_Cylinders
        Horsepower MPG___City MPG___Hwy Weight Wheelbase Length Width;
  datalines;
Sedan Rear 24620 2.6 6 227 21 26 3545 102 178 70.82
Sedan Front 23010 2.9 6 231 21 33 3275 109 193 68.98
Sedan Front 32010 2.8 6 223 22 27 2735 102 174 69.73
Sedan Front 20645 2.5 6 196 . 31 3470 104 174 69.57
Sedan Front 26255 2.9 6 200 20 30 3195 111 190 71.11
Sports_Car All 48970 3.6 8 334 16 23 3410 100 175 71.43
SUV Front 41670 4.2 8 309 12 22 5260 111 175 75.38
Sedan Rear 29500 2.9 6 169 18 27 3585 101 186 69.16
Sedan Front 23890 2.5 6 165 19 28 2770 105 183 70.17
Sports_Car Rear 49000 3.6 8 318 15 . 3835 102 184 69.49
Sedan All 25525 2.8 6 164 25 33 3505 103 195 69.56
Sedan Front 31135 3.2 8 168 24 32 3235 110 198 70.42
Sedan Front 27135 2.5 6 160 25 33 3780 103 180 68.98
SUV All 32550 4.5 8 201 17 23 3930 110 196 73.3
Sedan Front 21375 2.6 6 232 23 29 . 100 181 70.85
Wagon Front 25180 3.0 6 173 23 27 3210 100 177 69.63
Sports_Car Rear 43880 3.9 8 326 19 21 3615 101 167 70.06
SUV All 43665 4.2 8 264 13 17 5245 . 178 74.47
Minivan Front 20670 2.6 6 161 19 32 3570 108 185 76.93
Pickup Front 26275 2.9 6 165 19 31 3300 103 189 72.82
Wagon Front 28295 2.7 6 218 19 29 2830 107 185 70.42
Sports_Car Rear 38995 3.7 8 348 15 23 3675 96 . 71.49
Sedan Front 29520 2.9 6 229 18 28 3685 105 197 69.92
Sedan Front 22130 2.7 6 233 25 27 2950 104 175 69.37
Minivan Front 23910 2.5 6 225 18 29 2875 109 182 .
Sedan Rear 25550 2.9 6 198 24 33 3610 107 194 69.91
Pickup Front 31155 2.7 6 202 24 32 3335 106 197 73.08
Sports_Car Rear 56875 3.4 8 356 20 25 3470 95 169 69.69
SUV All 34790 3.9 8 281 16 24 4985 106 195 75.24
;
run;

data vehicle_data;
  set vehicle_data;
  if Vehicle_Type = "Sports_Car" then Vehicle_Type = "Sports Car";
run;

**imputation of missing values;
data vehicle_data;
	set vehicle_data;

	if MPG___City=' ' and Vehicle_Type='Sedan' then MPG___City=21.76695; 
	if MPG___City=' ' and Vehicle_Type='Sports Car' then MPG___City=18.59574; 
	if MPG___City=' ' and Vehicle_Type='SUV' then MPG___City=16.20339; 
	if MPG___City=' ' and Vehicle_Type='Wagon' then MPG___City=20.96552; 
	if MPG___City=' ' and Vehicle_Type='Minivan' then MPG___City=17.9; 
	if MPG___City=' ' and Vehicle_Type='Pickup' then MPG___City=16.69565;

	if MPG___Hwy=' ' and Vehicle_Type='Sedan' then MPG___Hwy=29.36864; 
	if MPG___Hwy=' ' and Vehicle_Type='Sports Car' then MPG___Hwy=25.7234; 
	if MPG___Hwy=' ' and Vehicle_Type='SUV' then MPG___Hwy=20.62712; 
	if MPG___Hwy=' ' and Vehicle_Type='Wagon' then MPG___Hwy=27.7931; 
	if MPG___Hwy=' ' and Vehicle_Type='Pickup' then MPG___Hwy=21.17391;

	if Weight=' ' and Vehicle_Type='Sedan' then Weight=3319.687;

	if Wheelbase=' ' and Vehicle_Type='Sedan' then Wheelbase=107.177;

	if Length=' ' and Vehicle_Type='Sedan' then Length=186.1152;
	if Length=' ' and Vehicle_Type='Pickup' then Length=208.4737;

	if Width=' ' and Vehicle_Type='Sedan' then Width=70.42387;
	if Width=' ' and Vehicle_Type='Sports Car' then Width=70.87234;
	if Width=' ' and Vehicle_Type='Pickup' then Width=74.26316;

proc print data=vehicle_data;
run;
