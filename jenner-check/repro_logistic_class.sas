/* 100 simulated rows with the variable names used in SVM.sas.
   race and marital are coded categories, not quantities. */
data train;
  do i = 1 to 100;
    race    = 1 + mod(i, 4);
    marital = 1 + mod(floor(i / 4), 3);
    sex     = 1 + mod(floor(i / 3), 2);
    if race in (1, 3) then alldiab_bin = (mod(i * 7 + floor(i / 5), 10) < 7);
    else alldiab_bin = (mod(i * 7 + floor(i / 5), 10) < 2);
    output;
  end;
run;

title 'As written in SVM.sas: race and marital without CLASS';
proc logistic data=train desc;
  model alldiab_bin = sex race marital;
run;

title 'With race and marital in CLASS';
proc logistic data=train desc;
  class race marital sex / param=ref;
  model alldiab_bin = sex race marital;
run;
