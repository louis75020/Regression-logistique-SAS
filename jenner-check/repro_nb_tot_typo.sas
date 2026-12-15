/* Simulated rows, same variable names as Projet.sas. 90 rows, nb_tot from 1 to 12. */
data base_score;
  call streaminit(2018);
  do i = 1 to 90;
    nb_tot = 1 + mod(i*7, 12);
    p = 0.15 + 0.04*min(nb_tot,6);
    retour = (rand('uniform') < p);
    output;
  end;
  drop i p;
run;

/* As written at line 408: mbtot is not a variable in the data */
data as_written;
  set base_score;
  nb_tot_1_2      = (nb_tot<=2);
  nb_tot_3_5      = (3<=mbtot<=5);
  nb_tot_6_9      = (6<=nb_tot<=9);
  nb_tot_10ormore = (nb_tot>=10);
run;

/* With nb_tot */
data fixed;
  set base_score;
  nb_tot_1_2      = (nb_tot<=2);
  nb_tot_3_5      = (3<=nb_tot<=5);
  nb_tot_6_9      = (6<=nb_tot<=9);
  nb_tot_10ormore = (nb_tot>=10);
run;

title "As written: nb_tot_3_5 by nb_tot";
proc freq data=as_written; tables nb_tot_3_5*nb_tot / norow nocol nopercent; run;
title "With nb_tot: nb_tot_3_5 by nb_tot";
proc freq data=fixed; tables nb_tot_3_5*nb_tot / norow nocol nopercent; run;

title "As written";
proc logistic data=as_written;
  model retour (event=last) = nb_tot_1_2 nb_tot_3_5 nb_tot_6_9;
run;
title "With nb_tot";
proc logistic data=fixed;
  model retour (event=last) = nb_tot_1_2 nb_tot_3_5 nb_tot_6_9;
run;
