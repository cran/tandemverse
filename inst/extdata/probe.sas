%put TANDEM_PROBE: sysvlong=&sysvlong;
%put TANDEM_PROBE: sysscpl=&sysscpl;
%put TANDEM_PROBE: encoding=&sysencoding;
proc python; submit; print("tandem") ; endsubmit; run;
%put TANDEM_PROBE: proc_python=&syserr;
proc r; submit; cat("tandem") ; endsubmit; run;
%put TANDEM_PROBE: proc_r=&syserr;
options obs=max replace nosyntaxcheck;
