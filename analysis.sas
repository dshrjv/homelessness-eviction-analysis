
/* Homelessness and Eviction Rate Analysis
   Deesha Rajiv
   December 2026
*/

/* Import dataset */
proc import datafile="path/to/projectdataset.csv"
    out=ProjectDataSet
    dbms=csv
    replace;
    getnames=yes;
    guessingrows=max;
run;

proc sort data=ProjectDataSet;
    by state;
run;

/* Descriptive statistics */
proc means data=ProjectDataSet
    n mean std median min max maxdec=4;
    by state;
    var homelessr evictionr
        pct_poverty z_med_inc z_med_rent
        pct_single_parent_households;
run;

/* Normality testing */
proc univariate data=ProjectDataSet plot normal;
    var pct_poverty z_med_inc z_med_rent
        pct_single_parent_households;
run;

/* Side-by-side boxplots */
proc boxplot data=ProjectDataSet;
    plot pct_poverty*state / boxconnect=median notches;
    plot z_med_inc*state / boxconnect=median notches;
    plot z_med_rent*state / boxconnect=median notches;
    plot pct_single_parent_households*state /
        boxconnect=median notches;
run;

/* Bartlett's and Brown-Forsythe's tests */

/* Poverty */
proc glm data=ProjectDataSet;
    class state;
    model pct_poverty = state;
    means state / hovtest=bartlett;
    means state / hovtest=bf;
run;
quit;

/* Median income */
proc glm data=ProjectDataSet;
    class state;
    model z_med_inc = state;
    means state / hovtest=bartlett;
    means state / hovtest=bf;
run;
quit;

/* Median rent */
proc glm data=ProjectDataSet;
    class state;
    model z_med_rent = state;
    means state / hovtest=bartlett;
    means state / hovtest=bf;
run;
quit;

/* Single-parent households */
proc glm data=ProjectDataSet;
    class state;
    model pct_single_parent_households = state;
    means state / hovtest=bartlett;
    means state / hovtest=bf;
run;
quit;

/* One-way ANOVA and Welch's ANOVA */
proc glm data=ProjectDataSet;
    class state;
    model pct_poverty = state;
    means state / welch;
run;
quit;

proc glm data=ProjectDataSet;
    class state;
    model z_med_inc = state;
    means state / welch;
run;
quit;

proc glm data=ProjectDataSet;
    class state;
    model z_med_rent = state;
    means state / welch;
run;
quit;

proc glm data=ProjectDataSet;
    class state;
    model pct_single_parent_households = state;
    means state / welch;
run;
quit;

/* Kruskal-Wallis test */
proc npar1way data=ProjectDataSet wilcoxon;
    class state;
    var pct_poverty z_med_inc z_med_rent
        pct_single_parent_households;
run;

/* Games-Howell multiple comparisons */
%macro comparisons(var);

proc glimmix data=ProjectDataSet;
    class state;
    model &var = state / ddfm=satterth;
    random _residual_ / group=state;
    lsmeans state / diff adjust=tukey adjdfe=row cl;
run;

%mend;

%comparisons(pct_poverty);
%comparisons(z_med_inc);
%comparisons(z_med_rent);
%comparisons(pct_single_parent_households);

/* Chi-square test */

/* Find the median for both rates */
proc means data=ProjectDataSet noprint;
    var homelessr evictionr;
    output out=RateMedians
        median=MedianHomeless MedianEviction;
run;

/* Separate rates into high and low groups */
data ContingencyData;
    if _n_=1 then set RateMedians;
    set ProjectDataSet;

    if missing(homelessr) or missing(evictionr)
        then delete;

    if homelessr >= MedianHomeless then
        HomelessGroup="High";
    else HomelessGroup="Low";

    if evictionr >= MedianEviction then
        EvictionGroup="High";
    else EvictionGroup="Low";
run;

proc freq data=ContingencyData;
    tables HomelessGroup*EvictionGroup /
        chisq expected cellchi2;
run;

/* Multiple linear regression */
ods graphics on;

proc reg data=ProjectDataSet plots=diagnostics;
    model homelessr = evictionr
        pct_poverty
        z_med_inc
        z_med_rent
        pct_single_parent_households
        / vif clb;
run;
quit;

ods graphics off;
