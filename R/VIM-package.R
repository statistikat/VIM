#' @import data.table
#' @import grDevices
#' @import Rcpp
#' @import sp
#' @import stats
#' @import methods
#' @import nnet
#' @import e1071
#' @import grid
#' @import robustbase
#' @import colorspace
#' @importFrom vcd mosaic
#' @importFrom vcd labeling_border
#' @importFrom laeken weightedMedian
#' @importFrom laeken weightedMean
#' @importFrom graphics Axis abline axTicks axis barplot box hist boxplot layout lcm lines locator par plot.new plot.window points
#' @importFrom graphics polygon rect strheight strwidth text title
#' @importFrom utils capture.output flush.console head modifyList
#' @importFrom ranger ranger importance
#' @importFrom MASS stepAIC lqs polr rlm
#'
#' The mlr3 stack (mlr3, mlr3pipelines, mlr3tuning, mlr3learners, paradox) plus
#' R6, future and lgr back vimpute() and nothing else, so they sit in Suggests
#' and are reached with `::` behind require_vimpute_deps(). VIM installs and
#' loads without them; only vimpute() and register_vimpute_method() need them.
#' @useDynLib VIM
NULL
utils::globalVariables(c("self", "super"))
#' Animals_na
#'
#' @description Average log brain and log body weights for 28 Species
#' @details The original data can be found in package MASS.
#' 10 values on brain weight are set to be missing.
#'
#' @name Animals_na
#' @docType data
#' @source P. J. Rousseeuw and A. M. Leroy (1987) Robust Regression and Outlier Detection. Wiley, p. 57.
#' @references Venables, W. N. and Ripley, B. D. (1999) Modern Applied Statistics with S-PLUS. Third Edition. Springer.
#'
#' Templ, M. (2022) Visualization and Imputation of Missing Values. Springer Publishing. Upcoming book.
#' @keywords datasets
#' @format A data frame with 28 observations on the following 2 variables.
#' \describe{
#' \item{lbody}{log body weight}
#' \item{lbrain}{log brain weight}
#' }
#' @examples
#'
#' data(Animals_na)
#' aggr(Animals_na)
#'
NULL

#' Breast cancer Wisconsin data set
#'
#' Dataset containing the original Wisconsin breast cancer data.
#'
#'
#' @name bcancer
#' @docType data
#' @references  The data downloaded and conditioned for R from the UCI machine learning repository,
#' see https://archive.ics.uci.edu/ml/datasets/Breast+Cancer+Wisconsin+(Original)
#' This breast cancer databases was obtained from the University of Wisconsin Hospitals,
#' Madison from Dr. William H. Wolberg. If you publish results when using this database,
#' then please include this information in your acknowledgements.
#' Also, please cite one or more of:
#' O. L. Mangasarian and W. H. Wolberg: "Cancer diagnosis via linear programming",
#' SIAM News, Volume 23, Number 5, September 1990, pp 1 & 18.
#' William H. Wolberg and O.L. Mangasarian:
#' "Multisurface method of pattern separation for medical diagnosis applied to breast cytology",
#' Proceedings of the National Academy of Sciences, U.S.A., Volume 87, December 1990, pp 9193-9196.
#' O. L. Mangasarian, R. Setiono, and W.H. Wolberg:
#' "Pattern recognition via linear programming: Theory and application to medical diagnosis",
#' in: "Large-scale numerical optimization", Thomas F. Coleman and Yuying Li, editors,
#' SIAM Publications, Philadelphia 1990, pp 22-30.
#' K. P. Bennett & O. L. Mangasarian:
#' "Robust linear programming discrimination of two linearly inseparable sets",
#' Optimization Methods and Software 1, 1992, 23-34 (Gordon & Breach Science Publishers).
#' @keywords datasets
#' @format A data frame with 699 observations on the following 11 variables.
#' \describe{
#' \item{ID}{Sample ID}
#' \item{clump_thickness}{as integer from 1 - 10}
#' \item{uniformity_cellsize}{as integer from 1 - 10}
#' \item{uniformity_cellshape}{as integer from 1 - 10}
#' \item{adhesion}{as integer from 1 - 10}
#' \item{epithelial_cellsize}{as integer from 1 - 10}
#' \item{bare_nuclei}{as integer from 1 - 10, includes 16 missings}
#' \item{chromatin}{as integer from 1 - 10}
#' \item{normal_nucleoli}{as integer from 1 - 10}
#' \item{mitoses}{as integer from 1 - 10}
#' \item{class}{benign or malignant}
#' }
#' @examples
#'
#' data(bcancer)
#' aggr(bcancer)
#'
NULL


#' Brittleness index data set
#'
#' @description A plastic product is produced in three parallel reactors (TK104, TK105, or TK107).
#' For each row in the dataset, we have the same batch of raw material that was split, and fed to the 3 reactors.
#' These values are the brittleness index for the product produced in the reactor. A simulated data set.
#'
#' @name brittleness
#' @docType data
#' @source <https://openmv.net/info/brittleness-index>
#' @keywords datasets
#' @format A data frame with 23 observations on the following 3 variables.
#' \describe{
#' \item{TK104}{Brittleness for batches of raw material in reactor 104}
#' \item{TK105}{Brittleness for batches of raw material in reactor 105}
#' \item{TK107}{Brittleness for batches of raw material in reactor 107}
#' }
#' @examples
#'
#' data(brittleness)
#' aggr(brittleness)
#'
NULL

#' Colic horse data set
#'
#' @description A modified version of the UCI Horse Colic training data set
#' for predicting whether a horse's lesion required surgery.
#'
#' @details The UCI codebook defines age codes 1 (adult) and 2 (younger than
#' six months). The training file contains only codes 1 and 9, with no missing
#' age markers. The meaning of 9 is unknown. VIM versions up to and including
#' 7.5.1 stored all 24 occurrences of 9 as `NA`. Preserving them as
#' `unresolved_9` prevents imputation methods from filling in these ages by default.
#'
#' The training file contains no `?` missing-value markers in the three
#' lesion fields. VIM versions through 7.5.1 stored the 56 occurrences of
#' `00000` in `lesion_type1` as `NA`. VIM now retains the code as a factor
#' level. The original notes mention zero as a missing-value marker, while
#' the codebook defines `00` as no lesion site. The meaning of the full
#' code `00000` is uncertain. Use `surgical_lesion` to identify surgical cases.
#'
#' The observed `protein` values fall into two ranges, 3.3 to 13 (188 cases)
#' and 46 to 89 (79 cases). These may reflect different units. VIM preserves
#' the original values without rescaling them.
#'
#' @name colic
#' @docType data
#' @source <https://archive.ics.uci.edu/dataset/47/horse+colic>
#' Creators: Mary McLeish & Matt Cecile, Department of Computer Science, University of Guelph,
#' Guelph, Ontario, Canada N1G 2W1
#' Donor: Will Taylor
#' @keywords datasets
#' @format A training data frame with 300 observations on the following 31 variables.
#' \describe{
#' \item{surgery}{yes or no}
#' \item{age}{Factor with levels \code{adult} (source code 1) and
#' \code{unresolved_9} (undocumented source code 9).}
#' \item{hospitalID}{ID}
#' \item{temp_rectal}{rectal temperature}
#' \item{pulse}{heart rate in beats per minute}
#' \item{respiratory_rate}{a normal rate is between 8 and 10}
#' \item{temp_extreme}{Temperature of the extremities. UCI codes 1 to 4
#' correspond to normal, warm, cool and cold, respectively.}
#' \item{pulse_peripheral}{factor with four categories}
#' \item{capillayr_refill_time}{Capillary refill time. Code 1 means less than
#' 3 seconds and code 2 means at least 3 seconds. Two records have code 3,
#' which the UCI codebook does not define. The column name retains its
#' historical misspelling for compatibility.}
#' \item{pain}{a subjective judgement of the horse's pain level }
#' \item{peristalsis}{an indication of the activity in the horse's gut.
#' As the gut becomes more distended or the horse becomes more toxic, the activity decreases }
#' \item{abdominal_distension}{An animal with abdominal distension is likely to be painful and have reduced gut motility.
#' A horse with severe abdominal distension is likely to require surgery just tio relieve the pressure }
#' \item{nasogastric_tube}{This refers to any gas coming out of the tube.
#' A large gas cap in the stomach is likely to give the horse discomfort }
#' \item{nasogastric_reflux}{posible values are 1 = none, 2 = > 1 liter, 3 = < 1 liter.
#' The greater amount of reflux, the more likelihood that there is some
#' serious obstruction to the fluid passage from the rest of the intestine }
#' \item{nasogastric_reflux_PH}{scale is from 0 to 14 with 7 being neutral.
#' Normal values are in the 3 to 4 range }
#' \item{rectal_examination}{Rectal examination. Absent feces probably indicates an obstruction }
#' \item{abdomen }{abdomen. possible values 1 = normal, 2 = other, 3 = firm feces in the large intestine,
#' 4 = distended small intestine, 5 = distended large intestine }
#' \item{cell_volume }{packed cell volume. normal range is 30 to 50.
#' The level rises as the circulation becomes compromised or as the animal becomes dehydrated. }
#' \item{protein}{Total protein. See Details for a possible difference in units.}
#' \item{abdominocentesis_appearance}{Abdominocentesis appearance.
#' A needle is put in the horse's abdomen and fluid is obtained from the abdominal cavity }
#' \item{abdomcentesis_protein}{abdomcentesis total protein.
#' The higher the level of protein the more likely it is to have a compromised gut. Values are in gms/dL }
#' \item{outcome}{What eventually happened to the horse? }
#' \item{surgical_lesion}{retrospectively, was the problem (lesion) surgical?}
#' \item{lesion_type1}{First lesion code, stored as a factor. Nonzero codes
#' omit leading zeros. See Details for the level \code{00000}.}
#' \item{lesion_type2}{Second lesion code, stored as an integer including zero.}
#' \item{lesion_type3}{Third lesion code, stored as an integer including zero.}
#' \item{cp_data}{Whether pathology data were available for the case
#' (\code{yes} or \code{no}). The training file omits the pathology data themselves.}
#' \item{temp_extreme_ordered}{Ordered factor with the UCI numbering
#' reversed, from 1 (cold) through 2 (cool) and 3 (warm) to 4 (normal).}
#' \item{temp_extreme_num}{Numeric version of \code{temp_extreme_ordered},
#' equal to 5 minus the UCI temperature code.}
#' \item{mucous_membranes_col}{Colour of the mucous membranes.}
#' \item{mucous_membranes_group}{Grouping of mucous membrane colours.
#' Normal and bright pink map to \code{normal}, pale pink to \code{shock},
#' pale and dark cyanotic to \code{serious}, and bright red to \code{septic}.}
#' }
#' @examples
#'
#' data(colic)
#' aggr(colic)
#'
NULL

#' C-horizon of the Kola data with missing values
#'
#' This data set is the same as
#' in package `mvoutlier`, except that values below the detection limit
#' are coded as `NA`.
#'
#'
#' @name chorizonDL
#' @docType data
#' @format A data frame with 606 observations on the following 110 variables.
#' \describe{ \item{*ID}{a numeric vector} \item{XCOO}{a
#' numeric vector} \item{YCOO}{a numeric vector} \item{Ag}{a
#' numeric vector} \item{Ag_INAA}{a numeric vector} \item{Al}{a
#' numeric vector} \item{Al2O3}{a numeric vector} \item{As}{a
#' numeric vector} \item{As_INAA}{a numeric vector}
#' \item{Au_INAA}{a numeric vector} \item{B}{a numeric vector}
#' \item{Ba}{a numeric vector} \item{Ba_INAA}{a numeric vector}
#' \item{Be}{a numeric vector} \item{Bi}{a numeric vector}
#' \item{Br_IC}{a numeric vector} \item{Br_INAA}{a numeric
#' vector} \item{Ca}{a numeric vector} \item{Ca_INAA}{a numeric
#' vector} \item{CaO}{a numeric vector} \item{Cd}{a numeric
#' vector} \item{Ce_INAA}{a numeric vector} \item{Cl_IC}{a
#' numeric vector} \item{Co}{a numeric vector} \item{Co_INAA}{a
#' numeric vector} \item{EC}{a numeric vector} \item{Cr}{a
#' numeric vector} \item{Cr_INAA}{a numeric vector}
#' \item{Cs_INAA}{a numeric vector} \item{Cu}{a numeric vector}
#' \item{Eu_INAA}{a numeric vector} \item{F_IC}{a numeric
#' vector} \item{Fe}{a numeric vector} \item{Fe_INAA}{a numeric
#' vector} \item{Fe2O3}{a numeric vector} \item{Hf_INAA}{a
#' numeric vector} \item{Hg}{a numeric vector} \item{Hg_INAA}{a
#' numeric vector} \item{Ir_INAA}{a numeric vector} \item{K}{a
#' numeric vector} \item{K2O}{a numeric vector} \item{La}{a
#' numeric vector} \item{La_INAA}{a numeric vector} \item{Li}{a
#' numeric vector} \item{LOI}{a numeric vector}
#' \item{Lu_INAA}{a numeric vector} \item{wt_INAA}{a numeric
#' vector} \item{Mg}{a numeric vector} \item{MgO}{a numeric
#' vector} \item{Mn}{a numeric vector} \item{MnO}{a numeric
#' vector} \item{Mo}{a numeric vector} \item{Mo_INAA}{a numeric
#' vector} \item{Na}{a numeric vector} \item{Na_INAA}{a numeric
#' vector} \item{Na2O}{a numeric vector} \item{Nd_INAA}{a
#' numeric vector} \item{Ni}{a numeric vector} \item{Ni_INAA}{a
#' numeric vector} \item{NO3_IC}{a numeric vector} \item{P}{a
#' numeric vector} \item{P2O5}{a numeric vector} \item{Pb}{a
#' numeric vector} \item{pH}{a numeric vector} \item{PO4_IC}{a
#' numeric vector} \item{Rb}{a numeric vector} \item{S}{a
#' numeric vector} \item{Sb}{a numeric vector} \item{Sb_INAA}{a
#' numeric vector} \item{Sc}{a numeric vector} \item{Sc_INAA}{a
#' numeric vector} \item{Se}{a numeric vector} \item{Se_INAA}{a
#' numeric vector} \item{Si}{a numeric vector} \item{SiO2}{a
#' numeric vector} \item{Sm_INAA}{a numeric vector}
#' \item{Sn_INAA}{a numeric vector} \item{SO4_IC}{a numeric
#' vector} \item{Sr}{a numeric vector} \item{Sr_INAA}{a numeric
#' vector} \item{SUM_XRF}{a numeric vector} \item{Ta_INAA}{a
#' numeric vector} \item{Tb_INAA}{a numeric vector} \item{Te}{a
#' numeric vector} \item{Th}{a numeric vector} \item{Th_INAA}{a
#' numeric vector} \item{Ti}{a numeric vector} \item{TiO2}{a
#' numeric vector} \item{U_INAA}{a numeric vector} \item{V}{a
#' numeric vector} \item{W_INAA}{a numeric vector} \item{Y}{a
#' numeric vector} \item{Yb_INAA}{a numeric vector} \item{Zn}{a
#' numeric vector} \item{Zn_INAA}{a numeric vector}
#' \item{ELEV}{a numeric vector} \item{*COUN}{a numeric vector}
#' \item{*ASP}{a numeric vector} \item{TOPC}{a numeric vector}
#' \item{LITO}{a numeric vector} \item{Al_XRF}{a numeric
#' vector} \item{Ca_XRF}{a numeric vector} \item{Fe_XRF}{a
#' numeric vector} \item{K_XRF}{a numeric vector}
#' \item{Mg_XRF}{a numeric vector} \item{Mn_XRF}{a numeric
#' vector} \item{Na_XRF}{a numeric vector} \item{P_XRF}{a
#' numeric vector} \item{Si_XRF}{a numeric vector}
#' \item{Ti_XRF}{a numeric vector} }
#' @note For a more detailed description of this data set, see the help file
#' `chorizon` in package `mvoutlier`.
#' @references Reimann, C., Filzmoser, P., Garrett, R.G. and Dutter, R. (2008)
#' *Statistical Data Analysis Explained: Applied Environmental Statistics
#' with R*. Wiley.
#' @source Kola Project (1993-1998)
#' @keywords datasets
#' @examples
#'
#' data(chorizonDL, package = "VIM")
#' summary(chorizonDL)
#'
NULL

#' Subset of the collision data
#'
#' Subset of the collision data from December 20. to December 31. 2018 from NYCD.
#'
#' Each record represents a collision in NYC by city, borough, precinct and cross street.
#'
#'
#' @name collisions
#' @docType data
#' @source <https://data.cityofnewyork.us/Public-Safety/NYPD-Motor-Vehicle-Collisions/h9gi-nx95>
#' @keywords datasets
#' @examples
#'
#' data(collisions)
#' aggr(collisions)
#'
NULL


#' Synthetic Pima Indians Diabetes Data
#'
#' A synthetic replacement for the Pima Indians Diabetes data: 768 observations
#' on 9 variables, a binary target (`Outcome`) and medical predictors such as
#' the number of pregnancies, plasma glucose, BMI, insulin level and age.
#' Every value is synthetic; no row corresponds to a real person.
#'
#' The original data were collected by the National Institute of Diabetes and
#' Digestive and Kidney Diseases from female patients of Pima Indian heritage
#' aged at least 21. The team that collected them has stated that the data
#' should not have been distributed and has asked for redistribution to stop,
#' while a large body of teaching material and package examples depends on
#' them. This synthetic version exists so that such material keeps working
#' without real patient records being circulated.
#'
#' The schema follows `PimaIndiansDiabetes2` from package \pkg{mlbench}:
#' physically impossible values (a zero glucose level, blood pressure, skin
#' fold thickness, insulin level or BMI) are coded as `NA`, whereas 0
#' pregnancies is a valid value. Column names, types and the levels of
#' `Outcome` are those VIM has used since version 6, so existing code runs
#' unchanged; only the values differ from the real data shipped before
#' VIM 7.3.0.
#'
#' Missing values in the original are not scattered at random: `BloodPressure`,
#' `SkinThickness` and `Insulin` are frequently missing together, and the
#' pattern is age-related. The pattern itself was synthesised as a variable
#' and the missing values imposed from it, so that complete-case and
#' imputation examples behave as they did before (placing missing values
#' independently would produce the joint pattern about five times instead of
#' the observed 19 to 24).
#'
#' Results computed on these data resemble published analyses of the original
#' without matching them: a logistic regression reaches an AUC of 0.868
#' against 0.862 on the original, and a model fitted only on the synthetic
#' data reaches 0.854 on the real records. Individual correlations are less
#' reliable -- most come out slightly weaker than in the original, but the
#' association between number of pregnancies and age is considerably stronger
#' (0.74 against 0.54). Use the data for teaching, examples and method
#' demonstrations; any result computed on them describes the synthesis, not
#' the Pima population, and must not be read as evidence about diabetes.
#'
#' @name diabetes
#' @docType data
#' @author Matthias Templ \email{matthias.templ@fhnw.ch} (synthetic version)
#' @source Synthetic. Generated by Matthias Templ from `PimaIndiansDiabetes2`
#' (package \pkg{mlbench}) with the \pkg{synvey} package -- sequential robust
#' synthesis with a random-forest backend and the missingness pattern treated
#' as a structural variable (synvey 0.1.0, R 4.5.2, seed 20260804):
#'
#' ```
#' SynthDiabetes <- synvey::robsynth(PimaIndiansDiabetes2,
#'                                   method      = "robust_rf",
#'                                   missingness = "structural",
#'                                   coarsen     = "age",
#'                                   target      = "sample",
#'                                   seed        = 20260804)$synth
#' ```
#'
#' This configuration was selected from a comparison of five synthesis
#' packages under two designs for the missingness mechanism. Candidates
#' reproducing any original record verbatim were excluded; the data set
#' contains no such record. \pkg{synvey} is not on CRAN; it is available from
#' <https://github.com/matthias-da/synvey>. For VIM the columns were renamed to
#' the historical names (`pregnant`, `glucose`, `pressure`, `triceps`,
#' `insulin`, `mass`, `pedigree`, `age`, `diabetes` became `Pregnancies`,
#' `Glucose`, `BloodPressure`, `SkinThickness`, `Insulin`, `BMI`,
#' `DiabetesPedigreeFunction`, `Age`, `Outcome`), counts are stored as
#' integers and the `Outcome` levels `neg`/`pos` as `no`/`yes`. The original
#' data are neither distributed with VIM nor needed to use this data set.
#' @references Smith, J.W., Everhart, J.E., Dickson, W.C., Knowler, W.C., & Johannes, R.S. (1988).
#' Using the ADAP learning algorithm to forecast the onset of diabetes mellitus.
#' In Proceedings of the Symposium on Computer Applications and Medical Care (pp. 261--265). IEEE Computer Society Press.
#' <https://pmc.ncbi.nlm.nih.gov/articles/PMC2245318/>
#' (The study behind the original data; the original data are not
#' redistributed here.)
#' @keywords datasets
#' @format A data frame with 768 observations on the following 9 variables.
#' \describe{
#' \item{Pregnancies}{Number of times pregnant (0 is a valid value)}
#' \item{Glucose}{Plasma glucose concentration at 2 hours in an oral glucose tolerance test}
#' \item{BloodPressure}{Diastolic blood pressure (mm Hg)}
#' \item{SkinThickness}{Triceps skin fold thickness (mm)}
#' \item{Insulin}{2-Hour serum insulin (mu U/ml)}
#' \item{BMI}{Body mass index (weight in kg/(height in m)^2)}
#' \item{DiabetesPedigreeFunction}{Diabetes pedigree function}
#' \item{Age}{Age in years}
#' \item{Outcome}{Diabetes (`yes` or `no`)}
#' }
#' @examples
#'
#' data(diabetes)
#' summary(diabetes)
#'
#' # missingness is structured rather than scattered
#' aggr(diabetes)
#'
NULL


#' Food consumption
#'
#' The relative consumption of certain food items in European and Scandinavian countries.
#'
#' The numbers represent the percentage of the population consuming that food type.
#'
#' @name food
#' @docType data
#' @source <https://openmv.net/info/food-consumption>
#' @keywords datasets
#' @format A data frame with 16 observations on the following 21 variables.
#' @examples
#'
#' data(food)
#' str(food)
#' aggr(food)
#'
NULL


#' Background map for the Kola project data
#'
#' Coordinates of the Kola background map.
#'
#'
#' @name kola.background
#' @docType data
#' @references Reimann, C., Filzmoser, P., Garrett, R.G. and Dutter, R. (2008)
#' *Statistical Data Analysis Explained: Applied Environmental Statistics
#' with R*. Wiley, 2008.
#' @source Kola Project (1993-1998)
#' @keywords datasets
#' @examples
#'
#' data(kola.background, package = "VIM")
#' bgmap(kola.background)
#'
NULL

#' Pulp lignin content
#'
#' Pulp quality by lignin content remaining
#'
#' Pulp quality is measured by the lignin content remaining in the pulp:
#' the Kappa number. This data set is used to understand which variables
#' in the process influence the Kappa number, and if it can be predicted
#' accurately enough for an inferential sensor application.
#' Variables with a number at the end have been lagged by that
#' number of hours to line up the data.
#'
#' @name pulplignin
#' @docType data
#' @source <https://openmv.net/info/kamyr-digester>
#' @references K. Walkush and R.R. Gustafson. Application of feedforward neural networks and partial least
#' squares regression for modelling Kappa number in a continuous Kamyr digester",
#' Pulp and Paper Canada, 95, 1994, p T7-T13.
#' @keywords datasets
#' @format A data frame with 301 observations on the following 23 variables.
#' @examples
#'
#' data(pulplignin)
#' str(pulplignin)
#' aggr(pulplignin)
#'
NULL


#' Synthetic subset of the Austrian structural business statistics data
#'
#' Synthetic subset of the Austrian structural business statistics (SBS) data,
#' namely NACE code 52.42 (retail sale of clothing).
#'
#' The Austrian SBS data set consists of more than 320.000 enterprises.
#' Available raw (unedited) data set: 21669 observations in 90 variables,
#' structured according NACE revision 1.1 with 3891 missing values.
#'
#' We investigate 9 variables of NACE 52.42 (retail sale of clothing).
#'
#' From these confidential raw data set a non-confidential, close-to-reality,
#' synthetic data set was generated.
#'
#' @name SBS5242
#' @docType data
#' @source <http://www.statistik.at>
#' @keywords datasets
#' @examples
#'
#' data(SBS5242)
#' aggr(SBS5242)
#'
NULL


#' Synthetic Austrian Structural Business Survey data
#'
#' A synthetic, non-confidential enterprise-level data set inspired by the
#' Austrian Leistungs- und Strukturstatistik from reporting years 2021 onward.
#'
#' The variables cover the main dimensions described in the Statistik Austria
#' standard documentation: economic activity, NUTS2 region, data source,
#' employment structure, turnover, intermediate consumption, gross value added,
#' personnel costs, gross operating surplus, and tangible investment.
#'
#' The monetary variables are expressed in thousand euros. The observations are
#' generated synthetically and do not contain real enterprise records.
#' Companion validation rules are available as [lse_synthetic_rules].
#'
#' @name lse_synthetic
#' @docType data
#' @format A data frame with 10000 observations and 38 variables.
#' @source Statistik Austria, Standard-Dokumentation zur Leistungs- und
#' Strukturstatistik ab 2021,
#' \url{https://www.statistik.at/fileadmin/shared/QM/Standarddokumentationen/U/std_u_ls_ab_2021.pdf}
#' @keywords datasets
#' @examples
#'
#' data(lse_synthetic)
#' str(lse_synthetic)
#'
NULL


#' Validation rules for the synthetic LSE data
#'
#' Accounting, additional edit, and combined validation rules for
#' [lse_synthetic]. The rules are stored as plain data frames of rule text so
#' that the data set does not depend on the `validate` package; build the
#' corresponding `validate::validator` objects with
#' `validate::validator(.data = lse_synthetic_rules$edit)` before passing them
#' to `vimpute(method = "restricted")`.
#'
#' @name lse_synthetic_rules
#' @docType data
#' @format A named list with three data frames: `accounting` (36 rules),
#' `extra` (56 rules), and `edit` (92 rules, the combination of both). Each
#' has the columns
#' \describe{
#' \item{name}{rule name (`V01`, `V02`, ...)}
#' \item{rule}{the rule as R code, as accepted by `validate::validator(.data = )`}
#' }
#' @keywords datasets
#' @examples
#'
#' data(lse_synthetic_rules)
#' names(lse_synthetic_rules)
#' head(lse_synthetic_rules$edit)
#' if (requireNamespace("validate", quietly = TRUE)) {
#'   edit_rules <- validate::validator(.data = lse_synthetic_rules$edit)
#'   length(edit_rules)
#' }
#'
NULL


#' Mammal sleep data
#'
#' Sleep data with missing values.
#'
#'
#' @name sleep
#' @docType data
#' @format A data frame with 62 observations on the following 10 variables.
#' \describe{ \item{BodyWgt}{a numeric vector}
#' \item{BrainWgt}{a numeric vector} \item{NonD}{a numeric
#' vector} \item{Dream}{a numeric vector} \item{Sleep}{a
#' numeric vector} \item{Span}{a numeric vector} \item{Gest}{a
#' numeric vector} \item{Pred}{a numeric vector} \item{Exp}{a
#' numeric vector} \item{Danger}{a numeric vector} }
#' @source Allison, T. and Chichetti, D. (1976) Sleep in mammals: ecological
#' and constitutional correlates. *Science* **194 (4266)**, 732--734.
#'
#' The data set was imported from `GGobi`.
#' @keywords datasets
#' @examples
#'
#' data(sleep, package = "VIM")
#' summary(sleep)
#' aggr(sleep)
#'
NULL


#' Tropical Atmosphere Ocean (TAO) project data
#'
#' A small subsample of the Tropical Atmosphere Ocean (TAO) project data,
#' derived from the `GGOBI` project.
#'
#' All cases recorded for five locations and two time periods.
#'
#' @name tao
#' @docType data
#' @format A data frame with 736 observations on the following 8 variables.
#' \describe{ \item{Year}{a numeric vector} \item{Latitude}{a
#' numeric vector} \item{Longitude}{a numeric vector}
#' \item{Sea.Surface.Temp}{a numeric vector} \item{Air.Temp}{a
#' numeric vector} \item{Humidity}{a numeric vector}
#' \item{UWind}{zonal wind, i.e. latitude-parallel wind} \item{VWind}{meridional wind, i.e. longitude-parallel wind} }
#' @source <http://www.pmel.noaa.gov/tao/>
#' @keywords datasets
#' @examples
#'
#' data(tao, package = "VIM")
#' summary(tao)
#' aggr(tao)
#'
NULL


#' Simulated toy data set for examples
#'
#' A 2-dimensional data set with additional information.
#'
#'
#' @name toydataMiss
#' @docType data
#' @format data frame with 100 observations and 12 variables. The first two
#' variables represent the fully observed data.
#' @keywords datasets
#' @examples
#'
#' data(toydataMiss)
#'
NULL


#' Simulated data set for testing purpose
#'
#' 2 numeric, 2 binary, 2 nominal and 2 mixed (semi-continous) variables
#'
#'
#' @name testdata
#' @docType data
#' @format The format is: List of 4
#' * `$wna` : a `data.frame` with 500 obs. of 8 variables:
#'    * `x1`: numeric 10.87 9.53 7.83 8.53 8.67 ...
#'    * `x2`: numeric 10.9 9.32 7.68 8.2 8.41 ...  ..
#'    * `c1`: Factor w/ 4 levels "a","b","c","d": 3 2 2 1 2 2 1 3 3 2 ...
#'    * `c2`: Factor w/ 4 levels "a","b","c","d": 2 3 2 2 2 2 2 4 2 2 ...
#'    * `b1`: Factor w/ 2 levels "0","1": 2 2 1 2 1 2 1 2 1 1 ...
#'    * `b2`: Factor w/ 2 levels "0","1": 2 2 1 1 1 1 1 2 2 2 ...
#'    * `m1`: numeric 0 8.29 9.08 0 0 ...
#'    * `m2`: numeric 10.66 9.39 7.8 8.11 7.33 ...
#' * `$wona` : a `data.frame`` with 500 obs. of 8 variables:
#'    * `x1`: numeric 10.87 9.53 7.83 8.53 8.67 ...
#'    * `x2`: numeric 10.9 9.32 7.68 8.2 8.41 ...
#'    * `c1`: Factor w/ 4 levels "a","b","c","d": 3 2 2 1 2 2 1 3 3 2 ...
#'    * `c2`: Factor w/ 4 levels "a","b","c","d": 2 3 2 2 2 2 2 4 2 2 ...
#'    * `b1`: Factor w/ 2 levels "0","1": 2 2 1 2 1 2 1 2 1 1 ...
#'    * `b2`: Factor w/ 2 levels "0","1": 2 2 1 1 1 1 1 2 2 2 ...
#'    * `m1`: numeric 0 8.29 9.08 0 0 ...
#'    * `m2`: numeric 10.66 9.39 7.8 8.11 7.33 ...
#' * `$mixed`: `c("m1", "m2")`
#' * `$outlierInd`: `NULL``
#' @keywords datasets
#' @examples
#'
#' data(testdata)
#'
NULL


#' Wine tasting and price
#'
#' Wine reviews from France, Switzerland, Austria and Germany.
#'
#' The data was scraped from WineEnthusiast during the week of Nov 22th, 2017.
#' The code for the scraper can be found at https://github.com/zackthoutt/wine-deep-learning
#' This data set is slightly modified, i.e. only four countries are selected and
#' broader categories on the variety have been added.
#'
#' @name wine
#' @docType data
#' @format A data frame with 9627 observations on the following 9 variables.
#' \describe{
#' \item{country}{country of origin}
#' \item{points}{the number of points WineEnthusiast rated the wine on a scale of 1-100
#' (though they say they only post reviews for wines that score >=80)}
#' \item{price}{the cost for a bottle of the wine}
#' \item{province}{the province or state that the wine is from}
#' \item{taster_name}{name of the person who tasted and reviewed the wine}
#' \item{taster_twitter_handle}{Twitter handle for the person who tasted ane reviewed the wine}
#' \item{variety}{the type of grapes used to make the wine (ie pinot noir)}
#' \item{winery}{the winery that made the wine}
#' \item{variety_main}{broader category as variety}
#' }
#' @source <https://www.kaggle.com/zynicide/wine-reviews>
#' @keywords datasets
#' @examples
#'
#' data(wine)
#' str(wine)
#' aggr(wine)
#'
NULL


#' Visualization and Imputation of Missing Values
#'
#' This package introduces new tools for the visualization of missing or
#' imputed values in , which can be used for exploring the data and the
#' structure of the missing or imputed values. Depending on this structure,
#' they may help to identify the mechanism generating the missing values or
#' errors, which may have happened in the imputation process. This knowledge is
#' necessary for selecting an appropriate imputation method in order to
#' reliably estimate the missing values. Thus the visualization tools should be
#' applied before imputation and the diagnostic tools afterwards.
#'
#' Detecting missing values mechanisms is usually done by statistical tests or
#' models.  Visualization of missing and imputed values can support the test
#' decision, but also reveals more details about the data structure. Most
#' notably, statistical requirements for a test can be checked graphically, and
#' problems like outliers or skewed data distributions can be discovered.
#' Furthermore, the included plot methods may also be able to detect missing
#' values mechanisms in the first place.
#'
#' A graphical user interface available in the package VIMGUI allows an easy
#' handling of the plot methods.  In addition, `VIM` can be used for data
#' from essentially any field.
#'
#' @title The VIM Package: Visualization and Imputation of Missing Values
#' @name VIM-package
#' @aliases VIM-package VIM
#' @description
#' VIM provides tools for visualization, imputation, and exploration of missing
#' and multivariate data.
#' @details
#' This package includes advanced imputation methods, robust statistics,
#' and tools for data preprocessing and diagnostics.
#' @author Matthias Templ, Andreas Alfons, Alexander Kowarik, Bernd Prantner
#'
#' Maintainer: Matthias Templ <matthias.templ@@gmail.com>
#' @references
#' M. Templ (2023) *Visualization and Imputation of Missing Values*. Springer Publishing.
#' Series in Computational Statistics. Cham. Switzerland. 463 pages.
#' DOI: 10.1007/978-3-031-30073-8
#'
#' A. Kowarik, M. Templ (2016) Imputation with
#' R package VIM.  *Journal of
#' Statistical Software*, 74(7), 1-16.
#'
#' M. Templ, A. Alfons, P. Filzmoser (2012) Exploring incomplete
#' data using visualization tools.  *Advances in Data Analysis
#' and Classification*, Online first. DOI: 10.1007/s11634-011-0102-y.
#'
#' M. Templ, A. Kowarik, P. Filzmoser (2011) Iterative stepwise regression
#' imputation using standard and robust methods.  *Computational
#' Statistics & Data Analysis*, Vol. 55, pp. 2793-2806.
#' @keywords internal
"_PACKAGE"


setGeneric("plot")
setGeneric("print")
