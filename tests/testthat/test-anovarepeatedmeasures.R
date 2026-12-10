context("Repeated Measures ANOVA")

# Does not test:
#    - type I and type II sum of squares
#    - Contrasts apart from 'repeated'


opts <- options()
on.exit(options(opts))
options(list(
  afex.type = 3,
  afex.set_data_arg = FALSE,
  afex.check_contrasts = TRUE,
  afex.method_mixed = "KR",
  afex.return_aov = "afex_aov",
  afex.es_aov = "ges",
  afex.correction_aov = "GG",
  afex.factorize = TRUE,
  afex.lmer_function = "lmerTest",
  afex.sig_symbols = c(" +", " *", " **", " ***"),
  afex.emmeans_model = c("univariate"),
  afex.include_aov = TRUE
))

initOptsAnovaRepeatedMeasures <- function(){
  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")

  options$repeatedMeasuresFactors <- list(
    list(name = "Drink", levels = c("Beer", "Wine", "Water")),
    list(name = "Imagery", levels = c("Positive", "Neutral", "Negative"))
  )

  options$repeatedMeasuresCells <- c("beerpos", "beerneut", "beerneg",
                                     "winepos", "wineneut", "wineneg",
                                     "waterpos", "waterneu", "waterneg")
  options$withinModelTerms <- list(
    list(components = "Drink"),
    list(components = "Imagery") ,
    list(components = c("Drink", "Imagery"))
  )

  options
}

test_that("Within subjects table results match", {
  options <- initOptsAnovaRepeatedMeasures()

  options$sphericityCorrectionNone <- TRUE
  options$sphericityCorrectionHuynhFeldt <- TRUE
  options$sphericityCorrectionGreenhouseGeisser <- TRUE

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures", dataset = "AnovaRepeatedMeasures.csv",
                            options = options)
  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_withinAnovaTable$data

  refTable <- list(1, 1, 1, 1, 1, 1, "TRUE", 5.10598105687077, 1046.17222222222,
                   2092.34444444444, "Drink", "None", 2, 0.0108629307294978, "FALSE",
                   5.10598105687077, 1812.76427443316, 2092.34444444444, "Drink",
                   "Greenhouse-Geisser", 1.15422864073086, 0.0297686804863521,
                   "FALSE", 5.10598105687077, 1770.93939197604, 2092.34444444444,
                   "Drink", "Huynh-Feldt", 1.18148845405137, 0.028813909529067,
                   "TRUE", "", 204.891520467836, 7785.87777777778, "Residuals",
                   "None", 38, "", 0, "", 355.027614525487, 7785.87777777778, "Residuals",
                   "Greenhouse-Geisser", 21.9303441738863, "", 0, "", 346.836263638895,
                   7785.87777777778, "Residuals", "Huynh-Feldt", 22.4482806269761,
                   "", 1, 1, 1, 1, 1, 1, "TRUE", 122.564824909945, 10814.3388888889,
                   21628.6777777778, "Imagery", "None", 2, 2.68019659683571e-17,
                   "FALSE", 122.564824909945, 14468.4903478118, 21628.6777777778,
                   "Imagery", "Greenhouse-Geisser", 1.49488144635967, 1.75728558571484e-13,
                   "FALSE", 122.564824909945, 13571.4963320567, 21628.6777777778,
                   "Imagery", "Huynh-Feldt", 1.59368408969683, 3.14280380271786e-14,
                   "TRUE", "", 88.2336257309941, 3352.87777777778, "Residuals",
                   "None", 38, "", 0, "", 118.047656482539, 3352.87777777778, "Residuals",
                   "Greenhouse-Geisser", 28.4027474808338, "", 0, "", 110.729129193702,
                   3352.87777777778, "Residuals", "Huynh-Feldt", 30.2799977042398,
                   "", "TRUE", 17.1549223629789, 656.105555555556, 2624.42222222222,
                   "Drink <unicode> Imagery", "None", 4, 4.58904028152479e-10,
                   "FALSE", 17.1549223629789, 821.777615847198, 2624.42222222222,
                   "Drink <unicode> Imagery", "Greenhouse-Geisser", 3.19359175963514,
                   1.90024850184092e-08, "FALSE", 17.1549223629789, 670.4615906467,
                   2624.42222222222, "Drink <unicode> Imagery", "Huynh-Feldt",
                   3.91435133471376, 6.80963952075043e-10, "TRUE", "", 38.2459064327485,
                   2906.68888888889, "Residuals", "None", 76, "", 0, "", 47.9033130234755,
                   2906.68888888889, "Residuals", "Greenhouse-Geisser", 60.6782434330676,
                   "", 0, "", 39.0827528367944, 2906.68888888889, "Residuals",
                   "Huynh-Feldt", 74.3726753595615, "")

  jaspTools::expect_equal_tables(table, refTable)
})

test_that("Sphericity Assumptions table match (Field Chapter 8)", {
  options <- initOptsAnovaRepeatedMeasures()

  options$sphericityTests <- TRUE

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures", dataset = "AnovaRepeatedMeasures.csv",
                            options = options)

  # isNewgroup is FALSE now, so changed here
  refTable <- list("Drink", 0.267241056560857, 23.7528754979348, 2, 6.95230186958065e-06,
                   0.577114320365429, 0.590744227025686, 0.5, "FALSE", "Imagery",
                   0.662101262364057, 7.42206186804268, 2, 0.0244523015633462,
                   0.747440723179836, 0.796842044848417, 0.5, "FALSE", "Drink <unicode> Imagery",
                   0.595043993796251, 9.04133890303752, 9, 0.435658665786593, 0.798397939908785,
                   0.97858783367844, 0.25, "FALSE")

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_assumptionsContainer$collection$rmAnovaContainer_assumptionsContainer_sphericityTable$data
  jaspTools::expect_equal_tables(table, refTable)

})

test_that("Post-hoc tests match (Field Chapter 8)", {
  options <- initOptsAnovaRepeatedMeasures()

  options$postHocTerms <- list(list(variable = "Drink"),
                               list(variable = "Imagery"),
                               list(variable = c("Drink", "Imagery")))
  options$postHocEffectSize <- TRUE
  options$postHocCorrectionBonferroni <- TRUE
  options$postHocCorrectionHolm <- TRUE

  options$poolErrorTermFollowup <- FALSE
  options$postHocCi <- TRUE
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures", dataset = "AnovaRepeatedMeasures.csv",
                            options = options)

  refTable <- list("TRUE", 2.84948954082566, 0.703009687611415, 0.362221443896783,
                   -0.427137554801075, 1.15158044259464, "Beer", "Wine", 19, 3.5,
                   0.234336562537138, -3.98021184328793, 1.22829017262714, 10.9802118432879,
                   "FALSE", 3.3351289023547, 0.0660988675936689, 0.860707145259498,
                   -0.116698645024244, 1.83811293554324, "Beer", "Water", 19, 8.31666666666667,
                   0.0440659117291126, -0.438399936264863, 2.49365674016224, 17.0717332695982,
                   "TRUE", 1.1164571680934, 0.00112213065327869, 0.498485701362715,
                   0.128265517717469, 0.868705885007961, "Wine", "Water", 19, 4.81666666666667,
                   0.00112213065327869, 1.88584835284472, 4.31424223366509, 7.74748498048862
  )

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_postHocStandardContainer$collection[[1]]$data
  jaspTools::expect_equal_tables(table, refTable)


  refTable <- list("TRUE", 1.11255461788524, 8.64627761186185e-10, 1.37299175877066,
                   0.714799874120407, 2.03118364342092, "Positive", "Neutral",
                   19, 13.2666666666667, 5.76418507457457e-10, 10.3460929604728,
                   11.9245082024684, 16.1872403728605, "FALSE", 1.91462133431161,
                   5.36180351283324e-11, 2.77875593389389, 1.9137049465132, 3.64380692127458,
                   "Positive", "Negative", 19, 26.85, 5.36180351283324e-11, 21.8239162137161,
                   14.0236607201777, 31.8760837862839, "TRUE", 1.97985098972637,
                   4.54655986206157e-06, 1.40576417512323, 0.857440646887211, 1.95408770335925,
                   "Neutral", "Negative", 19, 13.5833333333333, 1.51551995402052e-06,
                   8.38601479290267, 6.86078568731614, 18.780651873764)

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_postHocStandardContainer$collection[[3]]$data
  jaspTools::expect_equal_tables(table, refTable)


  refTable <- list("TRUE", 3.46721486893565, 1, -0.445014916787477, -1.81373548045414,
                   0.923705646879189, "Beer, Positive", "Wine, Positive", 19, -4.30000000000001,
                   0.922662837497563, -17.2656041481929, -1.24018849784179, 8.6656041481929,
                   "FALSE", 3.75939174811424, 1, 0.377745220063787, -1.095098448011,
                   1.85058888813857, "Beer, Positive", "Water, Positive", 19, 3.65,
                   1, -10.4081957238189, 0.970901742770191, 17.7081957238188, "FALSE",
                   2.66603885153513, 0.0198201447121736, 1.1435848443027, -0.0997231522906254,
                   2.38689284089602, "Beer, Positive", "Beer, Neutral", 19, 11.05,
                   0.00825839363007232, 1.08038297325989, 4.14472579558896, 21.0196170267401,
                   "FALSE", 3.34065861769801, 0.399051281084609, 0.972823306465644,
                   -0.448352572155917, 2.39399918508721, "Beer, Positive", "Wine, Neutral",
                   19, 9.4, 0.121932335886964, -3.09234872040626, 2.81381639841947,
                   21.8923487204063, "FALSE", 3.64193413044859, 0.00212064208374063,
                   1.93529742881995, 0.100950399557992, 3.76964445808191, "Beer, Positive",
                   "Water, Neutral", 19, 18.7, 0.00117813449096702, 5.08103548405554,
                   5.1346343262108, 32.3189645159445, "FALSE", 3.23907069193749,
                   0.00216685898320669, 1.71796456248188, 0.0877920219702268, 3.34813710299354,
                   "Beer, Positive", "Beer, Negative", 19, 16.6, 0.00117813449096702,
                   4.48753798446683, 5.12492673942553, 28.7124620155332, "FALSE",
                   3.06720771352296, 5.6165754362217e-08, 3.42040534879676, 2.10440771856973,
                   4.73640297902379, "Beer, Positive", "Wine, Negative", 19, 33.05,
                   4.83649551452424e-08, 21.5802173193464, 10.7752728497279, 44.5197826806536,
                   "FALSE", 3.59742232277794, 2.85560149977802e-06, 3.13062819367934,
                   1.55209869024117, 4.7091576971175, "Beer, Positive", "Water, Negative",
                   19, 30.25, 2.06237886095079e-06, 16.7974868001677, 8.40879865799043,
                   43.7025131998323, "TRUE", 2.22482997576278, 0.0730045740515507,
                   0.822760136851263, -0.172462854620356, 1.81798312832288, "Wine, Positive",
                   "Water, Positive", 19, 7.95, 0.0283906676867142, -0.369722270811851,
                   3.5733067634862, 16.2697222708119, "FALSE", 3.09181857573551,
                   0.00309676924424363, 1.58859976109018, 0.0522315422126434, 3.12496797996771,
                   "Wine, Positive", "Beer, Neutral", 19, 15.35, 0.00146236325422616,
                   3.78818532558322, 4.96471562738716, 26.9118146744168, "FALSE",
                   1.87378030504618, 2.23616547272198e-05, 1.41783822325312, 0.292836386008158,
                   2.54284006049808, "Wine, Positive", "Wine, Neutral", 19, 13.7,
                   1.55289268939026e-05, 6.69302333017313, 7.31142277624824, 20.7069766698269,
                   "FALSE", 1.60262941837206, 4.30058246593928e-10, 2.38031234560743,
                   0.808786558672926, 3.95183813254193, "Wine, Positive", "Water, Neutral",
                   19, 23, 3.94220059377767e-10, 17.006988484899, 14.3514150784547,
                   28.993011515101, "FALSE", 4.74890569112063, 0.011052375943825,
                   2.16297947926936, -0.0951987256471951, 4.42115768418591, "Wine, Positive",
                   "Beer, Negative", 19, 20.9, 0.00491216708614447, 3.14152997270924,
                   4.40101390917875, 38.6584700272908, "FALSE", 2.48709828811345,
                   1.94121686860167e-10, 3.86542026558424, 2.58913664033462, 5.14170389083386,
                   "Wine, Positive", "Wine, Negative", 19, 37.35, 1.88729417780718e-10,
                   28.0495288436721, 15.0175005863284, 46.6504711563279, "FALSE",
                   2.36807161164833, 3.22326890748401e-10, 3.57564311046681, 2.20892896511485,
                   4.94235725581878, "Wine, Positive", "Water, Negative", 19, 34.55,
                   3.04419841262379e-10, 25.6946275261761, 14.5899304016195, 43.4053724738239,
                   "TRUE", 3.12830877463745, 1, 0.765839624238912, -0.530912899083633,
                   2.06259214756146, "Water, Positive", "Beer, Neutral", 19, 7.4,
                   0.230354980867463, -4.29826929062482, 2.36549539482643, 19.0982692906248,
                   "FALSE", 1.68565932750988, 0.105471813829176, 0.595078086401858,
                   -0.150500827453272, 1.34065700025699, "Water, Positive", "Wine, Neutral",
                   19, 5.75, 0.038087043882758, -0.553500762244738, 3.41112815986023,
                   12.0535007622447, "FALSE", 1.65985890332503, 8.95625360209062e-07,
                   1.55755220875617, 0.415016344793981, 2.70008807271835, "Water, Positive",
                   "Water, Neutral", 19, 15.05, 6.71719020156797e-07, 8.84297958278184,
                   9.06703574011734, 21.2570204172182, "FALSE", 4.7386845831884,
                   0.47583632133112, 1.3402193424181, -0.665816349121889, 3.34625503395808,
                   "Water, Positive", "Beer, Negative", 19, 12.95, 0.132176755925311,
                   -4.77024832935314, 2.732825908258, 30.6702483293531, "FALSE",
                   2.18415345518337, 1.30969584816634e-09, 3.04266012873298, 2.13192840866075,
                   3.9533918488052, "Water, Positive", "Wine, Negative", 19, 29.4,
                   1.16417408725897e-09, 21.2323870399446, 13.4605926750379, 37.5676129600554,
                   "FALSE", 1.6389984104549, 4.91844300671117e-11, 2.75288297361555,
                   1.93596124750842, 3.56980469972268, "Water, Positive", "Water, Negative",
                   19, 26.6, 4.91844300671117e-11, 20.470987119988, 16.229423915437,
                   32.729012880012, "TRUE", 3.02557084652937, 1, -0.170761537837055,
                   -1.34624990673336, 1.00472683105925, "Beer, Neutral", "Wine, Neutral",
                   19, -1.65, 1, -12.9640821671819, -0.545351632368059, 9.66408216718189,
                   "FALSE", 3.03425617348236, 0.748384942811422, 0.791712584517254,
                   -0.476982389768982, 2.06040755880349, "Beer, Neutral", "Water, Neutral",
                   19, 7.65, 0.187096235702856, -3.69656083245846, 2.52121098635526,
                   18.9965608324585, "FALSE", 2.60412122767375, 1, 0.574379718179184,
                   -0.491964315738882, 1.64072375209725, "Beer, Neutral", "Beer, Negative",
                   19, 5.55, 0.324433942639524, -4.188076891176, 2.13123718704823,
                   15.288076891176, "FALSE", 2.20406323340373, 1.95183637425166e-07,
                   2.27682050449406, 1.41464206030051, 3.13899894868762, "Beer, Neutral",
                   "Wine, Negative", 19, 22, 1.57231263481384e-07, 13.757934687598,
                   9.9815648056637, 30.242065312402, "FALSE", 2.93401108597626,
                   0.000103833214494514, 1.98704334937664, 0.850452142396452, 3.12363455635682,
                   "Beer, Neutral", "Water, Negative", 19, 19.2, 6.63378870381617e-05,
                   8.22830434652135, 6.54394255419503, 30.1716956534786, "TRUE",
                   1.39566999568025, 8.13249630417116e-05, 0.962474122354309, 0.167089182192478,
                   1.75785906251614, "Wine, Neutral", "Water, Neutral", 19, 9.3,
                   5.42166420278077e-05, 4.08091050900022, 6.66346631279924, 14.5190894909998,
                   "FALSE", 4.84637683440451, 1, 0.745141256016239, -1.18413805977333,
                   2.6744205718058, "Wine, Neutral", "Beer, Negative", 19, 7.2,
                   0.922662837497563, -10.9229620785372, 1.48564592602191, 25.3229620785372,
                   "FALSE", 2.39217474278114, 2.27680923691313e-07, 2.44758204233112,
                   1.52153444862556, 3.37362963603667, "Wine, Neutral", "Wine, Negative",
                   19, 23.65, 1.77085162871022e-07, 14.7044941860708, 9.88640151450833,
                   32.5955058139292, "FALSE", 2.01347434733309, 1.07662631203344e-07,
                   2.15780488721369, 1.3635418886875, 2.95206788573988, "Wine, Neutral",
                   "Water, Negative", 19, 20.85, 8.97188593361198e-08, 13.320639306506,
                   10.3552349835579, 28.379360693494, "TRUE", 4.99678844227391,
                   1, -0.21733286633807, -2.15561081603155, 1.72094508335541, "Water, Neutral",
                   "Beer, Negative", 19, -2.1, 1, -20.7854242969594, -0.420269944237292,
                   16.5854242969594, "FALSE", 2.43578043259024, 0.00040741668068189,
                   1.48510791997681, 0.364551143384814, 2.6056646965688, "Water, Neutral",
                   "Wine, Negative", 19, 14.35, 0.000248976860416711, 5.24143128571844,
                   5.89133560972902, 23.4585687142816, "FALSE", 2.04357143514151,
                   0.000681887975826525, 1.19533076485938, 0.295094811547108, 2.09556671817166,
                   "Water, Neutral", "Water, Negative", 19, 11.55, 0.000397767985898806,
                   3.90809164468282, 5.65186995736228, 19.1919083553172, "TRUE",
                   3.26744306920967, 0.00264983094672072, 1.70244078631488, 0.352002031252378,
                   3.05287954137738, "Beer, Negative", "Wine, Negative", 19, 16.45,
                   0.00132491547336036, 4.23143985488445, 5.03451771050411, 28.6685601451155,
                   "FALSE", 4.32938247693351, 0.188595268759247, 1.41266363119745,
                   -0.289165924357466, 3.11449318675237, "Beer, Negative", "Water, Negative",
                   19, 13.65, 0.0628650895864158, -2.53966851606586, 3.15287458955769,
                   29.8396685160659, "TRUE", 1.89264504415326, 1, -0.289777155117426,
                   -1.04304119549722, 0.463486885262369, "Wine, Negative", "Water, Negative",
                   19, -2.8, 0.922662837497563, -9.87752111223013, -1.47941105420149,
                   4.27752111223013)
  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_postHocStandardContainer$collection[[2]]$data
  jaspTools::expect_equal_tables(table, refTable)

})

test_that("Post-hoc tests match (pooled errors)", {
  options <- initOptsAnovaRepeatedMeasures()

  options$postHocTerms <- list(list(variable = "Drink"),
                               list(variable = "Imagery"),
                               list(variable = c("Drink", "Imagery")))
  options$postHocEffectSize <- TRUE
  options$postHocCorrectionBonferroni <- TRUE
  options$postHocCorrectionHolm <- TRUE

  options$poolErrorTermFollowup <- TRUE
  options$postHocCi <- TRUE

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures", dataset = "AnovaRepeatedMeasures.csv",
                                    options = options)

  refTable <- list("TRUE", 2.61337279180141, 0.565320794343042, 0.362221443896782,
                   -0.322203183269585, 1.04664607106315, "Beer", "Wine", 38, 3.49999999999999,
                   0.188440264781014, -3.04548944633882, 1.33926549284514, 10.0454894463388,
                   "FALSE", 2.61337279180141, 0.00873013088303192, 0.860707145259498,
                   0.108019449155344, 1.61339484136365, "Beer", "Water", 38, 8.31666666666667,
                   0.00873013088303192, 1.77117722032785, 3.18234990918917, 14.8621561130055,
                   "TRUE", 2.61337279180141, 0.219382129920764, 0.498485701362716,
                   -0.199590871891703, 1.19656227461714, "Wine", "Water", 38, 4.81666666666667,
                   0.146254753280509, -1.72882277967214, 1.84308441634403, 11.3621561130055)

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_postHocStandardContainer$collection[[1]]$data
  jaspTools::expect_equal_tables(table, refTable)


  refTable <-list("TRUE", 1.71496963754459, 7.62555340826258e-09, 1.37299175877066,
                  0.670396659452183, 2.07558685808914, "Positive", "Neutral",
                  38, 13.2666666666667, 2.89922577241315e-09, 8.971330119751,
                  7.73580264992986, 17.5620032135823, "FALSE", 1.71496963754458,
                  1.10774185836497e-17, 2.77875593389389, 1.99539484787656, 3.56211701991122,
                  "Positive", "Negative", 38, 26.85, 1.10774185836497e-17, 22.5546634530843,
                  15.6562538555741, 31.1453365469156, "TRUE", 1.71496963754459,
                  4.34883865861973e-09, 1.40576417512323, 0.956611951019805, 1.85491639922665,
                  "Neutral", "Negative", 38, 13.5833333333333, 2.89922577241315e-09,
                  9.28799678641767, 7.92045120564427, 17.878669880249)

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_postHocStandardContainer$collection[[3]]$data
  jaspTools::expect_equal_tables(table, refTable)


  refTable <- list("TRUE", 3.06258786722021, 1, -0.445014916787476, -1.50992951200853,
                   0.619899678433579, "Beer, Positive", "Wine, Positive", 67.0001287304359,
                   -4.30000000000001, 0.824625255450164, -14.5169752077379, -1.40404134882927,
                   5.91697520773788, "FALSE", 3.06258786722021, 1, 0.377745220063789,
                   -0.679804865526275, 1.43529530565385, "Beer, Positive", "Water, Positive",
                   67.0001287304359, 3.65000000000001, 0.950172562866199, -6.56697520773788,
                   1.19180254028531, 13.8669752077379, "FALSE", 2.34325584459239,
                   0.000293009660554568, 1.1435848443027, 0.1433431880825, 2.1438265005229,
                   "Beer, Positive", "Beer, Neutral", 96.2693955821009, 11.05,
                   0.000146504830277284, 3.33452659612507, 4.71566091491907, 18.7654734038749,
                   "FALSE", 3.32350744762006, 0.211308693316513, 0.972823306465645,
                   -0.266900906542999, 2.21254751947429, "Beer, Positive", "Wine, Neutral",
                   82.6316535775855, 9.39999999999999, 0.0704362311055044, -1.59721324755597,
                   2.82833727564874, 20.397213247556, "FALSE", 3.32350744762006,
                   8.80568662674528e-06, 1.93529742881995, 0.409715528435422, 3.46087932920448,
                   "Beer, Positive", "Water, Neutral", 82.6316535775855, 18.7,
                   5.13665053226808e-06, 7.70278675244403, 5.62658585687568, 29.697213247556,
                   "FALSE", 2.34325584459239, 8.29767861995509e-09, 1.71796456248188,
                   0.50772935137558, 2.92819977358819, "Beer, Positive", "Beer, Negative",
                   96.2693955821009, 16.6, 6.68424111051938e-09, 8.88452659612505,
                   7.08416028847571, 24.3154734038749, "FALSE", 3.32350744762006,
                   3.19971300390688e-14, 3.42040534879676, 2.18858427557457, 4.65222642201895,
                   "Beer, Positive", "Wine, Negative", 82.6316535775854, 33.05,
                   2.84418933680612e-14, 22.052786752444, 9.94431350640327, 44.0472132475559,
                   "FALSE", 3.32350744762006, 1.52526279020821e-12, 3.13062819367934,
                   1.82893799648636, 4.43231839087231, "Beer, Positive", "Water, Negative",
                   82.6316535775855, 30.25, 1.31342073601262e-12, 19.252786752444,
                   9.10183006259302, 41.247213247556, "TRUE", 3.06258786722021,
                   0.417051696818698, 0.822760136851265, -0.303868326258606, 1.94938859996114,
                   "Wine, Positive", "Water, Positive", 67.0001287304359, 7.95000000000002,
                   0.127432462916824, -2.26697520773787, 2.59584388911457, 18.1669752077379,
                   "FALSE", 3.32350744762006, 0.000505451688386, 1.58859976109018,
                   0.180635601431826, 2.99656392074853, "Wine, Positive", "Beer, Neutral",
                   82.6316535775855, 15.35, 0.000238685519515611, 4.35278675244405,
                   4.61861459374555, 26.347213247556, "FALSE", 2.34325584459239,
                   2.46937758318438e-06, 1.41783822325312, 0.322906394249917, 2.51277005225632,
                   "Wine, Positive", "Wine, Neutral", 96.2693955821009, 13.7, 1.5776579003678e-06,
                   5.98452659612507, 5.84656602121188, 21.4154734038749, "FALSE",
                   3.32350744762005, 3.19644183160533e-08, 2.38031234560743, 0.686268083845553,
                   4.0743566073693, "Wine, Positive", "Water, Neutral", 82.6316535775855,
                   23, 2.48612142458192e-08, 12.002786752444, 6.92039971701287,
                   33.997213247556, "FALSE", 3.32350744762006, 5.19878021666089e-07,
                   2.16297947926936, 0.553344410866275, 3.77261454767244, "Wine, Positive",
                   "Beer, Negative", 82.6316535775855, 20.9, 3.61026403934784e-07,
                   9.90278675244403, 6.28853713415517, 31.897213247556, "FALSE",
                   2.34325584459239, 3.39066544010862e-27, 3.86542026558424, 2.78364489877288,
                   4.94719563239559, "Wine, Positive", "Wine, Negative", 96.2693955821009,
                   37.35, 3.39066544010862e-27, 29.6345265961251, 15.9393606490704,
                   45.0654734038749, "FALSE", 3.32350744762005, 4.08936098202442e-15,
                   3.57564311046681, 2.14086462895077, 5.01042159198286, "Wine, Positive",
                   "Water, Negative", 82.6316535775855, 34.55, 3.74858090018905e-15,
                   23.552786752444, 10.3956439227302, 45.547213247556, "TRUE",
                   3.32350744762006, 1, 0.765839624238912, -0.432192582952465,
                   1.96387183143029, "Water, Positive", "Beer, Neutral", 82.6316535775855,
                   7.4, 0.2295816125659, -3.59721324755597, 2.22656338721284, 18.397213247556,
                   "FALSE", 3.32350744762005, 1, 0.595078086401856, -0.575242164605179,
                   1.76539833740889, "Water, Positive", "Wine, Neutral", 82.6316535775855,
                   5.74999999999999, 0.524074945350727, -5.24721324755597, 1.73009992925321,
                   16.7472132475559, "FALSE", 2.34325584459239, 1.82822037928195e-07,
                   1.55755220875616, 0.410260748471228, 2.7048436690411, "Water, Positive",
                   "Water, Neutral", 96.2693955821009, 15.05, 1.32038138503697e-07,
                   7.33452659612505, 6.42268749045538, 22.7654734038749, "FALSE",
                   3.32350744762006, 0.00710816778967533, 1.34021934241809, 0.00720948750754768,
                   2.67322919732864, "Water, Positive", "Beer, Negative", 82.6316535775855,
                   12.95, 0.00276428747376263, 1.95278675244402, 3.89648592762246,
                   23.9472132475559, "FALSE", 3.32350744762005, 4.94431770017114e-12,
                   3.04266012873297, 1.87739405894887, 4.20792619851707, "Water, Positive",
                   "Wine, Negative", 82.6316535775855, 29.4, 4.12026475014262e-12,
                   18.402786752444, 8.84607616000775, 40.3972132475559, "FALSE",
                   2.34325584459239, 6.66991226252057e-18, 2.75288297361555, 1.83935544468237,
                   3.66641050254872, "Water, Positive", "Water, Negative", 96.2693955821009,
                   26.6, 6.48463692189499e-18, 18.8845265961251, 11.3517267273165,
                   34.3154734038749, "TRUE", 3.06258786722021, 1, -0.170761537837056,
                   -1.21304210234721, 0.871519026673097, "Beer, Neutral", "Wine, Neutral",
                   67.0001287304359, -1.65000000000001, 1, -11.8669752077379, -0.538760052457743,
                   8.56697520773788, "FALSE", 3.06258786722021, 0.538381439939072,
                   0.791712584517252, -0.328615669436179, 1.91204083847068, "Beer, Neutral",
                   "Water, Neutral", 67.0001287304359, 7.64999999999999, 0.149550399983076,
                   -2.5669752077379, 2.49788751594043, 17.8669752077379, "FALSE",
                   2.34325584459239, 0.714895488198311, 0.574379718179182, -0.276687012357519,
                   1.42544644871588, "Beer, Neutral", "Beer, Negative", 96.269395582101,
                   5.54999999999999, 0.178723872049578, -2.16547340387495, 2.36849937355663,
                   13.2654734038749, "FALSE", 3.32350744762006, 1.21708122834008e-07,
                   2.27682050449406, 1.1446810293211, 3.40895997966702, "Beer, Neutral",
                   "Wine, Negative", 82.6316535775855, 22, 9.12810921255059e-08,
                   11.002786752444, 6.61951277279491, 32.9972132475559, "FALSE",
                   3.32350744762006, 4.6752081674984e-06, 1.98704334937664, 0.859401431142082,
                   3.11468526761119, "Beer, Neutral", "Water, Negative", 82.6316535775854,
                   19.2, 2.85707165791569e-06, 8.20278675244403, 5.77702932898465,
                   30.197213247556, "TRUE", 3.06258786722021, 0.122628414872502,
                   0.962474122354308, -0.194994185935976, 2.11994243064459, "Wine, Neutral",
                   "Water, Neutral", 67.0001287304359, 9.3, 0.0442824831484034,
                   -0.91697520773789, 3.03664756839817, 19.5169752077379, "FALSE",
                   3.32350744762006, 1, 0.745141256016238, -0.449198983578502,
                   1.93948149561098, "Wine, Neutral", "Beer, Negative", 82.6316535775855,
                   7.19999999999999, 0.232136379173534, -3.79721324755597, 2.16638599836925,
                   18.197213247556, "FALSE", 2.34325584459239, 3.28810752994383e-15,
                   2.44758204233112, 1.65290463197708, 3.24225945268515, "Wine, Neutral",
                   "Wine, Negative", 96.2693955821009, 23.65, 3.10543488939139e-15,
                   15.9345265961251, 10.0927946278585, 31.3654734038749, "FALSE",
                   3.32350744762005, 5.55054933336582e-07, 2.15780488721369, 1.02299342575276,
                   3.29261634867463, "Wine, Neutral", "Water, Negative", 82.6316535775855,
                   20.85, 3.70036622224388e-07, 9.85278675244404, 6.27349278694428,
                   31.847213247556, "TRUE", 3.32350744762006, 1, -0.21733286633807,
                   -1.35001992801137, 0.915354195335229, "Water, Neutral", "Beer, Negative",
                   82.6316535775855, -2.1, 1, -13.097213247556, -0.631862582857698,
                   8.89721324755596, "FALSE", 3.32350744762005, 0.00156701471652037,
                   1.48510791997681, 0.239587156715423, 2.73062868323819, "Water, Neutral",
                   "Wine, Negative", 82.6316535775855, 14.35, 0.000652922798550152,
                   3.35278675244404, 4.3177276495276, 25.347213247556, "FALSE",
                   2.34325584459239, 0.000123837133230091, 1.19533076485938, 0.31608383745125,
                   2.07457769226752, "Water, Neutral", "Water, Negative", 96.2693955821009,
                   11.55, 6.53584869825479e-05, 3.83452659612507, 4.92903923686111,
                   19.2654734038749, "TRUE", 3.06258786722021, 3.80891999797061e-05,
                   1.70244078631488, 0.58416639027461, 2.82071518235515, "Beer, Negative",
                   "Wine, Negative", 67.0001287304359, 16.45, 2.11606666553923e-05,
                   6.23302479226211, 5.37127446238171, 26.6669752077379, "FALSE",
                   3.06258786722021, 0.00116683843484596, 1.41266363119745, 0.341980766799286,
                   2.48334649559562, "Beer, Negative", "Water, Negative", 67.0001287304359,
                   13.65, 0.000518594859931538, 3.43302479226212, 4.45701497942312,
                   23.8669752077379, "TRUE", 3.06258786722021, 1, -0.289777155117425,
                   -1.3394573179511, 0.759903007716253, "Wine, Negative", "Water, Negative",
                   67.0001287304359, -2.79999999999999, 1, -13.0169752077379, -0.914259482958586,
                   7.4169752077379)

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_postHocStandardContainer$collection[[2]]$data
  jaspTools::expect_equal_tables(table, refTable)

})


test_that("Descriptives Match", {
  options <- initOptsAnovaRepeatedMeasures()

  options$descriptives <- TRUE

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures", dataset = "AnovaRepeatedMeasures.csv",
                            options = options)

  refTable <- list("Beer", "Positive", 21.05, 20, 13.0079934938807, 2.90867577031922,
                   0.617956935576279, "Beer", "Neutral", 10, 20, 10.295630140987,
                   2.30217288664427, 1.0295630140987, "Beer", "Negative", 4.45,
                   20, 17.3037111930543, 3.86922744906933, 3.88847442540545, "Wine",
                   "Positive", 25.35, 20, 6.73775692801786, 1.50660825069181, 0.265789227929698,
                   "Wine", "Neutral", 11.65, 20, 6.24310145596511, 1.39599992459659,
                   0.535888536992713, "Wine", "Negative", -12, 20, 6.18146635643918,
                   1.3822178973626, -0.515122196369932, "Water", "Positive", 17.4,
                   20, 7.07404447704126, 1.58180443265212, 0.406554280289727, "Water",
                   "Neutral", 2.35, 20, 6.83855170878193, 1.52914664884837, 2.91002200373699,
                   "Water", "Negative", -9.2, 20, 6.8024763292882, 1.52107994876217,
                   -0.739399601009587)

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_descriptivesContainer$collection$rmAnovaContainer_descriptivesContainer_tableDescriptives$data
  jaspTools::expect_equal_tables(table, refTable)
})

# Error handling
test_that("Analysis handles errors", {

  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
  options[["betweenModelTerms"]] <- list(list(components = "Celebrity"))
  options[["betweenSubjectFactors"]] <- "Celebrity"
  options$betweenSubjectFactors.types <- "nominal"
  options[["repeatedMeasuresCells"]] <- c("Stick Insect", "Kangaroo Testicle", "Fish Eye", "Witchetty Grub")
  options[["repeatedMeasuresFactors"]] <- list(list(
    levels = c("Stick Insect", "Kangaroo Testicle", "Fish Eye", "Witchetty Grub"),
    name = "Animal"
  ))

  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", testExamplePath("Bush Tucker Food.csv"), options)
  expect_identical(results$status, "validationError", label = "Duplicate variables in subject and betweenSubjectFactors")

})


# Mixed Effects
initOptsMixed <- function(){
  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
  options$multivariateModelFollowup <- FALSE
  options$repeatedMeasuresFactors <- list(
    list(name = "Looks", levels = c("Attractive", "Average" , "Ugly")),
    list(name = "Charisma", levels = c("High", "Some", "None"))
  )

  options$repeatedMeasuresCells <- c("att_high", "att_some", "att_none",
                                     "av_high", "av_some", "av_none",
                                     "ug_high", "ug_some", "ug_none")
  options$withinModelTerms <- list(
    list(components = "Looks"),
    list(components = "Charisma"),
    list(components = c("Looks", "Charisma"))
  )

  options$betweenSubjectFactors <- "gender"
  options$betweenSubjectFactors.types <- "nominal"
  options$betweenModelTerms <- list(
    list(components = "gender")
  )
  options
}

test_that("Between Subjects table match", {
  options <- initOptsMixed()
  options$sphericityCorrections <- TRUE
  options$sphericityTests <- TRUE
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                            dataset = "AnovaMixedEffects.csv", options = options)

  refTable <- list("gender", 0.200000000000001, 1, 0.200000000000001, 0.00473545746857648,
                0.945895847556855, TRUE, "Residuals", 760.222222222222, 18, "", "",
                42.2345679012346, TRUE)

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_betweenTable$data
  jaspTools::expect_equal_tables(table, refTable)
})

test_that("Homogeneity tests correct", {
  options <- initOptsMixed()

  options$homogeneityTests <- TRUE

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                            dataset = "AnovaMixedEffects.csv", options = options)

  refTable <- list("att_high", 1.13105200239091, 1, 18, 0.301611198987337, "TRUE",
                "att_some", 0.598562976996908, 1, 18, 0.449169168742317, "FALSE",
                "att_none", 1.94893878806521, 1, 18, 0.179682774529315, "FALSE",
                "av_high", 0.101977401129945, 1, 18, 0.753145830077659, "FALSE",
                "av_some", 1.76314835904338, 1, 18, 0.200826123727507, "FALSE",
                "av_none", 0.00399511707912524, 1, 18, 0.950298338730636, "FALSE",
                "ug_high", 0.00491266375545877, 1, 18, 0.944894541517532, "FALSE",
                "ug_some", 0.123626373626372, 1, 18, 0.729216564281406, "FALSE",
                "ug_none", 0.0819838056680181, 1, 18, 0.777896246470082, "FALSE")

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_assumptionsContainer$collection$rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable$data
  jaspTools::expect_equal_tables(table, refTable)
})



test_that("Contrast table match", {
  options <- initOptsMixed()
  options$poolErrorTermFollowup <- TRUE

  options$contrasts <- list(list(contrast = "repeated", variable = "Looks"),
                            list(contrast = "difference", variable = "Charisma"))

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                            dataset = "AnovaMixedEffects.csv",
                            options = options)

  # Difference contrast
  refTable <- list("Some - High", 1.08612650363252, 36, -12.8, 6.48261408516436e-14,
                   -11.7849992217212, "None - High, Some", 0.940613143869335, 36,
                   -21.4, 5.89263452901201e-23, -22.7511173317952)
  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_contrastContainer$collection[[1]]$collection[[1]]$data
  jaspTools::expect_equal_tables(table, refTable)

  # Repeated contrast
  refTable <- list("Attractive - Average", 14.31667, 0.9040603, 15.83596, 36,
                   8.431449e-18, "Average - Ugly", 11.96667, 0.9040603, 36,
                   13.23658, 2.1268e-15)
  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_contrastContainer$collection[[2]]$collection[[1]]$data
  jaspTools::expect_equal_tables(table, refTable)
})

# https://github.com/jasp-stats/jasp-issues/issues/4488
test_that("Custom contrast Cohen's d is invariant to the scale of the weights", {
  options <- initOptsMixed()
  options$poolErrorTermFollowup <- TRUE
  options$contrastCi <- TRUE
  options$contrastEffectSize <- TRUE
  options$contrasts <- list(list(contrast = "custom", variable = "Looks"))

  # two weightings of the same hypothesis, the second exactly half the first
  levelNames <- c("Attractive", "Average", "Ugly")
  options$customContrasts <- list(list(
    value = "Looks",
    values = list(
      list(isContrast = FALSE, levels = levelNames, name = "Looks",      values = levelNames),
      list(isContrast = TRUE,  levels = levelNames, name = "Contrast 1", values = c(1, 1, -2)),
      list(isContrast = TRUE,  levels = levelNames, name = "Contrast 2", values = c(0.5, 0.5, -1))
    )))

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                    dataset = "AnovaMixedEffects.csv",
                                    options = options)
  collection <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_contrastContainer$collection[[1]]$collection
  table <- collection[[grep("contrastTable", names(collection))]]$data

  # the estimate stays on the scale the user specified, the standardized effect size does not
  expect_equal(table[[1]][["estimate"]], 2 * table[[2]][["estimate"]])
  expect_equal(table[[1]][["t.ratio"]],  table[[2]][["t.ratio"]])
  for (column in c("cohenD", "cohenD_LowerCI", "cohenD_UpperCI"))
    expect_equal(table[[1]][[column]], table[[2]][[column]], label = column)

  expect_equal(unname(unlist(table[[1]][c("cohenD", "cohenD_LowerCI", "cohenD_UpperCI")])), tolerance = 1e-6,
               c(3.47404865014088, 2.27663565308223, 4.67146164719954))
})

test_that("Descriptives Plots match", {
  options <- initOptsMixed()
  options$sphericityCorrections <- TRUE
  options$sphericityTests <- TRUE
  options$descriptivePlotHorizontalAxis <- "Charisma"
  options$descriptivePlotSeparateLines <- "gender"
  options$descriptivePlotErrorBar <- TRUE
  options$applyMoreyCorrectionErrorBars <- TRUE

  options$descriptivePlotErrorBarPooled <- FALSE
  options$descriptivePlotErrorBarType <- "ci"
  results <- jaspTools::runAnalysis(
    name    = "AnovaRepeatedMeasures",
    dataset = "AnovaMixedEffects.csv",
    options = options)
  descPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(descPlot, "mixedRMANOVA1")

  options$descriptivePlotErrorBarPooled <- TRUE
  options$descriptivePlotErrorBarType <- "ci"
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                            dataset = "AnovaMixedEffects.csv", options = options)
  descPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(descPlot, "mixedRMANOVA2")

  options$descriptivePlotErrorBarPooled <- FALSE
  options$descriptivePlotErrorBarType <- "se"
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                            dataset = "AnovaMixedEffects.csv", options = options)
  descPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(descPlot, "mixedRMANOVA3")

  options$descriptivePlotErrorBarPooled <- TRUE
  options$descriptivePlotErrorBarType <- "se"
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                            dataset = "AnovaMixedEffects.csv", options = options)
  descPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(descPlot, "mixedRMANOVA4")

})

test_that("Bar Plots match", {
  options <- initOptsMixed()
  options$sphericityCorrections <- TRUE
  options$sphericityTests <- TRUE
  options$barPlotHorizontalAxis <- "Charisma"
  options$barPlotSeparatePlots <- "gender"
  options$barPlotHorizontalZeroFix <- TRUE
  options$barPlotErrorBars <- TRUE
  options$barPlotCiInterval <- 0.95

  options$usePooledStandErrorCITwo <- FALSE
  options$barPlotErrorBarType <- "ci"
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                    dataset = "AnovaMixedEffects.csv", options = options)
  barPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(barPlot, "mixedRMANOVA1Bar")

  options$usePooledStandErrorCITwo <- TRUE
  options$barPlotErrorBarType <- "ci"
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                    dataset = "AnovaMixedEffects.csv", options = options)
  barPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(barPlot, "mixedRMANOVA2Bar")

  options$usePooledStandErrorCITwo <- FALSE
  options$barPlotErrorBarType <- "se"
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                    dataset = "AnovaMixedEffects.csv", options = options)
  barPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(barPlot, "mixedRMANOVA3Bar")

  options$usePooledStandErrorCITwo <- TRUE
  options$barPlotErrorBarType <- "se"
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                    dataset = "AnovaMixedEffects.csv", options = options)
  barPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(barPlot, "mixedRMANOVA4Bar")

})

test_that("Raincloud Plots match", {
  options <- initOptsMixed()
  options$sphericityCorrections <- TRUE
  options$sphericityTests <- TRUE
  options$rainCloudHorizontalAxis <- "Charisma"
  options$rainCloudSeparatePlots <- "gender"
  set.seed(1)
  results <- jaspTools::runAnalysis(
    name    = "AnovaRepeatedMeasures",
    dataset = "AnovaMixedEffects.csv",
    options = options)
  testPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "raincloud-plots")
})

test_that("Raincloud Plots match for between subjects", {
  options <- initOptsMixed()
  options$sphericityCorrections <- TRUE
  options$sphericityTests <- TRUE
  options$rainCloudHorizontalAxis <- "gender"
  options$rainCloudSeparatePlots <- "Charisma"
  set.seed(1)
  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                                    dataset = "AnovaMixedEffects.csv", options = options)
  testPlot <-  results$state$figures[[1]]$obj
  jaspTools::expect_equal_plots(testPlot, "raincloud-plots-between-subjects")
})


test_that("Effect Size Calculation correct", {
  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")

  options$repeatedMeasuresFactors <- list(
    list(name = "Animal", levels = c("Stick", "Kangaroo", "Fish", "Grub"))
    )
  options$repeatedMeasuresCells <- c("Stick Insect", "Kangaroo Testicle",
                                     "Fish Eye", "Witchetty Grub")

  options$withinModelTerms <- list(
    list(components = "Animal")
  )

  options$effectSizeEstimates <- TRUE
  options$effectSizeEtaSquared <- TRUE
  options$effectSizePartialEtaSquared <- TRUE
  options$effectSizeOmegaSquared <- TRUE
  options$effectSizePartialOmegaSquared <- TRUE

  options$effectSizeGeneralEtaSquared <- TRUE

  results <- jaspTools::runAnalysis(name = "AnovaRepeatedMeasures",
                            dataset = "AnovaRepeatedMeasuresOneWay.csv",
                            options = options)

  refTable <- list(1, 1, 1, 1, 1, 1, "TRUE", 3.79380603096984, 27.7083333333333,
                   83.1249999999999, "Animal", 0.327424913835549, 0.327424913835549,
                   3, 0.238785176929507, 0.0255702968630395, 0.351479915433404,
                   0.238785176929507, "TRUE", "", 7.30357142857143, 153.375, "Residuals",
                   "", "", 21, "", "", "")

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_withinAnovaTable$data
  jaspTools::expect_equal_tables(table, refTable)
})


test_that("Effect sizes are assigned to their own terms when 2-level and 3-level factors are mixed", {
  # effectsize orders the terms of such designs differently from afex,
  # see https://github.com/jasp-stats/jasp-issues/issues/4704
  set.seed(4704)
  n         <- 30
  cells     <- expand.grid(C = c("c1", "c2"), B = c("b1", "b2", "b3"), A = c("a1", "a2"), stringsAsFactors = FALSE)
  cellNames <- paste0(cells$A, cells$B, cells$C)
  shift     <- 0.8 * (cells$A == "a2") + 0.4 * (cells$B == "b3") + 0.6 * (cells$A == "a2" & cells$C == "c2")
  values    <- matrix(rnorm(n * nrow(cells)), n) + rnorm(n) + rep(shift, each = n)
  dataset   <- as.data.frame(values)
  colnames(dataset) <- cellNames

  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
  options$repeatedMeasuresFactors <- list(
    list(name = "A", levels = c("a1", "a2")),
    list(name = "B", levels = c("b1", "b2", "b3")),
    list(name = "C", levels = c("c1", "c2"))
  )
  options$repeatedMeasuresCells <- cellNames
  options$withinModelTerms <- list(
    list(components = "A"), list(components = "B"), list(components = "C"),
    list(components = c("A", "B")), list(components = c("A", "C")), list(components = c("B", "C")),
    list(components = c("A", "B", "C"))
  )
  options$effectSizeEstimates           <- TRUE
  options$effectSizeEtaSquared          <- TRUE
  options$effectSizePartialEtaSquared   <- TRUE
  options$effectSizeGeneralEtaSquared   <- TRUE
  options$effectSizeOmegaSquared        <- TRUE
  options$effectSizePartialOmegaSquared <- TRUE

  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", dataset, options)
  table   <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_withinAnovaTable$data

  isEffect  <- vapply(table, function(row) row[["case"]] != "Residuals", logical(1))
  effects   <- table[isEffect]
  residuals <- table[which(isEffect) + 1] # each effect row is followed by its residual row
  terms     <- gsub(" ✻ ", ":", vapply(effects, `[[`, character(1), "case"))
  getCol    <- function(rows, col) vapply(rows, `[[`, numeric(1), col)

  # partial eta squared from the table's own sums of squares
  ssEffect <- getCol(effects, "Sum Sq")
  expect_equal(getCol(effects, "partialEta"), ssEffect / (ssEffect + getCol(residuals, "Sum Sq")))

  # all effect sizes match the reference output for the same term, matched by name
  long <- data.frame(
    id = factor(rep(seq_len(n), nrow(cells))),
    A  = rep(cells$A, each = n),
    B  = rep(cells$B, each = n),
    C  = rep(cells$C, each = n),
    y  = c(values)
  )
  fit       <- afex::aov_car(y ~ A * B * C + Error(id / (A * B * C)), data = long, type = 3)
  eta       <- effectsize::eta_squared(fit,   partial = FALSE, alternative = "two.sided")
  omega    <- effectsize::omega_squared(fit, partial = FALSE, alternative = "two.sided")
  partOmega <- effectsize::omega_squared(fit, partial = TRUE,  alternative = "two.sided")

  expect_equal(getCol(effects, "eta"),            eta[["Eta2"]][match(terms, eta[["Parameter"]])])
  expect_equal(getCol(effects, "omega"),          pmax(omega[["Omega2"]][match(terms, omega[["Parameter"]])], 0))
  expect_equal(getCol(effects, "partialOmega"),   partOmega[["Omega2_partial"]][match(terms, partOmega[["Parameter"]])])
  expect_equal(getCol(effects, "genEta"),         fit[["anova_table"]][terms, "ges"])
})

test_that("Simple Effects table match", {
  options <- initOptsMixed()

  options$betweenSubjectFactors <- "gender"
  options$betweenSubjectFactors.types <- "nominal"
  options$betweenModelTerms <- list(
    list(components = "gender")
  )

  options$simpleMainEffectFactor <- "Looks"
  options$simpleMainEffectModeratorFactorOne <- "gender"
  options$simpleMainEffectModeratorFactorTwo <- "Charisma"
  options$simpleEffectSizeEstimates <- TRUE
  options$simpleEffectSizePartialEtaSquared <- TRUE
  options$simpleEffectSizePartialOmegaSquared <- TRUE
  # asked for, but RM ANOVA gives no CIs for simple effects (no established method for within-subjects designs)
  options$simpleEffectSizeCi <- TRUE

  results <- jaspTools::runAnalysis(name    = "AnovaRepeatedMeasures",
                                    dataset = "AnovaMixedEffects.csv",
                                    options = options)

  refTable <- list("TRUE", 2, 0.639629588307483, 21.2333333333332, 42.4666666666665, "Female",
                   "High", 0.53906293364106, 0.0663541666666664, 0, "FALSE", 2, 105.034770010866,
                   3222.23333333334, 6444.46666666667, "Female", "Some", 1.18808350406329e-10,
                   0.921076703191996, 0.908324782081425, "FALSE", 2, 10.1696750902527,
                   93.8999999999998, 187.8, "Female", "None", 0.00110828081856391,
                   0.530508474576271, 0.466183353216481, "TRUE", 2, 82.5850891410048,
                   2830.83333333333, 5661.66666666666, "Male", "High", 8.54593593608348e-10,
                   0.90173072839244, 0.885975024860736, "FALSE", 2, 121.267591674926,
                   4078.63333333333, 8157.26666666666, "Male", "Some", 3.58637028279499e-11,
                   0.930911442483262, 0.919704875913737, "FALSE", 2, 292.566765578635, 5477.5,
                   10955, "Male", "None", 1.87815435905327e-14, 0.970155862557563,
                   0.965239472869892)

  table <- results[["results"]]$rmAnovaContainer$collection$rmAnovaContainer_simpleEffectsContainer$collection[[1]]$data
  jaspTools::expect_equal_tables(table, refTable)
  expect_false(any(c("partialEtaLow", "partialEtaHigh", "partialOmegaLow", "partialOmegaHigh") %in% names(table[[1]])))
})

# test model without interaction effect
options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
options$contrasts <- list(list(contrast = "none", variable = "Drink"))
options$customContrasts <- list()
options$descriptivePlotYAxisLabel <- "Alcohol Attitudes"
options$simpleMainEffectModeratorFactorOne <- "Drink"
options$descriptivePlotErrorBar <- TRUE
options$descriptivePlotHorizontalAxis <- "Drink"
options$descriptivePlotSeparateLines <- "Imagery"
options$poolErrorTermFollowup <- FALSE
options$postHocCorrectionBonferroni <- TRUE
options$postHocCorrectionHolm <- FALSE
options$repeatedMeasuresCells <- c("beerpos", "beerneut", "beerneg", "winepos", "wineneut", "wineneg", "waterpos", "waterneu", "waterneg")
options$repeatedMeasuresFactors <- list(list(levels = c("Beer", "Wine", "Water"), name = "Drink"),
    list(levels = c("Positive", "Neutral", "Negative"), name = "Imagery"))
options$simpleMainEffectFactor <- "Imagery"
options$sphericityCorrectionGreenhouseGeisser <- TRUE
options$sphericityCorrectionHuynhFeldt <- TRUE
options$sphericityTests <- TRUE
options$withinModelTerms <- list(list(components = "Drink"))
set.seed(1)
results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", testExamplePath("Alcohol Attitudes.csv"), options)


test_that("Test of Sphericity table results match", {
  errorMessage <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer"]][["collection"]][["rmAnovaContainer_simpleEffectsContainer_simpleEffectsTable"]][["error"]][["errorMessage"]]
  testthat::expect_equal(object = errorMessage, expected = "Moderator factors must also appear in the model terms!")
})

# test model without interaction effect
options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
options$withinModelTerms <- list(list(components = "Drink"), list(components = "Imagery"))
options$sphericityCorrectionGreenhouseGeisser <- TRUE
options$sphericityCorrectionHuynhFeldt <- TRUE
options$postHocPooledError <- FALSE
options$postHocCorrectionHolm <- FALSE
options$postHocCorrectionBonferroni <- TRUE
options$descriptivePlotYAxisLabel <- "Alcohol Attitudes"
options$descriptivePlotErrorBar <- TRUE
options$contrasts <- list(list(contrast = "none", variable = "Drink"), list(contrast = "none", variable = "Imagery"))
options$customContrasts <- list()
options$repeatedMeasuresCells <- c("beerpos", "beerneut", "beerneg", "winepos", "wineneut", "wineneg", "waterpos", "waterneu", "waterneg")
options$repeatedMeasuresFactors <- list(list(levels = c("Beer", "Wine", "Water"), name = "Drink"), list(levels = c("Positive", "Neutral", "Negative"), name = "Imagery"))
set.seed(1)
results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", "AnovaRepeatedMeasures.csv", options)


test_that("No interaction: Between Subjects Effects table results match", {
	table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_betweenTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("TRUE", "", 101.058187134503, "", 1920.10555555556, "Residuals",
			 19))
})

test_that("No interaction: Within Subjects Effects table results match", {
	table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_withinAnovaTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 1, 1, 1, 1, 1, "TRUE", 5.10598105687077, 1046.17222222222,
			 2092.34444444444, "Drink", "None", 2, 0.0108629307294978, "FALSE",
			 5.10598105687077, 1812.76427443316, 2092.34444444444, "Drink",
			 "Greenhouse-Geisser", 1.15422864073086, 0.0297686804863521,
			 "FALSE", 5.10598105687077, 1770.93939197604, 2092.34444444444,
			 "Drink", "Huynh-Feldt", 1.18148845405137, 0.028813909529067,
			 "TRUE", "", 204.891520467836, 7785.87777777778, "Residuals",
			 "None", 38, "", 0, "", 355.027614525487, 7785.87777777778, "Residuals",
			 "Greenhouse-Geisser", 21.9303441738863, "", 0, "", 346.836263638895,
			 7785.87777777778, "Residuals", "Huynh-Feldt", 22.4482806269761,
			 "", 1, 1, 1, 1, 1, 1, "TRUE", 122.564824909945, 10814.3388888889,
			 21628.6777777778, "Imagery", "None", 2, 2.68019659683571e-17,
			 "FALSE", 122.564824909945, 14468.4903478118, 21628.6777777778,
			 "Imagery", "Greenhouse-Geisser", 1.49488144635967, 1.75728558571484e-13,
			 "FALSE", 122.564824909945, 13571.4963320567, 21628.6777777778,
			 "Imagery", "Huynh-Feldt", 1.59368408969683, 3.14280380271786e-14,
			 "TRUE", "", 88.2336257309941, 3352.87777777778, "Residuals",
			 "None", 38, "", 0, "", 118.047656482539, 3352.87777777778, "Residuals",
			 "Greenhouse-Geisser", 28.4027474808338, "", 0, "", 110.729129193702,
			 3352.87777777778, "Residuals", "Huynh-Feldt", 30.2799977042398,
			 ""))
})


# Ordinal restrictions ----
options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
options$betweenModelTerms <- list(list(components = "facGender"), list(components = "facExperim"),
                                  list(components = c("facGender", "facExperim")))
options$betweenSubjectFactors <- c("facGender", "facExperim")
options$betweenSubjectFactors.types <- rep("nominal", length(options$betweenSubjectFactors))
options$contrasts <- list(list(contrast = "none", variable = "fac1"), list(contrast = "none",
                                                                           variable = "fac2"), list(contrast = "none", variable = c("fac1",
                                                                                                                                    "fac2")), list(contrast = "none", variable = "facGender"), list(
                                                                                                                                      contrast = "none", variable = "facExperim"), list(contrast = "none",
                                                                                                                                                                                        variable = c("facGender", "facExperim")), list(contrast = "none",
                                                                                                                                                                                                                                       variable = c("facGender", "fac1")), list(contrast = "none",
                                                                                                                                                                                                                                                                                variable = c("facGender", "fac2")), list(contrast = "none",
                                                                                                                                                                                                                                                                                                                         variable = c("facGender", "fac1", "fac2")), list(contrast = "none",
                                                                                                                                                                                                                                                                                                                                                                          variable = c("facExperim", "fac1")), list(contrast = "none",
                                                                                                                                                                                                                                                                                                                                                                                                                    variable = c("facExperim", "fac2")), list(contrast = "none",
                                                                                                                                                                                                                                                                                                                                                                                                                                                              variable = c("facExperim", "fac1", "fac2")), list(contrast = "none",
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                variable = c("facGender", "facExperim", "fac1")), list(contrast = "none",
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       variable = c("facGender", "facExperim", "fac2")), list(contrast = "none",
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              variable = c("facGender", "facExperim", "fac1", "fac2")))
options$customContrasts <- list()
options$repeatedMeasuresCells <- c("contNormal", "contGamma", "contcor1", "contcor2")
options$repeatedMeasuresFactors <- list(list(levels = c("l1", "l2"), name = "fac1"), list(levels = c("a",
                                                                                                     "b"), name = "fac2"))
options$restrictedBootstrap <- TRUE
options$restrictedBootstrapCiLevel <- 0.95
options$restrictedBootstrapSamples <- 100
options$restrictedInterceptInclusion <- TRUE
options$restrictedInformedHypothesisTestForAllModels <- FALSE
options$restrictedMarginalMeanForAllModels <- TRUE
options$restrictedModelComparison <- "complement"
options$restrictedModelComparisonCoefficients <- FALSE
options$restrictedModelComparisonCoefficientsHighlight <- TRUE
options$restrictedModelComparisonMatrix <- FALSE
options$restrictedModelComparisonReference <- "complement"
options$restrictedModelComparisonWeights <- TRUE
options$restrictedMarginalMeanTerms <- list(list(variable = c("fac1", "fac2")),
                                            list(variable = c("facGender", "facExperim")))
options$restrictedAvailableCoefficients <- TRUE
options$restrictedModelSummaryForAllModels <- TRUE
options$restrictedModels <- list(list(informedHypothesisTest = FALSE, marginalMean = TRUE,
                                      name = "Model 1", summary = TRUE, syntax = "contNormal..Intercept. < 0\ncontcor2.facGenderm.facExperimexperimental > 0"))
options$restrictedHeterogeneityCorrection <- "none"
options$multivariateModelFollowup <- FALSE
options$withinModelTerms <- list(list(components = "fac1"), list(components = "fac2"), list(
  components = c("fac1", "fac2")))
set.seed(1)
results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", "test.csv", options)


test_that("Ordinal restrictions: Within factor marginal means table results match", {
  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer_fac1_fac2"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.10174607707712, "l1", "a", -0.36559785492336, -0.186216610058077,
                                      0.0576204452018347, 0.111319686473896, "l2", "a", -0.142829573584743,
                                      0.0507768280894217, 0.263374992935043, 0.164030137949221, "l1",
                                      "b", 1.74550178478393, 2.01537014292927, 2.35255416959678, 0.109109648438443,
                                      "l2", "b", -0.136729357281772, 0.0674808600572698, 0.297562266454338
                                     ))
})

test_that("Ordinal restrictions: Between factor marginal means table results match", {
  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_marginalMeansContainer_facGender_facExperim"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.116165724563142, "control", "f", 0.198590333524831, 0.397028293312305,
                                      0.622443814003087, 0.135654881901726, "control", "m", 0.416524645834576,
                                      0.645689402530846, 0.944765755166742, 0.114490210749433, "experimental",
                                      "f", 0.191174098870936, 0.448961772167761, 0.653959078818905,
                                      0.104065822473586, "experimental", "m", 0.308411006916221, 0.515369328566685,
                                      0.700591199674074))
})

test_that("Ordinal restrictions: Coefficients table results match", {
  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_coefficientsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("contNormal..Intercept.", -0.473587434992692, -0.773725213850845,
                                      0.194245412762385, -0.108762649063828, "contNormal:facGenderm",
                                      0.609592864174222, -0.11632825395532, 0.409690190323354, 1.31958543806758,
                                      "contNormal:facExperimexperimental", 0.151900115757125, -0.366305789829879,
                                      0.280402340303191, 0.663618532620171, "contNormal:facGenderm:facExperimexperimental",
                                      -0.232242091332783, -1.19261935185656, 0.479527376757302, 0.543060118417655,
                                      "contGamma..Intercept.", 1.62250222923342, 1.1613366187536,
                                      0.252918623839982, 2.08882703292397, "contGamma:facGenderm",
                                      0.648553679604649, -0.118061605576428, 0.49485755475919, 1.64026607947158,
                                      "contGamma:facExperimexperimental", 0.461873634453947, -0.202535643277262,
                                      0.341954898961813, 1.12267895511994, "contGamma:facGenderm:facExperimexperimental",
                                      -0.565019988510317, -1.70981962039672, 0.592456017944014, 0.47147529050111,
                                      "contcor1..Intercept.", 0.178683998301454, -0.179496186465744,
                                      0.180144570373124, 0.584534000246159, "contcor1:facGenderm",
                                      -0.0686673273167485, -0.483325734814359, 0.220717952581216,
                                      0.310465364406461, "contcor1:facExperimexperimental", -0.218978132060034,
                                      -0.685296507710935, 0.254904469845499, 0.241543306267178, "contcor1:facGenderm:facExperimexperimental",
                                      0.113280964513862, -0.456600509103671, 0.283028254242093, 0.579675318304643,
                                      "contcor2..Intercept.", 0.28449908179345, -0.153825728332395,
                                      0.218250561208284, 0.658988381885371, "contcor2:facGenderm",
                                      -0.223044699583277, -0.492628733626278, 0.191468157698398, 0.174137550665596,
                                      "contcor2:facExperimexperimental", -0.238120659291368, -0.639431202378001,
                                      0.222102825841685, 0.14225274485936, "contcor2:facGenderm:facExperimexperimental",
                                      0, 0, 0.0462805966811109, 0.106936601344776))
})

test_that("Ordinal restrictions: Restriction Matrix table results match", {
  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_Model 1_modelSummaryContainer_restrictionMatrix"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                                      0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0))
})

test_that("Ordinal restrictions: Model Comparison Table results match", {
  table <- results[["results"]][["rmAnovaContainer"]][["collection"]][["rmAnovaContainer_ordinalRestrictions"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_modelComparison"]][["collection"]][["rmAnovaContainer_ordinalRestrictions_modelComparison_comparisonTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(11.3366660265192, 0.40026163109109, 9.32382290342565, "Model 1",
                                      14.9921559166853, 0.667393736737698, 10.5279158319605, 0.59973836890891,
                                      10.2438861673345, "Complement", 15.5078440833148, 1))
})

test_that("Pooled simple effects use the separate error terms pooled over the moderator levels", {
  # with random subject slopes for A the subject x A variance is not zero, so a wrong error term changes the tests
  set.seed(2614)
  n       <- 24
  group   <- rep(c("ctrl", "treat"), each = n / 2)
  subject <- rnorm(n)
  slopeA  <- rnorm(n, sd = 0.6)
  cells   <- c("a1b1", "a1b2", "a2b1", "a2b2", "a3b1", "a3b2")
  dataset <- data.frame(group = group)
  for (cell in cells)
    dataset[[cell]] <- round(subject + slopeA * as.numeric(substr(cell, 2, 2)) + 0.4 * (group == "treat") * grepl("a3", cell) + rnorm(n, sd = 0.7), 3)

  long <- data.frame(id = factor(rep(seq_len(n), length(cells))), group = factor(rep(group, length(cells))),
                     A = factor(rep(substr(cells, 1, 2), each = n)), B = factor(rep(substr(cells, 3, 4), each = n)),
                     y = unlist(dataset[cells], use.names = FALSE))
  strata <- summary(stats::aov(y ~ group * A * B + Error(id / (A * B)), data = long))
  # pooled error mean square with Satterthwaite df (Howell, 2002, section 14.7)
  pooled <- function(...) {
    parts <- do.call(rbind, lapply(c(...), function(stratum) strata[[stratum]][[1]]["Residuals", c("Sum Sq", "Df")]))
    c(meanSq = sum(parts[["Sum Sq"]]) / sum(parts[["Df"]]),
      df     = sum(parts[["Sum Sq"]])^2 / sum(parts[["Sum Sq"]]^2 / parts[["Df"]]))
  }
  # mean square of a simple effect in the separate analysis at one moderator level
  separateMeanSq <- function(formula, subset, stratum, term)
    summary(stats::aov(formula, data = long[subset, ]))[[stratum]][[1]][term, "Mean Sq"]

  simpleEffects <- function(factor, moderatorOne, moderatorTwo = "") {
    options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
    options$repeatedMeasuresFactors     <- list(list(name = "A", levels = c("a1", "a2", "a3")), list(name = "B", levels = c("b1", "b2")))
    options$repeatedMeasuresCells       <- cells
    options$withinModelTerms            <- list(list(components = "A"), list(components = "B"), list(components = c("A", "B")))
    options$betweenSubjectFactors       <- "group"
    options$betweenSubjectFactors.types <- "nominal"
    options$betweenModelTerms           <- list(list(components = "group"))
    options$simpleMainEffectFactor             <- factor
    options$simpleMainEffectModeratorFactorOne <- moderatorOne
    options$simpleMainEffectModeratorFactorTwo <- moderatorTwo
    options$simpleMainEffectErrorTermPooled    <- TRUE
    results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", dataset, options)
    results$results$rmAnovaContainer$collection$rmAnovaContainer_simpleEffectsContainer$collection$rmAnovaContainer_simpleEffectsContainer_simpleEffectsTable$data
  }

  checkRows <- function(rows, meanSq, error, label) {
    column <- function(name) unname(vapply(rows, function(row) as.numeric(row[[name]]), numeric(1)))
    meanSq <- unname(meanSq)
    expect_equal(column("MeanSq"), meanSq, label = paste(label, "mean square"))
    expect_equal(column("F"), meanSq / error[["meanSq"]], label = paste(label, "F"))
    expect_equal(column("p"), stats::pf(meanSq / error[["meanSq"]], column("Df"), error[["df"]], lower.tail = FALSE),
                 label = paste(label, "p"))
  }

  # between factor at a within moderator: within-cell error (SS_S/G + SS_AxS/G) / (df_S/G + df_AxS/G)
  checkRows(simpleEffects("group", "A"),
            vapply(c("a1", "a2", "a3"), function(a) separateMeanSq(y ~ group * B + Error(id / B), long$A == a, "Error: id", "group"), numeric(1)),
            pooled("Error: id", "Error: id:A"), "group at A")

  # between factor at all within cells: pooled over every within error term
  levelsAB <- expand.grid(B = c("b1", "b2"), A = c("a1", "a2", "a3"), stringsAsFactors = FALSE)
  checkRows(simpleEffects("group", "A", "B"),
            mapply(function(a, b) stats::anova(stats::lm(y ~ group, data = long[long$A == a & long$B == b, ]))["group", "Mean Sq"],
                   levelsAB$A, levelsAB$B, USE.NAMES = FALSE),
            pooled("Error: id", "Error: id:A", "Error: id:B", "Error: id:A:B"), "group at A and B")

  # within factor at a within moderator: (SS_AxS/G + SS_AxBxS/G) / (df_AxS/G + df_AxBxS/G)
  checkRows(simpleEffects("A", "B"),
            vapply(c("b1", "b2"), function(b) separateMeanSq(y ~ group * A + Error(id / A), long$B == b, "Error: id:A", "A"), numeric(1)),
            pooled("Error: id:A", "Error: id:A:B"), "A at B")

  # within factor at a between moderator: the full-model error term of A
  checkRows(simpleEffects("A", "group"),
            vapply(c("ctrl", "treat"), function(g) separateMeanSq(y ~ A * B + Error(id / (A * B)), long$group == g, "Error: id:A", "A"), numeric(1)),
            pooled("Error: id:A"), "A at group")
})

test_that("Conover's post hoc tests give the Friedman design error when the RM factor is crossed with another RM factor", {
  set.seed(2615)
  cells   <- c("a1b1", "a1b2", "a2b1", "a2b2", "a3b1", "a3b2")
  dataset <- as.data.frame(matrix(round(rnorm(20 * length(cells)), 3), 20, dimnames = list(NULL, cells)))

  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
  options$repeatedMeasuresFactors <- list(list(name = "A", levels = c("a1", "a2", "a3")), list(name = "B", levels = c("b1", "b2")))
  options$repeatedMeasuresCells   <- cells
  options$withinModelTerms        <- list(list(components = "A"), list(components = "B"), list(components = c("A", "B")))
  options$friedmanWithinFactor    <- "A"
  options$conoverTest             <- TRUE
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", dataset, options)

  nonparametrics <- results$results$rmAnovaContainer$collection$rmAnovaContainer_nonparametricContainer$collection
  message <- "Not an unreplicated complete block design. The Friedman test is only available as an alternative to one-way RM ANOVA."
  expect_identical(nonparametrics$rmAnovaContainer_nonparametricContainer_friedmanTable$error$errorMessage, message)
  conover <- nonparametrics$rmAnovaContainer_nonparametricContainer_conoverContainer$collection$rmAnovaContainer_nonparametricContainer_conoverContainer_A
  expect_identical(conover$error$errorMessage, message)
  expect_length(conover$data, 0)
})

test_that("Friedman and Conover note that they ignore between subjects factors and covariates", {
  set.seed(2616)
  cells   <- c("a1", "a2", "a3")
  dataset <- as.data.frame(matrix(round(rnorm(20 * length(cells)), 3), 20, dimnames = list(NULL, cells)))
  dataset$group <- rep(c("g1", "g2"), each = 10)
  dataset$age   <- round(rnorm(20, 40, 10), 1)

  runNonparametrics <- function(between = NULL, covariate = NULL) {
    options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
    options$repeatedMeasuresFactors <- list(list(name = "A", levels = c("a1", "a2", "a3")))
    options$repeatedMeasuresCells   <- cells
    options$withinModelTerms        <- list(list(components = "A"))
    if (!is.null(between)) {
      options$betweenSubjectFactors       <- between
      options$betweenSubjectFactors.types <- "nominal"
    }
    if (!is.null(covariate)) {
      options$covariates       <- covariate
      options$covariates.types <- "scale"
    }
    options$betweenModelTerms    <- lapply(c(between, covariate), function(x) list(components = x))
    options$friedmanWithinFactor <- "A"
    options$conoverTest          <- TRUE
    results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", dataset, options)
    results$results$rmAnovaContainer$collection$rmAnovaContainer_nonparametricContainer$collection
  }
  footnotes <- function(table) vapply(table$footnotes, `[[`, character(1), "text")
  note      <- "Tests are conducted over all subjects, without accounting for between subjects factors or covariates."

  # the groups and the covariate do not change the tests, which rank within subjects over all subjects
  for (design in list(list(between = "group"), list(covariate = "age"))) {
    nonparametrics <- do.call(runNonparametrics, design)
    friedman <- nonparametrics$rmAnovaContainer_nonparametricContainer_friedmanTable
    conover  <- nonparametrics$rmAnovaContainer_nonparametricContainer_conoverContainer$collection$rmAnovaContainer_nonparametricContainer_conoverContainer_A
    expect_true(note %in% footnotes(friedman))
    expect_true(note %in% footnotes(conover))
    expect_equal(friedman$data[[1]]$chiSqr, unname(friedman.test(as.matrix(dataset[cells]))$statistic))
  }

  nonparametrics <- runNonparametrics()
  expect_false(note %in% footnotes(nonparametrics$rmAnovaContainer_nonparametricContainer_friedmanTable))
})

# The tests below check results against independent references (stats, afex, effectsize, emmeans, textbook
# formulas) instead of against stored output, so a bug cannot be locked in as the expected value.

# 2 (between: group, unbalanced 10/14) x 3 (within: A) x 2 (within: B) design, plus a covariate
rmCoverageData <- function() {
  set.seed(2611)
  n       <- 24
  group   <- rep(c("ctrl", "treat"), c(10, 14))
  subject <- rnorm(n)
  means   <- c(a1b1 = 0, a1b2 = 0.3, a2b1 = 0.5, a2b2 = 0.6, a3b1 = 1, a3b2 = 1.6)
  wide    <- data.frame(group = group, cov = round(rnorm(n), 3))
  for (cell in names(means))
    wide[[cell]] <- round(subject + means[[cell]] + 0.4 * (group == "treat") * startsWith(cell, "a3") + rnorm(n, sd = 0.7), 3)

  long <- data.frame(
    id    = factor(rep(seq_len(n), length(means))),
    group = factor(rep(group, length(means))),
    A     = factor(substr(rep(names(means), each = n), 1, 2)),
    B     = factor(substr(rep(names(means), each = n), 3, 4)),
    y     = unlist(wide[names(means)], use.names = FALSE)
  )
  list(wide = wide, long = long, cells = names(means))
}

rmCoverageOptions <- function(cells) {
  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
  options$repeatedMeasuresFactors     <- list(list(name = "A", levels = c("a1", "a2", "a3")),
                                              list(name = "B", levels = c("b1", "b2")))
  options$repeatedMeasuresCells       <- cells
  options$withinModelTerms            <- list(list(components = "A"), list(components = "B"), list(components = c("A", "B")))
  options$betweenSubjectFactors       <- "group"
  options$betweenSubjectFactors.types <- "nominal"
  options$betweenModelTerms           <- list(list(components = "group"))
  options
}

rmCollection <- function(results) results[["results"]][["rmAnovaContainer"]][["collection"]]
rmColumn     <- function(rows, col) vapply(rows, function(row) as.numeric(row[[col]]), numeric(1))
rmTerm       <- function(case) vapply(strsplit(gsub(" ✻ ", ":", case), ":"), function(x) paste(sort(x), collapse = ":"), character(1))
rmVovkSellke <- function(p) ifelse(p < exp(-1), 1 / (-exp(1) * p * log(p)), 1) # Sellke, Bayarri & Berger (2001)

test_that("Type I and Type II sums of squares match stats::aov and afex", {
  d <- rmCoverageData()

  strata <- summary(stats::aov(y ~ group * A * B + Error(id / (A * B)), data = d$long))
  type1  <- do.call(rbind, unname(lapply(strata, function(stratum) {
    stratum <- as.data.frame(stratum[[1]])
    rownames(stratum) <- trimws(rownames(stratum))
    stratum[rownames(stratum) != "Residuals", c("Sum Sq", "Df", "F value")]
  })))
  fit2  <- suppressMessages(afex::aov_car(y ~ group * A * B + Error(id / (A * B)), data = d$long, type = 2))
  type2 <- suppressWarnings(as.data.frame(unclass(summary(fit2)$univariate.tests)))
  type2 <- type2[rownames(type2) != "(Intercept)", c("Sum Sq", "num Df", "F value")]
  references <- list(type1 = setNames(type1, c("Sum Sq", "num Df", "F value")), type2 = type2)

  for (type in names(references)) {
    options <- rmCoverageOptions(d$cells)
    options$sumOfSquares <- type
    results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", d$wide, options)

    rows <- c(rmCollection(results)$rmAnovaContainer_withinAnovaTable$data,
              rmCollection(results)$rmAnovaContainer_betweenTable$data)
    rows <- Filter(function(row) row[["case"]] != "Residuals", rows)
    ref  <- references[[type]]
    idx  <- match(rmTerm(vapply(rows, `[[`, character(1), "case")), rmTerm(rownames(ref)))

    expect_false(anyNA(idx), label = paste(type, "terms"))
    expect_equal(length(rows), nrow(ref), label = paste(type, "number of terms"))
    expect_equal(rmColumn(rows, "Sum Sq"),  ref[idx, "Sum Sq"],  label = paste(type, "sums of squares"))
    expect_equal(rmColumn(rows, "num Df"),  ref[idx, "num Df"],  label = paste(type, "df"))
    expect_equal(rmColumn(rows, "F value"), ref[idx, "F value"], label = paste(type, "F"))
  }
})

test_that("Between Subjects effect sizes and VS-MPR match effectsize and their definition", {
  d <- rmCoverageData()
  options <- rmCoverageOptions(d$cells)
  options$effectSizeEstimates           <- TRUE
  options$effectSizeEtaSquared          <- TRUE
  options$effectSizePartialEtaSquared   <- TRUE
  options$effectSizeGeneralEtaSquared   <- TRUE
  options$effectSizeOmegaSquared        <- TRUE
  options$effectSizePartialOmegaSquared <- TRUE
  options$vovkSellke                    <- TRUE
  options$homogeneityTests              <- TRUE
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", d$wide, options)

  between <- rmCollection(results)$rmAnovaContainer_betweenTable$data
  group   <- between[[which(vapply(between, `[[`, character(1), "case") == "group")]]

  fit       <- suppressMessages(afex::aov_car(y ~ group * A * B + Error(id / (A * B)), data = d$long, type = 3))
  eta       <- effectsize::eta_squared(fit,   partial = FALSE, alternative = "two.sided")
  partEta   <- effectsize::eta_squared(fit,   partial = TRUE,  alternative = "two.sided")
  omega     <- effectsize::omega_squared(fit, partial = FALSE, alternative = "two.sided")
  partOmega <- effectsize::omega_squared(fit, partial = TRUE,  alternative = "two.sided")

  expect_equal(group[["eta"]],          eta[["Eta2"]][eta[["Parameter"]] == "group"])
  expect_equal(group[["partialEta"]],   partEta[["Eta2_partial"]][partEta[["Parameter"]] == "group"])
  expect_equal(group[["omega"]],        max(omega[["Omega2"]][omega[["Parameter"]] == "group"], 0))
  expect_equal(group[["partialOmega"]], max(partOmega[["Omega2_partial"]][partOmega[["Parameter"]] == "group"], 0))
  expect_equal(group[["genEta"]],       fit[["anova_table"]]["group", "ges"])
  expect_equal(group[["vovkSellke"]],   rmVovkSellke(group[["Pr(>F)"]]))

  within <- Filter(function(row) row[["case"]] != "Residuals", rmCollection(results)$rmAnovaContainer_withinAnovaTable$data)
  expect_equal(rmColumn(within, "vovkSellke"), rmVovkSellke(rmColumn(within, "p")))

  levene <- rmCollection(results)$rmAnovaContainer_assumptionsContainer$collection$rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable$data
  expect_equal(rmColumn(levene, "vovkSellke"), rmVovkSellke(rmColumn(levene, "p")))
})

test_that("Levene's test with a covariate is computed on the residuals of the covariate model", {
  d <- rmCoverageData()
  options <- rmCoverageOptions(d$cells)
  options$covariates        <- "cov"
  options$covariates.types  <- "scale"
  options$betweenModelTerms <- list(list(components = "group"), list(components = "cov"))
  options$homogeneityTests  <- TRUE
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", d$wide, options)

  levene <- rmCollection(results)$rmAnovaContainer_assumptionsContainer$collection$rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable$data
  expect_equal(vapply(levene, `[[`, character(1), "case"), d$cells)
  for (row in levene) {
    absResiduals <- abs(stats::residuals(stats::lm(d$wide[[row[["case"]]]] ~ group + cov, data = d$wide)))
    ref          <- stats::anova(stats::lm(absResiduals ~ d$wide$group))
    expect_equal(row[["F"]], ref[1, "F value"],  label = paste("Levene F for", row[["case"]]))
    expect_equal(row[["p"]], ref[1, "Pr(>F)"],   label = paste("Levene p for", row[["case"]]))
  }
})

test_that("Friedman test and Conover's post hoc tests match stats::friedman.test and Conover (1999)", {
  d     <- rmCoverageData()
  cells <- c("a1b1", "a2b1", "a3b1")
  options <- initClassicalAnovaOptions("AnovaRepeatedMeasures")
  options$repeatedMeasuresFactors <- list(list(name = "A", levels = c("a1", "a2", "a3")))
  options$repeatedMeasuresCells   <- cells
  options$withinModelTerms        <- list(list(components = "A"))
  options$friedmanWithinFactor    <- "A"
  options$conoverTest             <- TRUE
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", d$wide, options)

  nonparametric <- rmCollection(results)$rmAnovaContainer_nonparametricContainer$collection
  friedman      <- nonparametric$rmAnovaContainer_nonparametricContainer_friedmanTable$data[[1]]

  y   <- as.matrix(d$wide[cells])
  b   <- nrow(y)
  k   <- ncol(y)
  ref <- stats::friedman.test(y)
  expect_equal(friedman[["chiSqr"]],  unname(ref$statistic))
  expect_equal(friedman[["df"]],      unname(ref$parameter))
  expect_equal(friedman[["p"]],       ref$p.value)
  expect_equal(friedman[["kendall"]], unname(ref$statistic) / (b * (k - 1))) # no ties within subjects

  # Conover (1999, p. 371): |R_i - R_j| / sqrt(2 (b A - sum R^2) / ((b - 1) (k - 1))), df = (b - 1)(k - 1)
  ranks <- t(apply(y, 1, rank))
  R     <- colSums(ranks)
  pairs <- utils::combn(k, 2)
  se    <- sqrt(2 * (b * sum(ranks^2) - sum(R^2)) / ((b - 1) * (k - 1)))
  tRef  <- unname(abs(R[pairs[1, ]] - R[pairs[2, ]]) / se)
  pRef  <- 2 * stats::pt(tRef, (b - 1) * (k - 1), lower.tail = FALSE)
  rbRef <- apply(pairs, 2, function(p) effectsize::rank_biserial(y[, p[1]], y[, p[2]], paired = TRUE)[["r_rank_biserial"]])

  conover <- nonparametric$rmAnovaContainer_nonparametricContainer_conoverContainer$collection$rmAnovaContainer_nonparametricContainer_conoverContainer_A$data
  expect_equal(vapply(conover, `[[`, character(1), "(I)"), c("a1", "a1", "a2"))
  expect_equal(vapply(conover, `[[`, character(1), "(J)"), c("a2", "a3", "a3"))
  expect_equal(rmColumn(conover, "wA"),         unname(R[pairs[1, ]]))
  expect_equal(rmColumn(conover, "wB"),         unname(R[pairs[2, ]]))
  expect_equal(rmColumn(conover, "df"),         rep((b - 1) * (k - 1), ncol(pairs)))
  expect_equal(rmColumn(conover, "t"),          tRef)
  expect_equal(rmColumn(conover, "pval"),       pRef)
  expect_equal(rmColumn(conover, "bonferroni"), stats::p.adjust(pRef, "bonferroni"))
  expect_equal(rmColumn(conover, "holm"),       stats::p.adjust(pRef, "holm"))
  expect_equal(rmColumn(conover, "rbs"),        rbRef)
})

test_that("Bootstrapped marginal means bracket the model-based marginal means", {
  d <- rmCoverageData()
  options <- rmCoverageOptions(d$cells)
  options$marginalMeanTerms            <- list(list(variable = "A"))
  options$marginalMeanBootstrap        <- TRUE
  options$marginalMeanBootstrapSamples <- 100
  set.seed(1)
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", d$wide, options)

  table <- rmCollection(results)$rmAnovaContainer_marginalMeansContainer$collection$rmAnovaContainer_marginalMeansContainer_A
  rows  <- table$data
  fit   <- suppressMessages(afex::aov_car(y ~ group * A * B + Error(id / (A * B)), data = d$long, type = 3))
  ref   <- suppressMessages(summary(emmeans::emmeans(fit, ~ A)))

  expect_equal(vapply(rows, `[[`, character(1), "A"), as.character(ref$A))
  expect_true(all(rmColumn(rows, "lower.CL") < ref$emmean & ref$emmean < rmColumn(rows, "upper.CL")))
  expect_true(all(abs(rmColumn(rows, "lsmean") - ref$emmean) < 0.5 * ref$SE)) # bootstrap median near the estimate
  expect_true(all(rmColumn(rows, "SE") > 0))
  expect_true("Bootstrapping based on 100 successful replicates." %in% vapply(table$footnotes, `[[`, character(1), "text"))
})

test_that("Unpooled simple effects of a between subjects factor match a split-plot ANOVA per moderator level", {
  d <- rmCoverageData()
  options <- rmCoverageOptions(d$cells)
  options$simpleMainEffectFactor             <- "group"
  options$simpleMainEffectModeratorFactorOne <- "A"
  options$simpleMainEffectErrorTermPooled    <- FALSE
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasures", d$wide, options)

  rows <- rmCollection(results)$rmAnovaContainer_simpleEffectsContainer$collection$rmAnovaContainer_simpleEffectsContainer_simpleEffectsTable$data
  expect_equal(vapply(rows, `[[`, character(1), "modOne"), c("a1", "a2", "a3"))
  for (row in rows) {
    level   <- droplevels(d$long[d$long$A == row[["modOne"]], ])
    stratum <- as.data.frame(summary(stats::aov(y ~ group * B + Error(id / B), data = level))[["Error: id"]][[1]])
    rownames(stratum) <- trimws(rownames(stratum))
    expect_equal(row[["SumSq"]], stratum["group", "Sum Sq"],  label = paste("SS at", row[["modOne"]]))
    expect_equal(row[["Df"]],    stratum["group", "Df"],      label = paste("df at", row[["modOne"]]))
    expect_equal(row[["F"]],     stratum["group", "F value"], label = paste("F at", row[["modOne"]]))
    expect_equal(row[["p"]],     stratum["group", "Pr(>F)"],  label = paste("p at", row[["modOne"]]))
  }
})
