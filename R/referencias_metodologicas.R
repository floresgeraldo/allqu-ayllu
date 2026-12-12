# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU · REGISTRO METODOLÓGICO CENTRAL
# v1.0.44
#
# Regla de mantenimiento:
# 1. No agregar una referencia sin DOI, registro editorial/revista oficial,
#    catálogo bibliográfico fiable o citation() oficial del paquete R.
# 2. Separar la referencia del método de la referencia de implementación.
# 3. Las citas de paquetes se obtienen dinámicamente con citation().
# ============================================================

allqu_referencias <- local({
  r <- list(
    shapiro_wilk = list(
      metodo="Prueba de Shapiro-Wilk", cita="Shapiro & Wilk (1965)",
      apa="Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). *Biometrika*, *52*(3–4), 591–611. https://doi.org/10.1093/biomet/52.3-4.591",
      verificacion="https://doi.org/10.1093/biomet/52.3-4.591"),
    pearson = list(
      metodo="Correlación producto-momento de Pearson", cita="Pearson (1896)",
      apa="Pearson, K. (1896). Mathematical contributions to the theory of evolution. III. Regression, heredity, and panmixia. *Philosophical Transactions of the Royal Society of London. Series A*, *187*, 253–318. https://doi.org/10.1098/rsta.1896.0007",
      verificacion="https://doi.org/10.1098/rsta.1896.0007"),
    spearman = list(
      metodo="Correlación por rangos de Spearman", cita="Spearman (1904)",
      apa="Spearman, C. (1904). The proof and measurement of association between two things. *The American Journal of Psychology*, *15*(1), 72–101. https://doi.org/10.2307/1412159",
      verificacion="https://doi.org/10.2307/1412159"),
    student_t = list(
      metodo="Prueba t de Student", cita="Student (1908)",
      apa="Student. (1908). The probable error of a mean. *Biometrika*, *6*(1), 1–25. https://doi.org/10.1093/biomet/6.1.1",
      verificacion="https://doi.org/10.1093/biomet/6.1.1"),
    welch_t = list(
      metodo="Prueba t de Welch", cita="Welch (1947)",
      apa="Welch, B. L. (1947). The generalization of ‘Student’s’ problem when several different population variances are involved. *Biometrika*, *34*(1–2), 28–35. https://doi.org/10.1093/biomet/34.1-2.28",
      verificacion="https://doi.org/10.1093/biomet/34.1-2.28"),
    anova = list(
      metodo="Análisis de varianza", cita="Fisher (1925)",
      apa="Fisher, R. A. (1925). *Statistical methods for research workers*. Oliver and Boyd.",
      verificacion="https://archive.org/details/statisticalmethoe7fish"),
    welch_anova = list(
      metodo="ANOVA de Welch", cita="Welch (1951)",
      apa="Welch, B. L. (1951). On the comparison of several mean values: An alternative approach. *Biometrika*, *38*(3–4), 330–336. https://doi.org/10.1093/biomet/38.3-4.330",
      verificacion="https://doi.org/10.1093/biomet/38.3-4.330"),
    games_howell = list(
      metodo="Comparaciones Games-Howell", cita="Games & Howell (1976)",
      apa="Games, P. A., & Howell, J. F. (1976). Pairwise multiple comparison procedures with unequal N’s and/or variances: A Monte Carlo study. *Journal of Educational Statistics*, *1*(2), 113–125. https://doi.org/10.3102/10769986001002113",
      verificacion="https://doi.org/10.3102/10769986001002113"),
    levene = list(
      metodo="Prueba de Levene", cita="Levene (1960)",
      apa="Levene, H. (1960). Robust tests for equality of variances. In I. Olkin, S. G. Ghurye, W. Hoeffding, W. G. Madow, & H. B. Mann (Eds.), *Contributions to probability and statistics: Essays in honor of Harold Hotelling* (pp. 278–292). Stanford University Press.",
      verificacion="https://search.worldcat.org/title/Contributions-to-probability-and-statistics-:-essays-in-honor-of-Harold-Hotelling/oclc/1266289"),
    brown_forsythe = list(
      metodo="Prueba de Brown-Forsythe", cita="Brown & Forsythe (1974)",
      apa="Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. *Journal of the American Statistical Association*, *69*(346), 364–367. https://doi.org/10.1080/01621459.1974.10482955",
      verificacion="https://doi.org/10.1080/01621459.1974.10482955"),
    mann_whitney = list(
      metodo="Prueba U de Mann-Whitney", cita="Mann & Whitney (1947)",
      apa="Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random variables is stochastically larger than the other. *The Annals of Mathematical Statistics*, *18*(1), 50–60. https://doi.org/10.1214/aoms/1177730491",
      verificacion="https://doi.org/10.1214/aoms/1177730491"),
    wilcoxon = list(
      metodo="Prueba de rangos de Wilcoxon", cita="Wilcoxon (1945)",
      apa="Wilcoxon, F. (1945). Individual comparisons by ranking methods. *Biometrics Bulletin*, *1*(6), 80–83. https://doi.org/10.2307/3001968",
      verificacion="https://doi.org/10.2307/3001968"),
    kruskal_wallis = list(
      metodo="Prueba de Kruskal-Wallis", cita="Kruskal & Wallis (1952)",
      apa="Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion variance analysis. *Journal of the American Statistical Association*, *47*(260), 583–621. https://doi.org/10.1080/01621459.1952.10483441",
      verificacion="https://doi.org/10.1080/01621459.1952.10483441"),
    dunn = list(
      metodo="Comparaciones de Dunn", cita="Dunn (1964)",
      apa="Dunn, O. J. (1964). Multiple comparisons using rank sums. *Technometrics*, *6*(3), 241–252. https://doi.org/10.1080/00401706.1964.10490181",
      verificacion="https://doi.org/10.1080/00401706.1964.10490181"),
    friedman = list(
      metodo="Prueba de Friedman", cita="Friedman (1937)",
      apa="Friedman, M. (1937). The use of ranks to avoid the assumption of normality implicit in the analysis of variance. *Journal of the American Statistical Association*, *32*(200), 675–701. https://doi.org/10.1080/01621459.1937.10503522",
      verificacion="https://doi.org/10.1080/01621459.1937.10503522"),
    greenhouse_geisser = list(
      metodo="Corrección de Greenhouse-Geisser", cita="Greenhouse & Geisser (1959)",
      apa="Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of profile data. *Psychometrika*, *24*(2), 95–112. https://doi.org/10.1007/BF02289823",
      verificacion="https://doi.org/10.1007/BF02289823"),
    mauchly = list(
      metodo="Prueba de esfericidad de Mauchly", cita="Mauchly (1940)",
      apa="Mauchly, J. W. (1940). Significance test for sphericity of a normal n-variate distribution. *The Annals of Mathematical Statistics*, *11*(2), 204–209. https://doi.org/10.1214/aoms/1177731915",
      verificacion="https://doi.org/10.1214/aoms/1177731915"),
    kendall_w = list(
      metodo="Coeficiente de concordancia W de Kendall", cita="Kendall & Babington Smith (1939)",
      apa="Kendall, M. G., & Babington Smith, B. (1939). The problem of m rankings. *The Annals of Mathematical Statistics*, *10*(3), 275–287. https://doi.org/10.1214/aoms/1177732186",
      verificacion="https://doi.org/10.1214/aoms/1177732186"),
    holm = list(
      metodo="Ajuste secuencial de Holm", cita="Holm (1979)",
      apa="Holm, S. (1979). A simple sequentially rejective multiple test procedure. *Scandinavian Journal of Statistics*, *6*(2), 65–70.",
      verificacion="https://www.jstor.org/stable/4615733"),
    chi_square = list(
      metodo="Prueba ji cuadrado de Pearson", cita="Pearson (1900)",
      apa="Pearson, K. (1900). On the criterion that a given system of deviations from the probable in the case of a correlated system of variables is such that it can be reasonably supposed to have arisen from random sampling. *The London, Edinburgh, and Dublin Philosophical Magazine and Journal of Science*, *50*(302), 157–175. https://doi.org/10.1080/14786440009463897",
      verificacion="https://doi.org/10.1080/14786440009463897"),
    cramer_v = list(
      metodo="V de Cramér", cita="Cramér (1946)",
      apa="Cramér, H. (1946). *Mathematical methods of statistics*. Princeton University Press.",
      verificacion="https://press.princeton.edu/books/hardcover/9780691080048/mathematical-methods-of-statistics"),
    hedges_g = list(
      metodo="g de Hedges", cita="Hedges (1981)",
      apa="Hedges, L. V. (1981). Distribution theory for Glass’s estimator of effect size and related estimators. *Journal of Educational Statistics*, *6*(2), 107–128. https://doi.org/10.3102/10769986006002107",
      verificacion="https://doi.org/10.3102/10769986006002107"),
    glm = list(
      metodo="Modelos lineales generalizados", cita="McCullagh & Nelder (1989)",
      apa="McCullagh, P., & Nelder, J. A. (1989). *Generalized linear models* (2nd ed.). Chapman & Hall.",
      verificacion="https://doi.org/10.1007/978-1-4899-3242-6"),
    ordinal = list(
      metodo="Regresión ordinal", cita="McCullagh (1980)",
      apa="McCullagh, P. (1980). Regression models for ordinal data. *Journal of the Royal Statistical Society: Series B*, *42*(2), 109–127. https://doi.org/10.1111/j.2517-6161.1980.tb01109.x",
      verificacion="https://doi.org/10.1111/j.2517-6161.1980.tb01109.x"),
    linear_regression = list(
      metodo="Regresión lineal por mínimos cuadrados", cita="Weisberg (2014)",
      apa="Weisberg, S. (2014). *Applied linear regression* (4th ed.). Wiley.",
      verificacion="https://www.wiley-vch.de/en/areas-interest/mathematics-statistics/applied-linear-regression-978-1-118-38608-8"),
    effect_size = list(
      metodo="Tamaños del efecto estandarizados", cita="Cohen (1988)",
      apa="Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Lawrence Erlbaum Associates.",
      verificacion="https://www.routledge.com/Statistical-Power-Analysisfor-the-Behavioral-Sciences/Cohen/p/book/9780805802832"),
    tukey_hsd = list(
      metodo="Comparaciones múltiples de Tukey", cita="Tukey (1949)",
      apa="Tukey, J. W. (1949). Comparing individual means in the analysis of variance. *Biometrics*, *5*(2), 99–114. https://doi.org/10.2307/3001913",
      verificacion="https://doi.org/10.2307/3001913"),
    breusch_pagan = list(
      metodo="Prueba de Breusch-Pagan", cita="Breusch & Pagan (1979)",
      apa="Breusch, T. S., & Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. *Econometrica*, *47*(5), 1287–1294. https://doi.org/10.2307/1911963",
      verificacion="https://doi.org/10.2307/1911963"),
    durbin_watson = list(
      metodo="Estadístico de Durbin-Watson", cita="Durbin & Watson (1950)",
      apa="Durbin, J., & Watson, G. S. (1950). Testing for serial correlation in least squares regression. I. *Biometrika*, *37*(3–4), 409–428. https://doi.org/10.1093/biomet/37.3-4.409",
      verificacion="https://doi.org/10.1093/biomet/37.3-4.409"),
    cook = list(
      metodo="Distancia de Cook", cita="Cook (1977)",
      apa="Cook, R. D. (1977). Detection of influential observation in linear regression. *Technometrics*, *19*(1), 15–18. https://doi.org/10.1080/00401706.1977.10489493",
      verificacion="https://doi.org/10.1080/00401706.1977.10489493"),
    vif = list(
      metodo="Diagnóstico de colinealidad mediante VIF/GVIF", cita="Fox & Monette (1992)",
      apa="Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. *Journal of the American Statistical Association*, *87*(417), 178–183. https://doi.org/10.1080/01621459.1992.10475190",
      verificacion="https://doi.org/10.1080/01621459.1992.10475190"),
    alpha = list(
      metodo="Coeficiente alfa", cita="Cronbach (1951)",
      apa="Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. *Psychometrika*, *16*(3), 297–334. https://doi.org/10.1007/BF02310555",
      verificacion="https://doi.org/10.1007/BF02310555"),
    omega = list(
      metodo="Coeficiente omega", cita="McDonald (1999)",
      apa="McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence Erlbaum Associates.",
      verificacion="https://search.worldcat.org/title/Test-theory-:-a-unified-treatment/oclc/807577378"),
    kmo = list(
      metodo="Índice KMO", cita="Kaiser & Rice (1974)",
      apa="Kaiser, H. F., & Rice, J. (1974). Little Jiffy, Mark IV. *Educational and Psychological Measurement*, *34*(1), 111–117. https://doi.org/10.1177/001316447403400115",
      verificacion="https://doi.org/10.1177/001316447403400115"),
    bartlett = list(
      metodo="Prueba de esfericidad de Bartlett", cita="Bartlett (1950)",
      apa="Bartlett, M. S. (1950). Tests of significance in factor analysis. *British Journal of Statistical Psychology*, *3*(2), 77–85. https://doi.org/10.1111/j.2044-8317.1950.tb00285.x",
      verificacion="https://doi.org/10.1111/j.2044-8317.1950.tb00285.x"),
    parallel = list(
      metodo="Análisis paralelo", cita="Horn (1965)",
      apa="Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. *Psychometrika*, *30*(2), 179–185. https://doi.org/10.1007/BF02289447",
      verificacion="https://doi.org/10.1007/BF02289447"),
    scree = list(
      metodo="Scree test", cita="Cattell (1966)",
      apa="Cattell, R. B. (1966). The scree test for the number of factors. *Multivariate Behavioral Research*, *1*(2), 245–276. https://doi.org/10.1207/S15327906MBR0102_10",
      verificacion="https://doi.org/10.1207/S15327906MBR0102_10"),
    efa = list(
      metodo="Análisis factorial exploratorio", cita="Fabrigar et al. (1999)",
      apa="Fabrigar, L. R., Wegener, D. T., MacCallum, R. C., & Strahan, E. J. (1999). Evaluating the use of exploratory factor analysis in psychological research. *Psychological Methods*, *4*(3), 272–299. https://doi.org/10.1037/1082-989X.4.3.272",
      verificacion="https://doi.org/10.1037/1082-989X.4.3.272"),
    polychoric = list(
      metodo="Correlación policórica", cita="Olsson (1979)",
      apa="Olsson, U. (1979). Maximum likelihood estimation of the polychoric correlation coefficient. *Psychometrika*, *44*(4), 443–460. https://doi.org/10.1007/BF02296207",
      verificacion="https://doi.org/10.1007/BF02296207"),
    factor_rotation = list(
      metodo="Rotación de factores", cita="Bernaards & Jennrich (2005)",
      apa="Bernaards, C. A., & Jennrich, R. I. (2005). Gradient projection algorithms and software for arbitrary rotation criteria in factor analysis. *Educational and Psychological Measurement*, *65*(5), 676–696. https://doi.org/10.1177/0013164404272507",
      verificacion="https://doi.org/10.1177/0013164404272507"),
    cfa_ordinal = list(
      metodo="AFC con indicadores ordinales", cita="Flora & Curran (2004); Li (2016)",
      apa=c(
        "Flora, D. B., & Curran, P. J. (2004). An empirical evaluation of alternative methods of estimation for confirmatory factor analysis with ordinal data. *Psychological Methods*, *9*(4), 466–491. https://doi.org/10.1037/1082-989X.9.4.466",
        "Li, C. H. (2016). Confirmatory factor analysis with ordinal data: Comparing robust maximum likelihood and diagonally weighted least squares. *Behavior Research Methods*, *48*(3), 936–949. https://doi.org/10.3758/s13428-015-0619-7"),
      verificacion=c("https://doi.org/10.1037/1082-989X.9.4.466","https://doi.org/10.3758/s13428-015-0619-7")),
    fit_cfa = list(
      metodo="Evaluación de ajuste en modelos de covarianza", cita="Hu & Bentler (1999)",
      apa="Hu, L. T., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis: Conventional criteria versus new alternatives. *Structural Equation Modeling*, *6*(1), 1–55. https://doi.org/10.1080/10705519909540118",
      verificacion="https://doi.org/10.1080/10705519909540118"),
    ave = list(
      metodo="AVE y validez discriminante", cita="Fornell & Larcker (1981)",
      apa="Fornell, C., & Larcker, D. F. (1981). Evaluating structural equation models with unobservable variables and measurement error. *Journal of Marketing Research*, *18*(1), 39–50. https://doi.org/10.1177/002224378101800104",
      verificacion="https://doi.org/10.1177/002224378101800104"),
    composite_reliability = list(
      metodo="Confiabilidad compuesta para medidas congenéricas", cita="Raykov (1997)",
      apa="Raykov, T. (1997). Estimation of composite reliability for congeneric measures. *Applied Psychological Measurement*, *21*(2), 173–184. https://doi.org/10.1177/01466216970212006",
      verificacion="https://doi.org/10.1177/01466216970212006"),
    bootstrap = list(
      metodo="Bootstrap", cita="Efron (1979)",
      apa="Efron, B. (1979). Bootstrap methods: Another look at the jackknife. *The Annals of Statistics*, *7*(1), 1–26. https://doi.org/10.1214/aos/1176344552",
      verificacion="https://doi.org/10.1214/aos/1176344552"),
    mediation = list(
      metodo="Mediación basada en regresión y efecto indirecto", cita="Preacher & Hayes (2004); Hayes (2022)",
      apa=c(
        "Preacher, K. J., & Hayes, A. F. (2004). SPSS and SAS procedures for estimating indirect effects in simple mediation models. *Behavior Research Methods, Instruments, & Computers*, *36*(4), 717–731. https://doi.org/10.3758/BF03206553",
        "Hayes, A. F. (2022). *Introduction to mediation, moderation, and conditional process analysis: A regression-based approach* (3rd ed.). Guilford Press."),
      verificacion=c("https://doi.org/10.3758/BF03206553","https://www.guilford.com/books/Introduction-to-Mediation-Moderation-and-Conditional-Process-Analysis/Andrew-Hayes/9781462549030")),
    mixed_lme4 = list(
      metodo="Modelos lineales mixtos", cita="Bates et al. (2015)",
      apa="Bates, D., Mächler, M., Bolker, B., & Walker, S. (2015). Fitting linear mixed-effects models using lme4. *Journal of Statistical Software*, *67*(1), 1–48. https://doi.org/10.18637/jss.v067.i01",
      verificacion="https://doi.org/10.18637/jss.v067.i01"),
    lmertest = list(
      metodo="Pruebas en modelos lineales mixtos", cita="Kuznetsova et al. (2017)",
      apa="Kuznetsova, A., Brockhoff, P. B., & Christensen, R. H. B. (2017). lmerTest package: Tests in linear mixed effects models. *Journal of Statistical Software*, *82*(13), 1–26. https://doi.org/10.18637/jss.v082.i13",
      verificacion="https://doi.org/10.18637/jss.v082.i13"),
    mclust = list(
      metodo="Perfiles mediante mezclas gaussianas", cita="Scrucca et al. (2016)",
      apa="Scrucca, L., Fop, M., Murphy, T. B., & Raftery, A. E. (2016). mclust 5: Clustering, classification and density estimation using Gaussian finite mixture models. *The R Journal*, *8*(1), 289–317. https://doi.org/10.32614/RJ-2016-021",
      verificacion="https://doi.org/10.32614/RJ-2016-021"),
    fisher_exact = list(
      metodo="Prueba exacta de Fisher", cita="Fisher (1922)",
      apa="Fisher, R. A. (1922). On the interpretation of χ² from contingency tables, and the calculation of P. *Journal of the Royal Statistical Society*, *85*(1), 87–94. https://doi.org/10.1111/j.2397-2335.1922.tb00768.x",
      verificacion="https://doi.org/10.1111/j.2397-2335.1922.tb00768.x"),
    moderation = list(
      metodo="Moderación e interacciones en regresión", cita="Aiken & West (1991); Hayes (2022)",
      apa=c(
        "Aiken, L. S., & West, S. G. (1991). *Multiple regression: Testing and interpreting interactions*. Sage.",
        "Hayes, A. F. (2022). *Introduction to mediation, moderation, and conditional process analysis: A regression-based approach* (3rd ed.). Guilford Press."),
      verificacion=c("https://www.sagepub.com/shop/buy-a-book/multiple-regression-1-3045","https://www.guilford.com/books/Introduction-to-Mediation-Moderation-and-Conditional-Process-Analysis/Andrew-Hayes/9781462549030")),
    multinomial = list(
      metodo="Modelo logit multinomial / elección cualitativa", cita="McFadden (1973)",
      apa="McFadden, D. (1973). Conditional logit analysis of qualitative choice behavior. In P. Zarembka (Ed.), *Frontiers in econometrics* (pp. 105–142). Academic Press.",
      verificacion="https://eml.berkeley.edu/~mcfadden/iatbr00.html"),
    invariance = list(
      metodo="Invariancia de medición", cita="Meredith (1993)",
      apa="Meredith, W. (1993). Measurement invariance, factor analysis and factorial invariance. *Psychometrika*, *58*(4), 525–543. https://doi.org/10.1007/BF02294825",
      verificacion="https://doi.org/10.1007/BF02294825"),
    invariance_fit = list(
      metodo="Cambios de índices de ajuste para evaluar invariancia", cita="Chen (2007)",
      apa="Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance. *Structural Equation Modeling: A Multidisciplinary Journal*, *14*(3), 464–504. https://doi.org/10.1080/10705510701301834",
      verificacion="https://doi.org/10.1080/10705510701301834"),
    tukey_outliers = list(
      metodo="Regla IQR y boxplot para observaciones atípicas", cita="Tukey (1977)",
      apa="Tukey, J. W. (1977). *Exploratory data analysis*. Addison-Wesley.",
      verificacion="https://search.worldcat.org/title/3058187"),
    mahalanobis = list(
      metodo="Distancia de Mahalanobis", cita="Mahalanobis (1936)",
      apa="Mahalanobis, P. C. (1936). On the generalised distance in statistics. *Proceedings of the National Institute of Sciences of India*, *2*(1), 49–55.",
      verificacion="http://library.isical.ac.in:8080/jspui/bitstream/10263/6765/1/Vol02_1936_1_Art05-pcm.pdf")
  )
  r
})

allqu_refs <- function(ids, paquetes = character()) {
  ids <- unique(ids[ids %in% names(allqu_referencias)])
  refs <- unlist(lapply(ids, function(id) allqu_referencias[[id]]$apa), use.names = FALSE)
  if (length(paquetes)) {
    pkg_refs <- unlist(lapply(unique(paquetes), function(pkg) {
      if (exists("allqu_cita_paquete_apa", mode = "function")) return(allqu_cita_paquete_apa(pkg))
      if (!requireNamespace(pkg, quietly = TRUE)) return(character())
      tryCatch(format(utils::citation(pkg), style = "text"), error = function(e) character())
    }), use.names = FALSE)
    refs <- c(refs, pkg_refs)
  }
  refs <- unique(refs[nzchar(refs)])
  # v1.2.0: la cita del paquete suele repetir un artículo ya listado; se
  # descarta si comparte DOI con una referencia anterior.
  doi <- tolower(regmatches(refs, regexpr("10[.][0-9]{4,}/[^ >,]+?(?=[.]?(\\s|>|$))", refs, perl = TRUE)))
  doi_de <- rep(NA_character_, length(refs))
  con_doi <- regexpr("10[.][0-9]{4,}/[^ >,]+?(?=[.]?(\\s|>|$))", refs, perl = TRUE) > 0
  doi_de[con_doi] <- doi
  refs[is.na(doi_de) | !duplicated(doi_de)]
}

allqu_citas <- function(ids) {
  ids <- unique(ids[ids %in% names(allqu_referencias)])
  unique(vapply(ids, function(id) allqu_referencias[[id]]$cita, character(1)))
}

allqu_metodo_referencias_ui <- function(ids, descripcion = NULL, paquetes = character()) {
  ids <- unique(ids[ids %in% names(allqu_referencias)])
  if (!length(ids) && !length(paquetes)) return(shiny::p("No se han registrado referencias para este procedimiento."))
  filas <- lapply(ids, function(id) {
    x <- allqu_referencias[[id]]
    shiny::tags$li(shiny::strong(paste0(x$metodo, ": ")), x$cita)
  })
  refs <- allqu_refs(ids, paquetes)
  shiny::tagList(
    if (!is.null(descripcion) && nzchar(descripcion)) shiny::div(class="alert alert-light", descripcion),
    shiny::h5("Procedimientos y citas"), shiny::tags$ul(filas),
    shiny::h5("Referencias APA 7"),
    lapply(refs, function(z) shiny::p(class="allqu-ref-apa", allqu_ref_html(z))),
    if (length(paquetes)) shiny::p(class="small text-muted", "Las referencias de implementación de los paquetes R se obtienen dinámicamente con citation() en la instalación activa.")
  )
}

allqu_agregar_referencias_word <- function(doc, ids, paquetes = character()) {
  refs <- allqu_refs(ids, paquetes)
  if (!length(refs) || !requireNamespace("officer", quietly = TRUE)) return(doc)
  # v1.2.0: encabezado sin numeración, cursivas reales y sangría francesa.
  doc <- officer::body_add_par(doc, "", style = "Normal")
  doc <- officer::body_add_fpar(doc, officer::fpar(
    officer::ftext("Referencias", allqu_fp_texto(bold = TRUE)),
    fp_p = officer::fp_par(text.align = "center")))
  # APA 7: orden alfabético, doble espacio y sangría francesa de 1.27 cm.
  sangria <- officer::fp_par(text.align = "left", line_spacing = 2)
  clave <- tolower(gsub("[*_]", "", refs))
  for (z in refs[order(clave)]) {
    doc <- officer::body_add_fpar(doc, allqu_fpar_con_cursivas(z, fp_p = sangria))
    doc <- allqu_sangria_francesa(doc)
  }
  doc
}

allqu_sangria_francesa <- function(doc, twips = 720L) {
  nodo <- tryCatch(officer::docx_current_block_xml(doc), error = function(e) NULL)
  if (is.null(nodo) || !requireNamespace("xml2", quietly = TRUE)) return(doc)
  ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  ind <- xml2::xml_find_first(nodo, "w:pPr/w:ind", ns)
  if (inherits(ind, "xml_missing")) {
    ppr <- xml2::xml_find_first(nodo, "w:pPr", ns)
    if (inherits(ppr, "xml_missing")) return(doc)
    ind <- xml2::xml_add_child(ppr, "w:ind")
  }
  for (a in c("w:firstLine", "w:firstLineChars")) if (!is.na(xml2::xml_attr(ind, a, ns))) xml2::xml_attr(ind, a, ns) <- NULL
  xml2::xml_set_attr(ind, "w:left", as.character(twips))
  xml2::xml_set_attr(ind, "w:hanging", as.character(twips))
  doc
}


# v1.2.0: misma conversión de cursivas para la pantalla.
allqu_ref_html <- function(z) {
  z <- if (exists("allqu_ref_limpiar", mode = "function")) allqu_ref_limpiar(z) else z
  partes <- regmatches(z, gregexpr("\\*[^*]+\\*|[^*]+|[*]", z))[[1]]
  shiny::tagList(lapply(partes, function(x) {
    if (grepl("^\\*[^*]+\\*$", x)) shiny::em(substr(x, 2, nchar(x) - 1)) else x
  }))
}
