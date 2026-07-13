source(file.path("reanalysis-2026", "R", "common.R"))
if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Install jsonlite first.")

read_out <- function(...) utils::read.csv(file.path(output_root, ...), check.names = FALSE)
qa <- read_out("data", "data-qa.csv")
strand_direct <- read_out("strand", "srm-direct-parameter-summary.csv")
strand_contrast <- read_out("strand", "srm-sbm-within-between-contrast.csv")
bison <- read_out("bison", "hypothesis-summary.csv")
younger <- read_out("specification-curves", "younger-kin-specifications.csv")
younger_summary <- read_out("specification-curves", "younger-kin-summary.csv")
age <- read_out("specification-curves", "recipient-age-specifications.csv")
age_summary <- read_out("specification-curves", "recipient-age-summary.csv")
younger_global <- read_out("specification-curves", "younger-kin-global-permutation-test.csv")
recipient_global <- read_out("specification-curves", "recipient-age-global-permutation-test.csv")
global_tests <- rbind(younger_global, recipient_global)
write_csv(global_tests, file.path(
  output_root, "specification-curves", "combined-global-permutation-test.csv"
))

strand_effects <- strand_direct[grepl("coeffs", strand_direct$Variable), c("Variable", "Median", "LI", "HI")]
strand_effects$effect <- ifelse(grepl("Relatedness", strand_effects$Variable), "Genetic relatedness", "Same summer siida")
strand_effects <- strand_effects[c("effect", "Median", "LI", "HI")]
names(strand_effects) <- c("effect", "estimate", "lower_95", "upper_95")

bison_effects <- bison[1:2, c("parameter", "median", "lower_95", "upper_95", "posterior_probability_positive")]
bison_effects$effect <- c("Genetic relatedness", "Same summer siida")
bison_effects <- bison_effects[c("effect", "median", "lower_95", "upper_95", "posterior_probability_positive")]
names(bison_effects)[2] <- "estimate"

younger$specification <- seq_len(nrow(younger))
curve_fields <- intersect(c("specification", "estimate", "conf.low", "conf.high", "kin_rule", "model", "controls", "link"), names(younger))
if (!"estimate" %in% curve_fields) stop("Specification output has no estimate column.")
younger_chart <- younger[curve_fields]

age$specification <- seq_len(nrow(age))
if ("estimate" %in% names(age) && !"rate_ratio" %in% names(age)) age$rate_ratio <- exp(age$estimate)
age_chart <- age[intersect(c("specification", "rate_ratio", "conf.low", "conf.high", "family", "controls"), names(age))]

source_obj <- function(id, label, path, description) list(
  id = id, label = label, path = path,
  query = list(
    engine = "duckdb",
    sql = paste0("SELECT * FROM read_csv_auto('", path, "')"),
    description = description,
    language = "SQL",
    tables_used = path
  )
)
sources <- list(
  list(id="paper", label="Thomas et al. (2015)", path="sources/Behavioral Ecology-2015-Thomas-1495-501.pdf", description="Original hypotheses, field design, and published analyses."),
  source_obj("dyads", "Observed giver dyads", "outputs/data/observed-giver-dyads.csv", "Eligible directed dyads reconstructed by R/01_prepare_data.R."),
  source_obj("strand", "STRAND model summaries", "outputs/strand/srm-direct-parameter-summary.csv", "Posterior summaries from the SRM and siida stochastic block model."),
  source_obj("bison", "BISoN summaries", "outputs/bison/hypothesis-summary.csv", "Network-uncertainty propagation under the sparse Beta(1,20) edge prior."),
  source_obj("spec", "Specification curves", "outputs/specification-curves/younger-kin-specifications.csv", "Multiverse of eligible non-network regression specifications."),
  source_obj("permutation", "Global permutation tests", "outputs/specification-curves/combined-global-permutation-test.csv", "Simonsohn-Simmons-Nelson global curve statistics from complete null curves.")
)

cards <- list(
  list(id="dyads_card", description="Observed giver-recipient opportunities used in all dyadic likelihoods.", dataset="qa", sourceId="dyads", filter=list(check="eligible_directed_dyads"), metrics=list(list(label="Eligible dyads", field="value", format="number"))),
  list(id="gifts_card", description="Reported gifts across the 30 interviewed givers.", dataset="qa", sourceId="dyads", filter=list(check="observed_gifts"), metrics=list(list(label="Observed gifts", field="value", format="number"))),
  list(id="spec_card", description="Valid younger-kin specifications spanning kin definitions, controls, links, and dependence models.", dataset="younger_summary", sourceId="spec", metrics=list(list(label="Valid specifications", field="valid_specifications", format="number")))
)

charts <- list(
  list(id="strand_effects", title="STRAND direct SRM dyadic effects", subtitle="Posterior medians on the log-odds scale; predictors standardized by one SD; 95% credible intervals are in the adjacent table.", type="bar", dataset="strand_effects", sourceId="strand", encodings=list(x=list(field="effect", type="nominal", label="Predictor"), y=list(field="estimate", type="quantitative", label="Posterior median log-odds"), tooltip=list(list(field="lower_95", type="quantitative", label="Lower 95%"), list(field="upper_95", type="quantitative", label="Upper 95%")))),
  list(id="younger_curve", title="Younger-kin specification curve", subtitle="60 valid specifications; negative estimates support preferential giving to younger kin.", type="scatter", dataset="younger_curve", sourceId="spec", encodings=list(x=list(field="specification", type="quantitative", label="Specification"), y=list(field="estimate", type="quantitative", label="Logit-equivalent age effect per decade"))),
  list(id="recipient_age_curve", title="Recipient-age count specifications", subtitle="Rate ratios per recipient decade; values below 1 indicate fewer gifts to older recipients.", type="bar", dataset="recipient_age_curve", sourceId="spec", encodings=list(x=list(field="specification", type="nominal", label="Specification"), y=list(field="rate_ratio", type="quantitative", label="Rate ratio")))
)

tables <- list(
  list(id="strand_table", title="STRAND direct SRM estimates", subtitle="One-SD standardized dyadic predictors.", dataset="strand_effects", sourceId="strand", defaultSort=list(field="estimate", direction="desc"), columns=list(list(field="effect",label="Predictor",type="text"),list(field="estimate",label="Median",format="number"),list(field="lower_95",label="Lower 95%",format="number"),list(field="upper_95",label="Upper 95%",format="number"))),
  list(id="bison_table", title="BISoN downstream dyadic estimates", subtitle="Sparse Beta(1,20) edge prior; coefficients are on the posterior edge-weight scale.", dataset="bison_effects", sourceId="bison", defaultSort=list(field="estimate",direction="desc"), columns=list(list(field="effect",label="Predictor",type="text"),list(field="estimate",label="Median",format="number"),list(field="lower_95",label="Lower 95%",format="number"),list(field="upper_95",label="Upper 95%",format="number"),list(field="posterior_probability_positive",label="P(>0)",format="percent"))),
  list(id="permutation_table", title="Global specification-curve tests", subtitle="Mid-p values use half weight for exact ties; conservative plus-one p-values are also shown.", dataset="global_tests", sourceId="permutation", defaultSort=list(field="curve",direction="asc"), columns=list(list(field="curve",label="Curve",type="text"),list(field="statistic",label="Statistic",type="text"),list(field="direction",label="Direction",type="text"),list(field="p_mid",label="Mid-p",format="number"),list(field="p_plus_one",label="Plus-one p",format="number"),list(field="permutations",label="Complete null curves",format="number")))
)

title <- "Contemporary reanalysis of Sámi gift-giving"
blocks <- list(
  list(id="title",type="markdown",body=paste0("# ",title,"\n\nSTRAND, BISoN, and specification-curve reanalysis of the 2015 gift-network study.")),
  list(id="summary",type="markdown",body="## Technical summary\n\nSTRAND supports both same-siida and genetic-relatedness structure in gift ties, with the same-siida coefficient larger in the direct SRM and a strong within-siida block contrast. BISoN does not resolve either predictor after propagating single-observation edge uncertainty; its result is highly prior-sensitive and should be read as a data-suitability warning, not a refutation. Across the non-network multiverse, the proposed younger-kin bias is not supported."),
  list(id="metrics",type="metric-strip",cardIds=c("dyads_card","gifts_card","spec_card")),
  list(id="strand_heading",type="markdown",body="## Same-siida structure remains the clearest STRAND signal\n\nThe direct SRM estimates both standardized dyadic predictors as positive. The combined SRM plus siida block model estimates a within-minus-between-siida log-odds contrast of 3.815 (95% interval 2.552 to 5.123). These are associational network effects, not causal estimates.",sourceId="strand"),
  list(id="strand_chart_block",type="chart",chartId="strand_effects"),
  list(id="strand_table_block",type="table",tableId="strand_table"),
  list(id="bison_heading",type="markdown",body="## BISoN is under-informed by one binary observation per dyad\n\nUnder the sparse Beta(1,20) edge prior, both 95% intervals overlap zero and the posterior ordering of same-siida versus relatedness is unresolved. The alternative Beta(1,1) prior changes edge probabilities substantially. A partially pooled Stan edge sensitivity had E-BFMI of 0.006–0.012 and was excluded despite zero divergences.",sourceId="bison"),
  list(id="bison_table_block",type="table",tableId="bison_table"),
  list(id="younger_heading",type="markdown",body="## The younger-kin hypothesis is not robustly supported\n\nAll 60 planned specifications were estimable. Only 28.3% had the hypothesized negative sign, and none had a 95% interval wholly below zero. The median logit-equivalent effect was 0.044 per recipient decade, slightly opposite the prediction.",sourceId="spec"),
  list(id="younger_global_text",type="markdown",body="### Global inference\n\nAcross 480 complete null curves, Simonsohn et al.'s global dominant-sign mid-p values were 0.713, 0.665, and 0.711; the hypothesis-directed tests were also nonsignificant.",sourceId="permutation"),
  list(id="younger_chart_block",type="chart",chartId="younger_curve"),
  list(id="age_heading",type="markdown",body="## Recipient age remains a stable null in the count analysis\n\nAcross eight Poisson and negative-binomial specifications, rate ratios ranged from 0.842 to 0.925 and none excluded 1.",sourceId="spec"),
  list(id="age_chart_block",type="chart",chartId="recipient_age_curve"),
  list(id="permutation_heading",type="markdown",body="## Global permutation inference confirms the age nulls\n\nFive hundred null datasets were attempted. Twenty younger-kin null curves contained at least one non-estimable sparse-kin model, leaving 480 complete 60-specification curves; all 500 recipient-age curves were complete. No median, dominant-sign share, or significant dominant-sign share was unusual under its null distribution.",sourceId="permutation"),
  list(id="permutation_table_block",type="table",tableId="permutation_table"),
  list(id="scope",type="markdown",body="## Scope and definitions\n\nThe reanalysis retains 75 district members as possible recipients but treats only the 30 interviewed license owners as observed givers. This yields 2,220 eligible directed dyads and 71 reported gifts. The 45 non-interviewed outgoing rows are masked as unobserved, not coded as zero. A gift is a reported recent material transfer; same-siida denotes shared summer herding-group membership."),
  list(id="methods",type="markdown",body="## Model specification and validation\n\n**STRAND.** A directed binary SRM estimates sender, recipient, dyadic, reciprocity, relatedness, and same-siida effects. A second STRAND fit combines SRM terms with a stochastic block model defined by summer siida. Four chains retained 4,000 post-warmup draws; both fits had zero divergences and zero maximum-treedepth hits.\n\n**BISoN.** Directed edge probabilities use the conjugate binary BISoN model and propagate 20 posterior network draws into a crossed sender/recipient Bayesian regression. The primary sparse prior is Beta(1,20); Beta(1,1) is a sensitivity.\n\n**Specification curves.** The focal within-kin estimand is recipient age minus giver age per decade, so negative values support the hypothesis. Specifications vary kin threshold, controls, logit/probit link, and giver/recipient dependence structure. A secondary count multiverse varies Poisson versus negative binomial and adjustment sets."),
  list(id="limits",type="markdown",body="## Limitations and robustness\n\nThe nomination instrument capped each giver at one to three gifts, so independent Bernoulli edge models do not reproduce the row-sum choice process. BISoN is designed to benefit from repeated observation effort, whereas every eligible dyad here contributes one binary record. Genetic relatedness is missing for 450 of 2,220 eligible dyads and the primary network fits reproduce the legacy zero fill while retaining a missingness flag. Thirty percent of younger-kin random-effect specifications were singular, but conditional-logit and crossed-effect alternatives lead to the same null conclusion. The evidence supports association, not causal effects."),
  list(id="next",type="markdown",body="## Recommended next steps\n\n1. Treat STRAND as the primary contemporary network analysis and BISoN as a measurement-uncertainty stress test.\n2. Refit relatedness using multiple imputation or a masked missing-data model instead of legacy zero fill.\n3. For new fieldwork, record repeated observation windows and uncapped gift events so BISoN can learn dyad-specific uncertainty.\n4. Add a sender-stratified choice model that conditions exactly on each giver's nomination count."),
  list(id="questions",type="markdown",body="## Further questions\n\nWould the same-siida result persist across seasons or after migration between siidas? Are gifts reciprocated over longer time windows? Does the age pattern differ for vertical versus collateral kin, or by gift type and value?")
)

artifact <- list(
  surface="report",
  manifest=list(version=1,surface="report",title=title,description="Technical reanalysis of social-network and non-network hypotheses.",generatedAt=format(Sys.time(),"%Y-%m-%dT%H:%M:%SZ",tz="UTC"),cards=cards,charts=charts,tables=tables,sources=sources,blocks=blocks),
  snapshot=list(version=1,generatedAt=format(Sys.time(),"%Y-%m-%dT%H:%M:%SZ",tz="UTC"),status="ready",datasets=list(qa=qa,strand_effects=strand_effects,bison_effects=bison_effects,younger_curve=younger_chart,recipient_age_curve=age_chart,younger_summary=younger_summary,recipient_age_summary=age_summary,strand_contrast=strand_contrast,global_tests=global_tests)),
  sources=sources
)
jsonlite::write_json(artifact,file.path(analysis_root,"artifact.json"),auto_unbox=TRUE,pretty=TRUE,na="null",digits=10)

session <- capture.output(sessionInfo())
write_lines(session,file.path(analysis_root,"session-info.txt"))
message("Wrote artifact.json and session-info.txt")
