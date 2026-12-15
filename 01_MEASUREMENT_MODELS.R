# Measurement models and invariance: Tables T11-T16
# Run from the replication package root.
library(lavaan)
library(semTools)
library(dplyr)

path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables, recursive=TRUE, showWarnings=FALSE)

# PART A. Pooled CFA, reliability and individual measurement invariance
local({
emta <- readRDS(file.path(path_data, "emta.rds"))

################################################################################
# SECTION 1. MEASUREMENT MODEL
################################################################################
constructs <- list(
  Tax_morale = c("q10","q11","q12","q13"),
  Norms = c("q25","q26","q27"),
  Beliefs = c("q19","q20","q2","q36","q37"),
  EMTA = c("q40","q50","q60","q70","q80"),
  Knowledge = c("q1","q3","q18")
)
items <- unlist(constructs, use.names=FALSE)
stopifnot(all(c(items,"year") %in% names(emta)))
stopifnot(nrow(emta)==7597)
stopifnot(!anyNA(emta[,c(items,"year")]))
emta[items] <- lapply(emta[items], function(x)
  ordered(as.numeric(as.character(x))))
emta$year <- factor(emta$year)

syntax <- vapply(names(constructs), function(f)
  paste(f,"=~",paste(constructs[[f]],collapse=" + ")),
  character(1))
model <- paste(syntax, collapse="\n")

################################################################################
# SECTION 2. JOINT CFA
################################################################################
fit_cfa <- cfa(model, data=emta, ordered=items,
               estimator="WLSMV", parameterization="theta",
               std.lv=TRUE)
stopifnot(lavInspect(fit_cfa,"converged"))

fit_indices <- c("chisq.scaled","df.scaled","pvalue.scaled",
                 "cfi.scaled","tli.scaled","rmsea.scaled","srmr")
cfa_fit <- fitMeasures(fit_cfa,fit_indices)
print(round(cfa_fit,3))
print(lavInspect(fit_cfa,"post.check"))

loadings <- standardizedSolution(fit_cfa) %>%
  filter(op=="=~") %>%
  select(Factor=lhs, Indicator=rhs,
         Loading=est.std, SE=se, pvalue)

latent_cor <- lavInspect(fit_cfa,"cor.lv")
print(loadings)
print(round(latent_cor,3))

################################################################################
# SECTION 3. RELIABILITY
################################################################################
reliability <- bind_rows(lapply(names(constructs), function(f) {
  x <- emta[,constructs[[f]],drop=FALSE]
  R <- lavCor(x, ordered=names(x), output="cor")
  k <- ncol(R)
  alpha <- k/(k-1)*(1-k/sum(R))
  data.frame(Construct=f, Items=k, Alpha=alpha)
}))
omega <- compRelSEM(fit_cfa, ord.scale=FALSE)
reliability$Omega <- unname(omega[reliability$Construct])
print(reliability)

################################################################################
# SECTION 4. MEASUREMENT INVARIANCE
################################################################################
constraints <- list(
  Configural = "",
  Thresholds = "thresholds",
  Loadings = c("thresholds","loadings"),
  Intercepts = c("thresholds","loadings","intercepts")
)

fit_invariance <- function(f, equal="", partial="") {
  message("Estimating ",f,": ",paste(equal,collapse=", "))
  syn <- measEq.syntax(
    configural.model=syntax[[f]],
    data=emta,
    ordered=constructs[[f]],
    group="year",
    parameterization="theta",
    ID.fac="std.lv",
    ID.cat="Wu.Estabrook.2016",
    group.equal=equal,
    group.partial=partial
  )
  cfa(as.character(syn), data=emta,
      group="year", ordered=constructs[[f]],
      estimator="WLSMV", parameterization="theta")
}

invariance_models <- setNames(lapply(names(constructs), function(f) {
  lapply(constraints, function(eq) fit_invariance(f,eq))
}), names(constructs))

################################################################################
# SECTION 5. INVARIANCE RESULTS
################################################################################
extract_invariance <- function(f) {
  fits <- invariance_models[[f]]
  bind_rows(lapply(names(fits), function(m) {
    fit <- fits[[m]]
    converged <- lavInspect(fit,"converged")
    fm <- if(converged) fitMeasures(fit,fit_indices) else
      setNames(rep(NA_real_,length(fit_indices)),fit_indices)
    data.frame(
      Construct=f, Model=m,
      Converged=converged,
      Admissible=if(converged) lavInspect(fit,"post.check") else FALSE,
      Chi2=unname(fm["chisq.scaled"]),
      df=unname(fm["df.scaled"]),
      CFI=unname(fm["cfi.scaled"]),
      TLI=unname(fm["tli.scaled"]),
      RMSEA=unname(fm["rmsea.scaled"]),
      SRMR=unname(fm["srmr"])
    )
  })) %>%
    mutate(
      Delta_CFI=CFI-lag(CFI),
      Delta_RMSEA=RMSEA-lag(RMSEA),
      Delta_SRMR=SRMR-lag(SRMR)
    )
}
invariance <- bind_rows(lapply(names(constructs),extract_invariance))
print(as.data.frame(invariance),digits=4,row.names=FALSE)

# WLSMV-adjusted nested model comparisons
lrt <- lapply(invariance_models,function(fits) {
  if(all(vapply(fits,function(x)
    lavInspect(x,"converged"),logical(1)))) {
    do.call(lavTestLRT,unname(fits))
  } else NULL
})
print(lrt)

################################################################################
# SECTION 6. SAVE RESULTS
################################################################################
write.csv(loadings,file.path(path_tables,"measurement_loadings.csv"),
          row.names=FALSE)
write.csv(latent_cor,file.path(path_tables,"measurement_correlations.csv"))
write.csv(reliability,file.path(path_tables,"measurement_reliability.csv"),
          row.names=FALSE)
write.csv(invariance,file.path(path_tables,"measurement_invariance.csv"),
          row.names=FALSE)

saveRDS(list(
  cfa=fit_cfa,
  cfa_fit=cfa_fit,
  loadings=loadings,
  correlations=latent_cor,
  reliability=reliability,
  invariance_models=invariance_models,
  invariance=invariance,
  lrt=lrt
),file.path(path_tables,"measurement_models.rds"))
})

# PART B. Joint measurement invariance
local({
emta <- readRDS(file.path(path_data,"emta.rds"))

################################################################################
# SECTION 1. MODEL SPECIFICATIONS
################################################################################
constructs <- list(
  Tax_morale=c("q10","q11","q12","q13"),
  Norms=c("q25","q26","q27"),
  Beliefs=c("q19","q20","q2","q36","q37"),
  EMTA=c("q40","q50","q60","q70","q80"),
  Knowledge=c("q1","q3","q18")
)
models <- list(
  Baseline=c("Tax_morale","Norms"),
  Extended=names(constructs)
)
items <- unlist(constructs,use.names=FALSE)
stopifnot(!anyNA(emta[,c(items,"year")]))
emta[items] <- lapply(emta[items],function(x)
  ordered(as.numeric(as.character(x))))
emta$year <- factor(emta$year)

constraints <- list(
  Configural="",
  Thresholds="thresholds",
  Loadings=c("thresholds","loadings"),
  Intercepts=c("thresholds","loadings","intercepts")
)

################################################################################
# SECTION 2. MODEL ESTIMATION
################################################################################
fit_one <- function(model_name,equal="",partial="") {
  active <- models[[model_name]]
  indicators <- unlist(constructs[active],use.names=FALSE)
  syntax <- paste(vapply(active,function(f)
    paste(f,"=~",paste(constructs[[f]],collapse=" + ")),
    character(1)),collapse="\n")
  message("Estimating ",model_name,": ",paste(equal,collapse=", "))
  syn <- measEq.syntax(
    configural.model=syntax,
    data=emta,
    ordered=indicators,
    group="year",
    parameterization="theta",
    ID.fac="std.lv",
    ID.cat="Wu.Estabrook.2016",
    group.equal=equal,
    group.partial=partial
  )
  cfa(as.character(syn),data=emta,
      group="year",ordered=indicators,
      estimator="WLSMV",parameterization="theta")
}

results <- setNames(lapply(names(models),function(m) {
  lapply(constraints,function(eq) fit_one(m,eq))
}),names(models))

################################################################################
# SECTION 3. EXTRACT RESULTS
################################################################################
indices <- c("chisq.scaled","df.scaled","cfi.scaled",
             "tli.scaled","rmsea.scaled","srmr")

extract_results <- function(m) {
  fits <- results[[m]]
  bind_rows(lapply(names(fits),function(s) {
    fit <- fits[[s]]
    converged <- lavInspect(fit,"converged")
    fm <- if(converged) fitMeasures(fit,indices) else
      setNames(rep(NA_real_,length(indices)),indices)
    data.frame(
      Specification=m,
      Model=s,
      Converged=converged,
      Admissible=if(converged) lavInspect(fit,"post.check") else FALSE,
      Chi2=unname(fm["chisq.scaled"]),
      df=unname(fm["df.scaled"]),
      CFI=unname(fm["cfi.scaled"]),
      TLI=unname(fm["tli.scaled"]),
      RMSEA=unname(fm["rmsea.scaled"]),
      SRMR=unname(fm["srmr"])
    )
  })) %>%
    mutate(
      Delta_CFI=CFI-lag(CFI),
      Delta_RMSEA=RMSEA-lag(RMSEA),
      Delta_SRMR=SRMR-lag(SRMR)
    )
}

invariance <- bind_rows(lapply(names(models),extract_results))

################################################################################
# SECTION 4. NESTED MODEL COMPARISONS
################################################################################
# lrt <- lapply(results,function(fits) {
#   if(all(vapply(fits,function(x)
#     lavInspect(x,"converged"),logical(1)))) {
#     do.call(lavTestLRT,unname(fits))
#   } else NULL
# })

lrt <- NULL

################################################################################
# SECTION 5. SAVE AND PRINT RESULTS
################################################################################
write.csv(invariance,
          file.path(path_tables,"measurement_invariance_joint.csv"),
          row.names=FALSE)

saveRDS(list(models=results,invariance=invariance,lrt=lrt),
        file.path(path_tables,"measurement_invariance_joint.rds"))

options(width=220)
print(as.data.frame(invariance),digits=4,row.names=FALSE)
print(lrt)
})



# PART C. Export saved measurement results to Word (no re-estimation)
local({
library(lavaan)
library(dplyr)
library(tibble)
library(officer)
library(flextable)
path_data <- "Data"
path_tables <- "Output"
titles <- c(
  "11"="Table T11. Standardised factor loadings",
  "12"="Table T12. Correlations of latent factors",
  "13"="Table T13. Internal consistency of latent factors",
  "14"="Table T14. Confirmatory factor analysis: model fit",
  "15"="Table T15. Measurement invariance across survey years: individual constructs",
  "16"="Table T16. Measurement invariance across survey years: joint measurement models"
)

notes <- c(
  "11"="Notes: Standardised factor loadings and standard errors from the pooled ordinal CFA estimated using WLSMV with theta parameterisation. All factor loadings are statistically significant (p < 0.001).",
  "12"="Note: Correlations between latent factors in the pooled CFA model.",
  "13"="Notes: Cronbach's alpha is computed using polychoric correlations. McDonald's omega is based on the ordinal CFA model and computed on the underlying continuous response scale. Values above 0.7 are typically interpreted as acceptable internal consistency.",
  "14"="Note: Five-factor ordinal CFA estimated using WLSMV with theta parameterisation.",
  "15"="Notes: Multi-group CFA across six survey waves (2018-2023) using WLSMV with theta parameterisation. The configural model imposes the same factor structure across years. Subsequent models impose equality constraints on thresholds, factor loadings and intercepts cumulatively. Changes in fit indices are calculated relative to the preceding model.",
  "16"="Notes: Multi-group CFA across six survey waves (2018-2023) using WLSMV with theta parameterisation. The configural model imposes the same factor structure across years. Subsequent models impose equality constraints on thresholds, factor loadings and intercepts cumulatively. Changes in fit indices are calculated relative to the preceding model."
)


fmt <- function(x,d=2) ifelse(is.na(x),"",formatC(x,format="f",digits=d))
main <- tribble(
  ~ID,~Factor,~Variable,~var,
  "C1","Compliance","Self-reported compliance","bq34",
  "C2","Compliance","Compliance on time","bq3435",
  "C3","Compliance","Perceived share of compliant taxpayers (%)","q32",
  "I1","Intentions","Income tax","banti",
  "I2","Intentions","Tax incentives","bsirje",
  "I3","Intentions","Excise tax","bvello",
  "I4","Intentions","All three vignettes","bint",
  "I5","Intentions","Tax incentives and excise tax","bint2",
  "A1","Attitudes","Important obligation","q10",
  "A2","Attitudes","Feeling bad if evading taxes","q11",
  "A3","Attitudes","Disapproval of shadow work","q12",
  "A4","Attitudes","Disapproval of shadow purchases","q13",
  "N1","Subjective norms","Normative expectations","q25",
  "N2","Subjective norms","Empirical expectations","q26",
  "N3","Subjective norms","Loss of respect","q27",
  "P1","PBC","Probability of audit","q15",
  "S1","Actual control","Self-employed","selfemp")
extended <- tribble(
  ~ID,~Factor,~Variable,~var,
  "B1","Beliefs","Fairness of tax system","q19",
  "B2","Beliefs","Improved fairness of tax system","q20",
  "B3","Beliefs","Provision of public services","q2",
  "B4","Beliefs","Trust in government","q36",
  "B5","Beliefs","Satisfaction with public services","q37",
  "E1","EMTA","Unreliable - reliable","q40",
  "E2","EMTA","Inefficient - efficient","q50",
  "E3","EMTA","Rigid - cooperative","q60",
  "E4","EMTA","Control - advice","q70",
  "E5","EMTA","Unfair - fair","q80",
  "K1","Knowledge","Knowledge of tax system","q1",
  "K2","Knowledge","Knowledge of paying taxes","q3",
  "K3","Knowledge","Comprehensibility of tax system","q18")
meta <- bind_rows(main,extended)
export <- function(number,tab,landscape=FALSE) {
  doc <- read_docx()
  doc <- body_set_default_section(doc,value=table_section(landscape))
  doc <- add_stat_table(doc,tab,titles[[as.character(number)]],
                        notes[[as.character(number)]],landscape)
  print(doc,target=file.path(path_tables,paste0("Table_T",number,".docx")))
}
table_section <- function(landscape=FALSE) {
  prop_section(page_size=page_size(width=8.27,height=11.69,
    orient=if(landscape) "landscape" else "portrait"),
    page_margins=page_mar(top=.7,bottom=.7,left=.7,right=.7),type="nextPage")
}
add_stat_table <- function(doc,tab,title,note,landscape=FALSE) {
  size <- 11
  tab <- as.data.frame(tab,check.names=FALSE)
  ft <- flextable(tab) %>%
    border_remove() %>%
    hline_top(border=fp_border(color="black",width=.5),part="header") %>%
    hline_bottom(border=fp_border(color="black",width=.5),part="header") %>%
    hline_bottom(border=fp_border(color="black",width=.5),part="body") %>%
    font(fontname="Times New Roman",part="all") %>%
    fontsize(size=size,part="all") %>%
    bold(bold=FALSE,part="all") %>%
    line_spacing(space=1,part="all") %>%
    padding(padding.top=0,padding.bottom=0,part="all") %>%
    align(align="center",part="all") %>%
    align(j=1,align="left",part="all") %>%
    autofit()
  
  if(landscape) ft <- fit_to_width(ft,max_width=10.29)
  doc <- body_add_fpar(doc,fpar(ftext(title,fp_text(font.family="Times New Roman",font.size=12))))
  doc <- body_add_flextable(doc,ft,align="left")
  label <- sub(":.*$","",note)
  doc <- body_add_fpar(doc,fpar(
    ftext(label,fp_text(font.family="Times New Roman",font.size=9,italic=TRUE)),
    ftext(sub("^[^:]+", "", note),fp_text(font.family="Times New Roman",font.size=9))))
  doc
}

locate <- function(filename) {
  p <- file.path(c(path_tables,path_data),filename)
  p <- p[file.exists(p)]
  if(!length(p)) stop("Saved result not found: ",filename,". Check path_tables/path_data.")
  if(length(p)>1) message("Using ",p[1]," (also found in another directory)")
  p[1]
}
read_result <- function(filename) read.csv(locate(filename),check.names=FALSE,stringsAsFactors=FALSE)
format_result <- function(x) {
  x <- as.data.frame(x,check.names=FALSE)
  for(j in names(x)) if(is.numeric(x[[j]])) {
    if(grepl("^(N|nobs|df|Items)$",j,ignore.case=TRUE)) x[[j]] <- fmt(x[[j]],0) else x[[j]] <- fmt(x[[j]],3)
  }
  x
}
# Read standardised loadings directly from the saved CFA; no re-estimation.
library(lavaan)
measurement_results <- readRDS(locate("measurement_models.rds"))
fit_cfa <- measurement_results$cfa
stopifnot(inherits(fit_cfa,"lavaan"))
ss <- standardizedSolution(fit_cfa)
ss <- ss[ss$op=="=~",]
idx <- match(ss$rhs,meta$var)
stopifnot(!anyNA(idx),!anyDuplicated(idx),nrow(ss)==20)
loadings <- data.frame(Indicator=meta$ID[idx],Factor=meta$Factor[idx],
                       Loading=ss$est.std,SE=ss$se)
loadings <- loadings[order(idx),]
stopifnot(all(ss$pvalue<.001))
loadings$Factor[loadings$Factor=="Subjective norms"] <- "Norms"
export(11,format_result(loadings))
################################################################################
# SECTION 9. LATENT CORRELATIONS
################################################################################
correlations <- lavInspect(fit_cfa,"cor.lv")
stopifnot(is.matrix(correlations),nrow(correlations)==ncol(correlations))
corr_tab <- data.frame(Factor=rownames(correlations),
                       format_result(as.data.frame(correlations)),check.names=FALSE)
for(j in seq_len(nrow(corr_tab))) {
  if(j<nrow(corr_tab)) corr_tab[j,(j+2):ncol(corr_tab)] <- ""
}
names(corr_tab)[names(corr_tab)=="Tax_morale"] <- "Attitudes"
corr_tab$Factor[corr_tab$Factor=="Tax_morale"] <- "Attitudes"
export(12,corr_tab)

################################################################################
# SECTION 10. MEASUREMENT INVARIANCE
################################################################################
individual <- read_result("measurement_invariance.csv")
joint <- read_result("measurement_invariance_joint.csv")

prepare_invariance <- function(x) {
  stopifnot(all(c("Converged","Admissible") %in% names(x)),
            all(x$Converged),all(x$Admissible))
  x <- x %>%
    select(-any_of(c("Converged","Admissible")))
  x <- format_result(x)
  names(x) <- sub("^Delta_","\u0394",names(x))
  if("Construct" %in% names(x)) x$Construct[x$Construct=="Tax_morale"] <- "Attitudes"
  x
}

export(15,prepare_invariance(individual),TRUE)
export(16,prepare_invariance(joint),TRUE)

################################################################################
library(lavaan)

measurement_results <- readRDS(locate("measurement_models.rds"))
fit_cfa <- measurement_results$cfa
stopifnot(inherits(fit_cfa,"lavaan"))

fm_cfa <- fitMeasures(fit_cfa)

tab_cfa_fit <- tibble(
  Statistic=c(
    "Chi-squared",
    "Degrees of freedom",
    "p-value",
    "CFI",
    "TLI",
    "RMSEA",
    "SRMR",
    "Number of observations"
  ),
  Value=c(
    fmt(fm_cfa["chisq.scaled"],2),
    fmt(fm_cfa["df.scaled"],0),
    ifelse(fm_cfa["pvalue.scaled"]<.001,
           "<0.001",fmt(fm_cfa["pvalue.scaled"],3)),
    fmt(fm_cfa["cfi.scaled"],3),
    fmt(fm_cfa["tli.scaled"],3),
    fmt(fm_cfa["rmsea.scaled"],3),
    fmt(fm_cfa["srmr"],3),
    as.character(sum(lavInspect(fit_cfa,"nobs")))
  )
)

export(14,tab_cfa_fit)

################################################################################
reliability <- read_result("measurement_reliability.csv")
constructs <- c("Tax_morale","Norms","Beliefs","EMTA","Knowledge")
stopifnot(setequal(reliability$Construct,constructs),!anyDuplicated(reliability$Construct))
reliability <- reliability[match(constructs,reliability$Construct),]

tab_reliability <- data.frame(
  Factor=dplyr::recode(reliability$Construct,Tax_morale="Attitudes",Norms="Subjective norms"),
  `Number of items`=reliability$Items,
  `Cronbach's alpha`=fmt(reliability$Alpha,3),
  `McDonald's omega`=fmt(reliability$Omega,3),
  check.names=FALSE
)

export(13,tab_reliability)
})
