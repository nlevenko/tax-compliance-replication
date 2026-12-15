# Replication package: empirical analysis (Tables 2-6 and T17-T20).
# Run from the project root. Each block has its own local environment.
# Intermediate model objects are retained in Output for reproducibility.
stopifnot(file.exists(file.path("Data", "emta.rds")))
dir.create("Output", recursive=TRUE, showWarnings=FALSE)

# Baseline SEM: Table 2
local({
################################################################################
# SEM: BASELINE MODELS WITH AND WITHOUT BELIEFS
################################################################################
library(dplyr)
library(tidyr)
library(tibble)
library(lavaan)
library(officer)
library(flextable)
library(future.apply)
path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables,recursive=TRUE,showWarnings=FALSE)
emta <- readRDS(file.path(path_data,"emta.rds"))

################################################################################
# SECTION 1. EDIT HERE ONLY
################################################################################
# Latent factors and their indicators. Names at left are used in paths below.
factors <- c(
  Norms="q25 + q26 + q27",
  Tax_morale="q10 + q11 + q12 + q13",
  EMTA="q40 + q50 + q60 + q70 + q80",
  Beliefs="q19 + q20 + q2 + q37 + q36",
  Knowledge="q1 + q3 + q18"
)

# Each model has an intentions equation, extra structural paths, and compliance controls.
# Move factors by editing these strings. Factors used in paths are included automatically.
models <- list(
  m1=list(label="Parsimonious",intentions="Norms + Tax_morale + q15",actual=FALSE,socio=FALSE,year_fe=FALSE,risk_compliance=FALSE),
  m2=list(label="Add year FE",intentions="Norms + Tax_morale + q15",actual=FALSE,socio=FALSE,year_fe=TRUE,risk_compliance=FALSE),
  m3=list(label="Add actual control",intentions="Norms + Tax_morale + q15",actual=TRUE,socio=FALSE,year_fe=TRUE,risk_compliance=FALSE),
  m4=list(label="Add PBC -> Compliance",intentions="Norms + Tax_morale + q15",actual=TRUE,socio=FALSE,year_fe=TRUE,risk_compliance=TRUE),
  m5=list(label="Add socio-dem controls",intentions="Norms + Tax_morale + q15",actual=TRUE,socio=TRUE,year_fe=TRUE,risk_compliance=FALSE)
)
# Readable labels and table ordering. Unknown paths get automatic labels.
labels <- c(Norms="Norms",Tax_morale="Moral attitudes",EMTA="EMTA",Beliefs="Beliefs",Knowledge="Knowledge",q15="PBC",banti="Intentions",selfemp="Actual control",channel="Channel")
row_order <- c(
  "EMTA -> Norms",
  "Beliefs -> Moral attitudes",
  "Knowledge -> PBC",
  "Norms",
  "Moral attitudes",
  "PBC",
  "Intentions",
  "Perceived audit risk -> Compliance",
  "Actual control",
  "Channel"
)
################################################################################
# SECTION 2. DATA PREPARATION (normally leave unchanged)
################################################################################
indicators <- unique(unlist(regmatches(paste(factors,collapse=" + "),gregexpr("\\bq[0-9]+\\b",paste(factors,collapse=" + ")))))
socio_vars <- c("young","adult","sugu","rahvus","haridus","coping")
required <- c(indicators,"q15","banti","bq34","channel","selfemp","year",socio_vars)
missing <- setdiff(required,names(emta))
if(length(missing)) stop("Missing variables: ",paste(missing,collapse=", "))
emta[indicators] <- lapply(emta[indicators],ordered)
emta$q15 <- as.numeric(as.character(emta$q15))
for(v in c("channel","selfemp",socio_vars)) emta[[v]] <- as.numeric(as.character(emta[[v]]))
emta$year <- as.character(emta$year)
years <- sort(unique(na.omit(emta$year)))
if(length(years)<2) stop("At least two years required for year FE")
year_vars <- paste0("year_fe_",make.names(years[-1]))
for(i in seq_along(year_vars)) emta[[year_vars[i]]] <- as.integer(emta$year==years[i+1])
message("Reference year: ",years[1])

################################################################################
# SECTION 3. AUTOMATIC SYNTAX AND ESTIMATION
################################################################################
# Find latent factors referenced in the model (including in the RHS of paths).
make_syntax <- function(spec,dv="bq34") {
  rhs_comp <- c("banti",if(spec$actual) "selfemp","channel",if(spec$year_fe) year_vars,if(spec$socio) socio_vars,if(spec$risk_compliance) "q15")
  structural <- c(spec$paths,paste0("banti ~ ",spec$intentions),paste0(dv," ~ ",paste(rhs_comp,collapse=" + ")))
  used <- names(factors)[vapply(names(factors),function(f) any(grepl(paste0("\\b",f,"\\b"),structural)),logical(1))]
  measurement <- paste0(used," =~ ",unname(factors[used]))
  paste(c(measurement,structural),collapse="\n")
}
fit_one <- function(id,dv="bq34") {
  syntax <- make_syntax(models[[id]],dv)
  active <- names(factors)[vapply(names(factors),function(f) grepl(paste0("\\b",f,"\\b"),syntax),logical(1))]
  item_names <- unique(unlist(regmatches(paste(factors[active],collapse=" + "),gregexpr("\\bq[0-9]+\\b",paste(factors[active],collapse=" + ")))))
  ord <- unique(c(item_names,"banti",dv))
  message("Estimating ",id," | DV=",dv)
  fit <- lavaan::sem(syntax,data=emta,estimator="WLSMV",parameterization="theta",ordered=ord)
  list(fit=fit,syntax=syntax,converged=isTRUE(lavaan::lavInspect(fit,"converged")))
}
future::plan(future::multisession,workers=4)
results <- tryCatch(setNames(future.apply::future_lapply(names(models),fit_one,future.seed=TRUE),names(models)),finally=future::plan(future::sequential))
valid_fit <- function(x) {
  if(!isTRUE(x$converged)) return(FALSE)
  pe <- lavaan::parameterEstimates(x$fit)
  all(is.finite(pe$se[pe$op %in% c("~","=~")]))
}
status <- sapply(results,function(x) c(converged=x$converged,valid_se=valid_fit(x)))
print(status)
saveRDS(results,file.path(path_tables,"sem_baseline_models.rds"))
if(!all(vapply(results,valid_fit,logical(1)))) stop("Some models did not converge or have invalid standard errors; results saved, table not generated")

################################################################################
# SECTION 4. TABLE 2. BASELINE SEM RESULTS
################################################################################

# Extract standardised coefficients and standard errors
extract_one <- function(res, model_id) {
  fit <- res$fit
  p <- lavaan::standardizedSolution(fit, type = "std.all", se = TRUE)
  
  coefs <- p %>%
    filter(op == "~",
           !grepl("^year_fe_", rhs),
           !rhs %in% socio_vars,
           rhs != "channel") %>%
    mutate(
      Path = case_when(
        lhs == "banti" & rhs == "Norms"      ~ "Subjective norms",
        lhs == "banti" & rhs == "Tax_morale" ~ "Attitudes",
        lhs == "banti" & rhs == "q15"        ~ "PBC",
        lhs == "bq34"  & rhs == "banti"      ~ "Intentions",
        lhs == "bq34"  & rhs == "selfemp"    ~ "Actual control",
        lhs == "bq34"  & rhs == "q15"        ~ "PBC",
        TRUE ~ rhs
      ),
      Panel = if_else(lhs == "banti",
                      "Intentions model", "Compliance model"),
      stars = case_when(
        pvalue < .001 ~ "***",
        pvalue < .01  ~ "**",
        pvalue < .05  ~ "*",
        TRUE ~ ""
      ),
      estimate = paste0(sprintf("%.3f", est.std), stars),
      stderr = paste0("(", sprintf("%.3f", se), ")")
    ) %>%
    select(Panel, Path, estimate, stderr)
  
  fm <- lavaan::fitMeasures(fit)
  r2 <- lavaan::inspect(fit, "r2")
  stats <- tibble(
    Panel = "Model fit",
    Path = c("CFI", "TLI", "RMSEA", "SRMR",
             "R2 intentions", "R2 compliance", "Number of observations"),
    estimate = c(
      sprintf("%.3f", fm["cfi.scaled"]),
      sprintf("%.3f", fm["tli.scaled"]),
      sprintf("%.3f", fm["rmsea.scaled"]),
      sprintf("%.3f", fm["srmr"]),
      sprintf("%.3f", r2["banti"]),
      sprintf("%.3f", r2["bq34"]),
      as.character(lavaan::lavInspect(fit, "nobs"))
    ),
    stderr = ""
  )
  bind_rows(coefs, stats) %>% mutate(model_id = model_id)
}

all_output <- bind_rows(
  lapply(names(results), function(id) extract_one(results[[id]], id))
)

# Define table structure
row_template <- tibble(
  Panel = c(rep("Intentions model", 3),
            rep("Compliance model", 3),
            rep("Model fit", 7)),
  Path = c(
    "Attitudes", "Subjective norms", "PBC",
    "Intentions", "Actual control", "PBC",
    "CFI", "TLI", "RMSEA", "SRMR",
    "R2 intentions", "R2 compliance", "Number of observations"
  ),
  row_order = 1:13
)

coef_table <- all_output %>%
  inner_join(row_template, by = c("Panel", "Path")) %>%
  pivot_longer(c(estimate, stderr),
               names_to = "kind", values_to = "value") %>%
  mutate(
    kind = factor(kind, levels = c("estimate", "stderr")),
    display = if_else(kind == "estimate", Path, "")
  ) %>%
  select(Panel, row_order, kind, display, model_id, value) %>%
  pivot_wider(names_from = model_id, values_from = value) %>%
  arrange(row_order, kind) %>%
  mutate(across(all_of(names(models)), ~ replace_na(.x, ""))) %>%
  filter(kind == "estimate" |
           if_any(all_of(names(models)), ~ .x != ""))

# Add panel headings
empty_row <- function(label) {
  out <- as_tibble(as.list(setNames(
    rep("", length(models) + 1),
    c("display", names(models))
  )))
  out$display <- label
  out
}

get_panel <- function(panel) {
  coef_table %>%
    filter(Panel == panel) %>%
    arrange(row_order, kind) %>%
    select(display, all_of(names(models)))
}

table_data <- bind_rows(
  empty_row("Intentions model"),
  get_panel("Intentions model"),
  empty_row("Compliance model"),
  get_panel("Compliance model"),
  get_panel("Model fit")
)

# Identify panel boundaries
panel_rows <- which(table_data$display %in%
                      c("Intentions model", "Compliance model"))
fit_row <- which(table_data$display == "CFI")

# Format table
thin_line <- fp_border(color = "black", width = 0.5)

ft <- flextable(table_data) %>%
  set_header_labels(
    display = "",
    m1 = "(1)", m2 = "(2)", m3 = "(3)", m4 = "(4)", m5 = "(5)"
  ) %>%
  add_header_row(
    values = c("", "Parsimonious", "Year FE", "Actual\ncontrol\n(baseline)",
               "Direct PBC\nassociation", "Socio-dem.\ncontrols"),
    colwidths = rep(1, 6),
    top = FALSE
  ) %>%
  font(fontname = "Times New Roman", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  bold(bold = FALSE, part = "all") %>%
  color(color = "black", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  align(j = 2:6, align = "center", part = "all") %>%
  valign(valign = "center", part = "all") %>%
  padding(padding.top = 1, padding.bottom = 1,
          padding.left = 2, padding.right = 2, part = "all") %>%
  line_spacing(space = 1, part = "all") %>%
  border_remove() %>%
  hline_top(border = thin_line, part = "header") %>%
  hline(i = 1, border = thin_line, part = "header") %>%
  hline_bottom(border = thin_line, part = "header") %>%
  hline(i = panel_rows[-1] - 1, border = thin_line, part = "body") %>%
  hline(i = fit_row - 1, border = thin_line, part = "body") %>%
  hline_bottom(border = thin_line, part = "body") %>%
  merge_at(i = panel_rows[1], j = 1:6, part = "body") %>%
  merge_at(i = panel_rows[2], j = 1:6, part = "body") %>%
  width(j = 1, width = 1.9) %>%
  width(j = 2:6, width = 0.90) %>%
  set_table_properties(layout = "fixed", align = "left")

# Table notes
notes_text <- ": The first panel presents results for the model with intentions (I1) as the dependent variable, and the second panel reports results for the model with self-reported compliance (C1) as the dependent variable. All compliance equations control for the survey channel. Year fixed effects are included in columns (2)-(5), and actual control is included in columns (3)-(5). Column (4) allows for a direct association between PBC and compliance, while column (5) adds socio-demographic controls to the specification in column (3). The coefficients for the survey channel, year fixed effects, and socio-demographic controls are not reported. All models are estimated using WLSMV. The final panel reports the number of observations and goodness-of-fit measures: Comparative Fit Index (CFI), Tucker-Lewis Index (TLI), Root Mean Square Error of Approximation (RMSEA), Standardised Root Mean Square Residual (SRMR), and R2. Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001."

# Text formatting
title_style <- fp_text(font.family = "Times New Roman",
                       font.size = 12, bold = FALSE, color = "black")
notes_style <- fp_text(font.family = "Times New Roman",
                       font.size=9, color = "black")
notes_label_style <- fp_text(font.family = "Times New Roman",
                             font.size=9, italic = TRUE, color = "black")
paragraph_style <- fp_par(text.align = "left",
                          padding.top = 0, padding.bottom = 0,
                          line_spacing = 1)

# Verify table structure before export
stopifnot(!"Channel" %in% table_data$display)
stopifnot(which(table_data$display == "Actual control") <
            tail(which(table_data$display == "PBC"), 1))

# Export to Word
doc <- read_docx() %>%
  body_add_fpar(
    fpar(ftext("Table 2. Baseline SEM results", title_style),
         fp_p = paragraph_style)
  ) %>%
  body_add_flextable(ft) %>%
  body_add_fpar(
    fpar(ftext("Notes", notes_label_style),
         ftext(notes_text, notes_style),
         fp_p = paragraph_style)
  )

print(doc, target = file.path(path_tables, "Table_2.docx"))
message("Saved: ", file.path(path_tables, "Table_2.docx"))
})

# Sensitivity analysis: Tables 3 and 4
local({
################################################################################
# SECTION 1. MODEL SPECIFICATIONS
################################################################################
library(dplyr)
library(tidyr)
library(tibble)
library(lavaan)
library(officer)
library(flextable)
library(future.apply)
path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables,recursive=TRUE,showWarnings=FALSE)
emta <- readRDS(file.path(path_data,"emta.rds"))
models <- list(
  m1=list(int="banti",dv="bq34",cc=FALSE),
  m2=list(int="banti",dv="bq3435",cc=FALSE),
  m3=list(int="banti",dv="q32",cc=FALSE),
  m4=list(int="banti",dv="bq34",cc=TRUE),
  m5=list(int="bsirje",dv="bq34",cc=FALSE),
  m6=list(int="bvello",dv="bq34",cc=FALSE),
  m7=list(int="bint",dv="bq34",cc=FALSE),
  m8=list(int="Intentions",dv="bq34",cc=FALSE)
)
################################################################################
# SECTION 2. DATA PREPARATION
################################################################################
items <- c("q25","q26","q27","q10","q11","q12","q13")
int_items <- c("banti","bsirje","bvello")
ord_vars <- c(items,int_items,"bint","bq34","bq3435")
num_vars <- c("q15","q32","selfemp","channel")
stopifnot(all(c(ord_vars,num_vars,"year") %in% names(emta)))
emta[ord_vars] <- lapply(emta[ord_vars],function(x) ordered(as.character(x)))
emta[num_vars] <- lapply(emta[num_vars],function(x) as.numeric(as.character(x)))
# Standardise continuous compliance to improve numerical stability
emta$q32 <- as.numeric(scale(emta$q32))
for(v in c(int_items,"bint","bq34","bq3435")) {
  stopifnot(all(na.omit(as.character(emta[[v]])) %in% c("0","1")))
}
stopifnot(length(unique(na.omit(emta$q32)))>2)
# Check the existing combined intention variable against the strict definition.
combined <- do.call(pmin,lapply(emta[int_items],function(x) as.numeric(as.character(x))))
stopifnot(all(as.numeric(as.character(emta$bint))==combined,na.rm=TRUE))
emta$year <- as.character(emta$year)
years <- sort(unique(na.omit(emta$year)))
stopifnot(length(years)>=2)
year_vars <- paste0("year_fe_",make.names(years[-1]))
for(i in seq_along(year_vars)) emta[[year_vars[i]]] <- as.integer(emta$year==years[i+1])
# Follow the previous complete-case rule, using only baseline variables.
cc_vars <- c(items,"q15","banti","bq34","selfemp","channel",year_vars)
keep <- complete.cases(emta[cc_vars]) & !Reduce(`|`,lapply(emta[c(items,"q15")],function(x) as.character(x)=="3"))
emta_cc <- droplevels(emta[which(keep),])
message("Full N: ",nrow(emta),"; complete-case N: ",nrow(emta_cc))
################################################################################
# SECTION 3. ESTIMATION
################################################################################
fit_one <- function(id) {
  spec <- models[[id]]
  int <- spec$int
  dv <- spec$dv
  measurement <- c("Norms =~ q25 + q26 + q27","Tax_morale =~ q10 + q11 + q12 + q13")
  if(int=="Intentions") measurement <- c(measurement,"Intentions =~ banti + bsirje + bvello")
  syntax <- paste(c(measurement,paste0(int," ~ Norms + Tax_morale + q15"),
    paste0(dv," ~ ",paste(c(int,"selfemp","channel",year_vars),collapse=" + "))),collapse="\n")
  ord <- c(items,if(int=="Intentions") int_items else int,if(dv!="q32") dv)
  dat <- if(spec$cc) emta_cc else emta
  message("Estimating ",id)
  fit <- lavaan::sem(syntax,data=dat,estimator="WLSMV",parameterization="theta",ordered=ord)
  list(fit=fit,syntax=syntax,spec=spec,converged=isTRUE(lavInspect(fit,"converged")))
}
future::plan(future::multisession,workers=4)
results <- tryCatch(setNames(future.apply::future_lapply(names(models),fit_one,future.seed=TRUE),names(models)),finally=future::plan(future::sequential))
saveRDS(results,file.path(path_tables,"sem_robustness_models.rds"))
valid_fit <- function(x) {
  if(!x$converged) return(FALSE)
  pe <- parameterEstimates(x$fit)
  isTRUE(lavInspect(x$fit,"post.check")) && all(is.finite(pe$se[pe$op %in% c("~","=~")]))
}
status <- vapply(results,valid_fit,logical(1))
print(status)
if(!all(status)) stop("Invalid model solution; results saved, tables not generated")
################################################################################
# SECTION 4. TABLES
################################################################################
extract_one <- function(res,id) {
  fit <- res$fit
  int <- res$spec$int
  dv <- res$spec$dv
  p <- standardizedSolution(fit,type="std.all",se=TRUE)
  coefs <- p %>% filter(op=="~",rhs %in% c("Tax_morale","Norms","q15",int,"selfemp")) %>%
    mutate(Path=case_when(rhs=="Tax_morale"~"Attitudes",rhs=="Norms"~"Subjective norms",rhs=="q15"~"PBC",rhs==int~"Intentions",rhs=="selfemp"~"Actual control"),
      stars=case_when(pvalue<.001~"***",pvalue<.01~"**",pvalue<.05~"*",TRUE~""),
      estimate=paste0(sprintf("%.3f",est.std),stars),stderr=paste0("(",sprintf("%.3f",se),")")) %>% select(Path,estimate,stderr)
  fm <- fitMeasures(fit)
  r2 <- inspect(fit,"r2")
  stats <- tibble(Path=c("CFI","TLI","RMSEA","SRMR","R2 intentions","R2 compliance","Number of observations"),
    estimate=c(sprintf("%.3f",fm[c("cfi.scaled","tli.scaled","rmsea.scaled","srmr")]),
      if(int %in% names(r2)) sprintf("%.3f",r2[int]) else "",
      if(dv %in% names(r2)) sprintf("%.3f",r2[dv]) else "",as.character(lavInspect(fit,"nobs"))),stderr="")
  bind_rows(coefs,stats) %>% mutate(model_id=id)
}
all_output <- bind_rows(lapply(names(results),function(id) extract_one(results[[id]],id)))
row_order <- c("Attitudes","Subjective norms","PBC","Intentions","Actual control","CFI","TLI","RMSEA","SRMR","R2 intentions","R2 compliance","Number of observations")
make_table <- function(ids,headers,title,notes,filename) {
  n <- length(ids)
  tab <- all_output %>% filter(model_id %in% ids) %>%
    pivot_longer(c(estimate,stderr),names_to="kind",values_to="value") %>%
    filter(!(kind=="stderr" & value=="")) %>%
    mutate(row_order=match(Path,.env$row_order),kind=factor(kind,levels=c("estimate","stderr")),display=if_else(kind=="estimate",Path,"")) %>%
    select(row_order,kind,display,model_id,value) %>% pivot_wider(names_from=model_id,values_from=value) %>%
    arrange(row_order,kind) %>% select(display,all_of(ids)) %>% mutate(across(everything(),~replace_na(.x,"")))
  heading <- function(label) as_tibble(as.list(setNames(c(label,rep("",n)),c("display",ids))))
  i <- which(tab$display=="Intentions")
  tab <- bind_rows(heading("Intentions model"),tab[seq_len(i-1),],heading("Compliance model"),tab[i:nrow(tab),])
  panel_rows <- which(tab$display %in% c("Intentions model","Compliance model"))
  fit_row <- which(tab$display=="CFI")
  thin <- fp_border(color="black",width=.5)
  ft <- flextable(tab) %>% set_header_labels(values=as.list(setNames(c("",paste0("(",seq_len(n),")")),c("display",ids)))) %>%
    add_header_row(values=c("",headers),colwidths=rep(1,n+1),top=FALSE) %>%
    font(fontname="Times New Roman",part="all") %>% fontsize(size=11,part="all") %>% bold(bold=FALSE,part="all") %>%
    color(color="black",part="all") %>% align(j=1,align="left",part="all") %>% align(j=2:(n+1),align="center",part="all") %>%
    valign(valign="center",part="all") %>% padding(padding.top=1,padding.bottom=1,padding.left=2,padding.right=2,part="all") %>%
    line_spacing(space=1,part="all") %>% border_remove() %>% hline_top(border=thin,part="header") %>% hline(i=1,border=thin,part="header") %>%
    hline_bottom(border=thin,part="header") %>% hline(i=panel_rows[2]-1,border=thin,part="body") %>%
    hline(i=fit_row-1,border=thin,part="body") %>% hline_bottom(border=thin,part="body") %>%
    width(j=1,width=1.9) %>% width(j=2:(n+1),width=4.5/n) %>% set_table_properties(layout="fixed",align="left")
  for(i in panel_rows) ft <- merge_at(ft,i=i,j=seq_len(n+1),part="body")
  common <- paste("All specifications include actual control, survey channel and year fixed effects in the compliance equation.",
    "Coefficients for survey channel and year fixed effects are not reported.",
    "Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001.",
    "All models are estimated using WLSMV. PBC is measured by perceived audit risk, treated as numeric.")
  title_style <- fp_text(font.family="Times New Roman",font.size=12,bold=FALSE,color="black")
  notes_style <- fp_text(font.family="Times New Roman",font.size=9,color="black")
  notes_label <- fp_text(font.family="Times New Roman",font.size=9,italic=TRUE,color="black")
  ps <- fp_par(text.align="left",padding.top=0,padding.bottom=0,line_spacing=1)
  doc <- read_docx() %>% body_add_fpar(fpar(ftext(title,title_style),fp_p=ps)) %>% body_add_flextable(ft) %>%
    body_add_fpar(fpar(ftext("Notes",notes_label),ftext(paste0(": ",notes),notes_style),fp_p=ps))
  print(doc,target=file.path(path_tables,filename))
}
make_table(c("m1","m2","m3","m4"),c("Baseline","Compliance\non time","General\ncompliance","Restricted sample"),
  "Table 3. Sensitivity analysis: alternative compliance measures and sample restrictions", "Column (1) corresponds to column (3) in Table 2. Columns (2) and (3) use compliance on time (C2) and continuous general compliance (C3), respectively. Column (4) uses self-reported compliance (C1) and excludes observations with midpoint responses in the five-category survey items. All specifications include survey channel and year fixed effects in the compliance equation.  The corresponding coefficients are not reported. All models are estimated using WLSMV. Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001.", "Table_3.docx")
make_table(c("m1","m5","m6","m7","m8"),c("Income\ntax","Tax\nincentives","Excise\ntax","Combined\nintentions","Latent\nintentions"),
  "Table 4. Sensitivity analysis: alternative intentions measures", "Column (1) corresponds to column (3) in Table 2. Self-reported compliance (C1) is the dependent variable in all compliance equations. Columns (1)-(3) use the three intention indicators separately. Column (4) uses a binary indicator equal to one if all three intention indicators equal one. Column (5) models intentions as a latent factor measured by the three binary indicators. All specifications include survey channel and year fixed effects in the compliance equation. The corresponding coefficients are not reported. All models are estimated using WLSMV. Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001.", "Table_4.docx")
})

# Taxpayer heterogeneity: Table 5
local({
################################################################################
# SECTION 1. MODEL SPECIFICATIONS
################################################################################
library(dplyr)
library(tidyr)
library(tibble)
library(lavaan)
library(officer)
library(flextable)
library(future.apply)

path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables,recursive=TRUE,showWarnings=FALSE)
emta <- readRDS(file.path(path_data,"emta.rds"))

models <- list(
  m1=list(label="Baseline",types=1:4,intention="banti"),
  m2=list(label="Alternative intentions",types=1:4,intention="bint2"),
  m3=list(label="Consistent",types=c(1,4),intention="bint2"),
  m4=list(label="Inconsistent",types=c(2,3),intention="bint2")
)

################################################################################
# SECTION 2. DATA PREPARATION
################################################################################
items <- c("q25","q26","q27","q10","q11","q12","q13")
num_vars <- c("q15","q32","selfemp","channel","type")
int_items <- c("banti","bsirje","bvello")
stopifnot(all(c(items,num_vars,int_items,"bq34","year") %in% names(emta)))

emta[num_vars] <- lapply(emta[num_vars],
                         function(x) as.numeric(as.character(x)))
emta[int_items] <- lapply(emta[int_items],
                          function(x) as.numeric(as.character(x)))

for(v in int_items) {
  stopifnot(all(na.omit(emta[[v]]) %in% c(0,1)))
}

# Alternative intentions excluding the income tax vignette
emta$bint2 <- pmin(emta$bsirje,emta$bvello)
ord_vars <- c(items,"banti","bint2")
emta[ord_vars] <- lapply(emta[ord_vars],
                         function(x) ordered(as.character(x)))

# Check continuous compliance measure
stopifnot(length(unique(na.omit(emta$q32)))>2)
stopifnot(all(na.omit(emta$q32) >= 0 & na.omit(emta$q32) <= 100))
emta$q32 <- as.numeric(scale(emta$q32))

# Check taxpayer classification
banti_num <- as.numeric(as.character(emta$banti))
bq34_num <- as.numeric(as.character(emta$bq34))
type_check <- case_when(
  banti_num==1 & bq34_num==1 ~ 1,
  banti_num==1 & bq34_num==0 ~ 2,
  banti_num==0 & bq34_num==1 ~ 3,
  banti_num==0 & bq34_num==0 ~ 4,
  TRUE ~ NA_real_
)
stopifnot(all(emta$type==type_check,na.rm=TRUE))
stopifnot(identical(is.na(emta$type),is.na(type_check)))

# Year fixed effects
emta$year <- as.character(emta$year)
years <- sort(unique(na.omit(emta$year)))
year_vars <- paste0("year_fe_",make.names(years[-1]))
for(i in seq_along(year_vars)) {
  emta[[year_vars[i]]] <- as.integer(emta$year==years[i+1])
}

print(table(emta$type,emta$banti,useNA="ifany"))
print(table(emta$type,emta$bint2,useNA="ifany"))

################################################################################
# SECTION 3. ESTIMATION
################################################################################
make_syntax <- function(intention) {
  paste(c(
    "Norms =~ q25 + q26 + q27",
    "Tax_morale =~ q10 + q11 + q12 + q13",
    paste0(intention," ~ Norms + Tax_morale + q15"),
    paste0("q32 ~ ",paste(c(intention,"selfemp","channel",year_vars),
                          collapse=" + "))
  ),collapse="\n")
}

fit_one <- function(id) {
  spec <- models[[id]]
  keep <- !is.na(emta$type) & emta$type %in% spec$types
  dat <- droplevels(emta[which(keep),])
  syntax <- make_syntax(spec$intention)
  ord <- c(items,spec$intention)
  message("Estimating ",id,": ",spec$label,", N = ",nrow(dat))
  fit <- lavaan::sem(
    syntax,data=dat,
    estimator="WLSMV",
    parameterization="theta",
    ordered=ord
  )
  list(fit=fit,syntax=syntax,spec=spec,
       converged=isTRUE(lavInspect(fit,"converged")))
}

future::plan(future::multisession,workers=4)
results <- tryCatch(
  setNames(future.apply::future_lapply(
    names(models),fit_one,future.seed=TRUE),names(models)),
  finally=future::plan(future::sequential)
)

saveRDS(results,file.path(path_tables,"sem_heterogeneity_models.rds"))

# Check model solutions
valid_fit <- function(x) {
  if(!x$converged) return(FALSE)
  pe <- parameterEstimates(x$fit)
  isTRUE(lavInspect(x$fit,"post.check")) &&
    all(is.finite(pe$se[pe$op %in% c("~","=~")]))
}
status <- vapply(results,valid_fit,logical(1))
print(status)
print(sapply(results,function(x) lavInspect(x$fit,"nobs")))
if(!all(status)) {
  stop("Invalid model solution; results saved, table not generated")
}

################################################################################
# SECTION 4. TABLE
################################################################################
extract_one <- function(res,model_id) {
  fit <- res$fit
  intention <- res$spec$intention
  p <- standardizedSolution(fit,type="std.all",se=TRUE)
  coefs <- p %>%
    filter(op=="~",
           rhs %in% c("Tax_morale","Norms","q15",intention,"selfemp")) %>%
    mutate(
      Panel=case_when(
        lhs==intention ~ "Intentions model",
        lhs=="q32"     ~ "Compliance model"
      ),
      Path=case_when(
        rhs=="Tax_morale" ~ "Attitudes",
        rhs=="Norms"      ~ "Subjective norms",
        rhs=="q15"        ~ "PBC",
        rhs==intention    ~ "Intentions",
        rhs=="selfemp"    ~ "Actual control"
      ),
      stars=case_when(
        pvalue<.001 ~ "***",
        pvalue<.01  ~ "**",
        pvalue<.05  ~ "*",
        TRUE ~ ""
      ),
      estimate=paste0(sprintf("%.3f",est.std),stars),
      stderr=paste0("(",sprintf("%.3f",se),")")
    ) %>%
    select(Panel,Path,estimate,stderr)
  fm <- fitMeasures(fit)
  r2 <- inspect(fit,"r2")
  stats <- tibble(
    Panel="Model fit",
    Path=c("CFI","TLI","RMSEA","SRMR",
           "R2 intentions","R2 compliance","Number of observations"),
    estimate=c(
      sprintf("%.3f",fm["cfi.scaled"]),
      sprintf("%.3f",fm["tli.scaled"]),
      sprintf("%.3f",fm["rmsea.scaled"]),
      sprintf("%.3f",fm["srmr"]),
      sprintf("%.3f",r2[intention]),
      sprintf("%.3f",r2["q32"]),
      as.character(lavInspect(fit,"nobs"))
    ),
    stderr=""
  )
  bind_rows(coefs,stats) %>% mutate(model_id=model_id)
}

all_output <- bind_rows(
  lapply(names(results),function(id) extract_one(results[[id]],id))
)

# Define table structure
row_template <- tibble(
  Panel=c(
    rep("Intentions model",3),
    rep("Compliance model",2),
    rep("Model fit",7)
  ),
  Path=c(
    "Attitudes","Subjective norms","PBC",
    "Intentions","Actual control",
    "CFI","TLI","RMSEA","SRMR",
    "R2 intentions","R2 compliance","Number of observations"
  ),
  row_order=1:12
)

coef_table <- all_output %>%
  inner_join(row_template,by=c("Panel","Path")) %>%
  pivot_longer(c(estimate,stderr),
               names_to="kind",values_to="value") %>%
  mutate(
    kind=factor(kind,levels=c("estimate","stderr")),
    display=if_else(kind=="estimate",Path,"")
  ) %>%
  select(Panel,row_order,kind,display,model_id,value) %>%
  pivot_wider(names_from=model_id,values_from=value) %>%
  arrange(row_order,kind) %>%
  mutate(across(all_of(names(models)),~replace_na(.x,""))) %>%
  filter(kind=="estimate" |
           if_any(all_of(names(models)),~.x!=""))

# Add panel headings
empty_row <- function(label) {
  out <- as_tibble(as.list(setNames(
    rep("",length(models)+1),
    c("display",names(models))
  )))
  out$display <- label
  out
}

get_panel <- function(panel) {
  coef_table %>%
    filter(Panel==panel) %>%
    arrange(row_order,kind) %>%
    select(display,all_of(names(models)))
}

panels <- c("Intentions model","Compliance model")
table_data <- bind_rows(
  lapply(panels,function(x)
    bind_rows(empty_row(x),get_panel(x)))
) %>%
  bind_rows(get_panel("Model fit"))

panel_rows <- which(table_data$display %in% panels)
fit_row <- which(table_data$display=="CFI")

# Format table
thin_line <- fp_border(color="black",width=0.5)
ft <- flextable(table_data) %>%
  set_header_labels(
    display="",m1="(1)",m2="(2)",m3="(3)",m4="(4)"
  ) %>%
  add_header_row(
    values=c("","Full sample\n",
             "Full sample\n(alternative intentions)",
             "Consistent","Inconsistent"),
    colwidths=rep(1,5),top=FALSE
  ) %>%
  font(fontname="Times New Roman",part="all") %>%
  fontsize(size=11,part="all") %>%
  bold(bold=FALSE,part="all") %>%
  color(color="black",part="all") %>%
  align(j=1,align="left",part="all") %>%
  align(j=2:5,align="center",part="all") %>%
  valign(valign="center",part="all") %>%
  padding(padding.top=1,padding.bottom=1,
          padding.left=2,padding.right=2,part="all") %>%
  line_spacing(space=1,part="all") %>%
  border_remove() %>%
  hline_top(border=thin_line,part="header") %>%
  hline(i=1,border=thin_line,part="header") %>%
  hline_bottom(border=thin_line,part="header") %>%
  hline(i=panel_rows[-1]-1,border=thin_line,part="body") %>%
  hline(i=fit_row-1,border=thin_line,part="body") %>%
  hline_bottom(border=thin_line,part="body") %>%
  width(j=1,width=1.9) %>%
  width(j=2:5,width=1.125) %>%
  set_table_properties(layout="fixed",align="left")

for(i in panel_rows) {
  ft <- merge_at(ft,i=i,j=1:5,part="body")
}

# Table notes
notes_text <- ": The dependent variable in the compliance equation is general compliance (C3), measured as a percentage. Column (1) presents the specification with intentions measured using the income tax vignette (I1). In columns (2)-(4), intentions are measured using a combined binary indicator equal to one if both I2 and I3 indicate compliance intentions, and zero otherwise. Columns (1) and (2) present results for the full sample, while columns (3) and (4) present results for consistent and inconsistent taxpayers, respectively. All compliance equations include survey channel and year fixed effects. The corresponding coefficients are not reported. All models are estimated using WLSMV. Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001."

# Text formatting
title_style <- fp_text(font.family="Times New Roman",
                       font.size=12,bold=FALSE,color="black")
notes_style <- fp_text(font.family="Times New Roman",
                       font.size=9,color="black")
notes_label_style <- fp_text(font.family="Times New Roman",
                             font.size=9,italic=TRUE,color="black")
paragraph_style <- fp_par(text.align="left",
                          padding.top=0,padding.bottom=0,
                          line_spacing=1)

# Export to Word
doc <- read_docx() %>%
  body_add_fpar(
    fpar(ftext("Table 5. Consistent vs inconsistent taxpayers",
               title_style),fp_p=paragraph_style)
  ) %>%
  body_add_flextable(ft) %>%
  body_add_fpar(
    fpar(ftext("Notes",notes_label_style),
         ftext(notes_text,notes_style),
         fp_p=paragraph_style)
  )

print(doc,target=file.path(path_tables,"Table_5.docx"))
message("Saved: ",file.path(path_tables,"Table_5.docx"))
})

# Multinomial logit: Table 6
local({
################################################################################
# MULTINOMIAL LOGIT: TAXPAYER TYPES AND AVERAGE MARGINAL EFFECTS
################################################################################
library(lavaan)
library(nnet)
library(dplyr)
library(tibble)
library(marginaleffects)
library(officer)
library(flextable)
path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables, recursive=TRUE, showWarnings=FALSE)
emta <- readRDS(file.path(path_data,"emta.rds"))
################################################################################
# SECTION 1. DATA AND CLASSIFICATION
################################################################################
factors <- c(Norms="q25 + q26 + q27", Tax_morale="q10 + q11 + q12 + q13",
             Beliefs="q19 + q20 + q2 + q37 + q36",
             EMTA="q40 + q50 + q60 + q70 + q80", Knowledge="q1 + q3 + q18")
items <- unique(unlist(strsplit(unname(factors)," + ",fixed=TRUE)))
num <- c("banti","bq34","q15","selfemp","channel")
stopifnot(all(c(items,num,"year") %in% names(emta)))
d <- emta %>% mutate(across(all_of(num), ~as.numeric(as.character(.x))),
  tax_type=case_when(banti==1 & bq34==1 ~ "Honest",
                     banti==1 & bq34==0 ~ "Potentially honest",
                     banti==0 & bq34==1 ~ "Potential evader",
                     banti==0 & bq34==0 ~ "Evader"),
  tax_type=factor(tax_type,levels=c("Honest","Potentially honest","Potential evader","Evader")),
  year=factor(year)) %>% filter(!is.na(tax_type))
if("type" %in% names(d)) stopifnot(all(as.character(d$type)==as.character(as.integer(d$tax_type))))
print(table(d$tax_type))
d[items] <- lapply(d[items],function(x) ordered(as.numeric(as.character(x))))
stopifnot(all(na.omit(d$selfemp) %in% 0:1))
################################################################################
# SECTION 2. CFA AND FACTOR SCORES
################################################################################
cfa_syntax <- paste(paste0(names(factors)," =~ ",factors),collapse="\n")
fit_cfa <- cfa(cfa_syntax,data=d,estimator="WLSMV",parameterization="theta",ordered=items)
stopifnot(lavInspect(fit_cfa,"converged"),lavInspect(fit_cfa,"post.check"))
print(fitMeasures(fit_cfa,c("cfi.scaled","tli.scaled","rmsea.scaled","srmr")))
idx <- lavInspect(fit_cfa,"case.idx")
scores <- as.data.frame(lavPredict(fit_cfa))
stopifnot(nrow(scores)==length(idx),all(names(factors) %in% names(scores)))
d <- bind_cols(d[idx,setdiff(names(d),names(factors)),drop=FALSE],scores)
base <- c("Tax_morale","Norms","q15","selfemp")
extra <- c("Beliefs","EMTA","Knowledge")
controls <- c("channel","year")
d <- d[complete.cases(d[,c("tax_type",base,extra,controls)]),]
d <- droplevels(d)
stopifnot(nlevels(d$tax_type)==4)
# Standardise continuous predictors on the common estimation sample
continuous <- c(names(factors),"q15")
scaling <- data.frame(variable=continuous,
                      mean=sapply(d[continuous],mean),
                      sd=sapply(d[continuous],sd))
stopifnot(all(is.finite(scaling$sd)),all(scaling$sd>0))
d[continuous] <- lapply(d[continuous],function(x) as.numeric(scale(x)))
print(scaling)
################################################################################
# SECTION 3. MULTINOMIAL LOGIT
################################################################################
forms <- list(Baseline=reformulate(c(base,controls),response="tax_type"),
              Extended=reformulate(c(base,extra,controls),response="tax_type"))
fits <- lapply(forms,function(f) multinom(f,data=d,trace=FALSE,maxit=1000,Hess=TRUE,model=TRUE))
stopifnot(all(vapply(fits,function(f) f$convergence==0,logical(1))))
null <- multinom(tax_type~1,data=d,trace=FALSE)
################################################################################
# SECTION 4. AVERAGE MARGINAL EFFECTS
################################################################################
# Continuous predictors: average derivatives. Actual control: discrete 0-to-1 change.
get_ame <- function(fit,vars) {
  slopes <- as.data.frame(avg_slopes(fit,variables=setdiff(vars,"selfemp"),type="probs"))
  binary <- as.data.frame(avg_comparisons(fit,variables=list(selfemp=c(0,1)),type="probs"))
  out <- bind_rows(slopes,binary)
  stopifnot(all(c("group","term","estimate","std.error","p.value") %in% names(out)))
  stopifnot(nrow(out)==4*length(vars))
  print(out %>% group_by(term) %>% summarise(sum_AME=sum(estimate),.groups="drop"))
  out
}
ames_ame <- list(Baseline=get_ame(fits$Baseline,base),Extended=get_ame(fits$Extended,c(base,extra)))
################################################################################
# SECTION 5. WORD TABLES
################################################################################
labels <- c(Tax_morale="Attitudes",Norms="Subjective norms",q15="PBC",
            selfemp="Actual control",Beliefs="Beliefs",EMTA="Beliefs (EMTA)",Knowledge="Knowledge")
groups <- c("Honest","Potential evader","Potentially honest","Evader")
thin <- fp_border(color="black",width=0.5)
make_table <- function(id) {
  a <- ames_ame[[id]]
  vars <- if(id=="Baseline") base else c(base,extra)
  tab <- tibble(Variable=rep(unname(labels[vars]),each=2))
  tab$Variable[seq(2,nrow(tab),2)] <- ""
  for(g in groups) {
    z <- a[as.character(a$group)==g,]
    z <- z[match(vars,z$term),]
    stopifnot(!anyNA(z$estimate))
    stars <- ifelse(z$p.value<.001,"***",ifelse(z$p.value<.01,"**",ifelse(z$p.value<.05,"*","")))
    tab[[g]] <- as.vector(rbind(paste0(sprintf("%.3f",z$estimate),stars),sprintf("(%.3f)",z$std.error)))
  }
  fit <- fits[[id]]
  stats <- tibble(Variable=c("McFadden pseudo-R2","Number of observations"))
  for(g in groups) stats[[g]] <- if(g==groups[1]) c(sprintf("%.3f",1-as.numeric(logLik(fit))/as.numeric(logLik(null))),as.character(nrow(d))) else c("","")
  tab <- bind_rows(tab,stats)
  flextable(tab) %>% set_header_labels(Variable="") %>%
    add_header_row(values=c("","(1)","(2)","(3)","(4)"),colwidths=rep(1,5),top=TRUE) %>%
    font(fontname="Times New Roman",part="all") %>% fontsize(size=11,part="all") %>%
    bold(bold=FALSE,part="all") %>% color(color="black",part="all") %>%
    align(j=1,align="left",part="all") %>% align(j=2:5,align="center",part="all") %>%
    padding(padding.top=1,padding.bottom=1,padding.left=2,padding.right=2,part="all") %>%
    line_spacing(space=1,part="all") %>% border_remove() %>%
    hline_top(border=thin,part="header") %>% hline(i=1,border=thin,part="header") %>%
    hline_bottom(border=thin,part="header") %>% hline(i=nrow(tab)-2,border=thin,part="body") %>%
    hline_bottom(border=thin,part="body") %>% width(j=1,width=1.9) %>%
    width(j=2:5,width=1.125) %>% set_table_properties(layout="fixed",align="left")
}
title_style <- fp_text(font.family="Times New Roman",font.size=12,bold=FALSE)
notes_style <- fp_text(font.family="Times New Roman",font.size=9)
notes_label <- fp_text(font.family="Times New Roman",font.size=9,italic=TRUE)
notes <- ": The table reports average marginal effects from a multinomial logit model, with honest taxpayers as the reference category. All continuous predictors are standardised. For actual control, the effects correspond to a change from zero to one. The model controls for survey channel and year fixed effects. Factor scores are obtained from a joint CFA estimated using WLSMV. Standard errors are reported in parentheses. Statistical significance is denoted by * p<.05, ** p<.01, *** p<.001."
doc <- read_docx() %>% body_add_fpar(fpar(ftext("Table 6. Taxpayer types: average marginal effects",title_style))) %>%
  body_add_flextable(make_table("Baseline")) %>% body_add_fpar(fpar(ftext("Notes",notes_label),ftext(notes,notes_style)))
print(doc,target=file.path(path_tables,"Table_6.docx"))
saveRDS(list(cfa=fit_cfa,models=fits,ame=ames_ame,scaling=scaling),file.path(path_tables,"26logit_multin_models.rds"))
})

# Extended SEM: Table T17
local({
################################################################################
# SEM: BASELINE MODELS WITH AND WITHOUT BELIEFS
################################################################################
library(dplyr)
library(tidyr)
library(tibble)
library(lavaan)
library(officer)
library(flextable)
library(future.apply)

path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables, recursive=TRUE, showWarnings=FALSE)
emta <- readRDS(file.path(path_data, "emta.rds"))

################################################################################
# SECTION 1. MODEL SPECIFICATIONS
################################################################################
factors <- c(
  Norms="q25 + q26 + q27",
  Tax_morale="q10 + q11 + q12 + q13",
  Beliefs="q19 + q20 + q2 + q37 + q36",
  EMTA="q40 + q50 + q60 + q70 + q80",
  Knowledge="q1 + q3 + q18"
)

belief_paths_A <- c(
  "Tax_morale ~ Beliefs",
  "Norms ~ Beliefs"
)
belief_paths_B <- c(
  "Tax_morale ~ EMTA",
  "Norms ~ EMTA"
)
belief_paths_C <- c(
  "Tax_morale ~ Knowledge",
  "Norms ~ Knowledge"
)

models <- list(
  m1=list(label="Baseline", paths=NULL,
          risk_compliance=FALSE),
  m2=list(label="Beliefs", paths=belief_paths_A,
          risk_compliance=FALSE),
  m3=list(label="EMTA", paths=belief_paths_B,
          risk_compliance=FALSE),
  m4=list(label="Knowledge", paths=belief_paths_C,
          risk_compliance=FALSE)
)

################################################################################
# SECTION 2. DATA PREPARATION
################################################################################
indicators <- unique(unlist(regmatches(
  paste(factors, collapse=" + "),
  gregexpr("\\bq[0-9]+\\b", paste(factors, collapse=" + "))
)))
required <- c(indicators, "q15", "banti", "bq34",
              "channel", "selfemp", "year")
missing <- setdiff(required, names(emta))
if(length(missing)) stop("Missing variables: ", paste(missing, collapse=", "))

emta <- emta %>%
  mutate(across(all_of(setdiff(required, "year")), as.numeric))

years <- sort(unique(na.omit(emta$year)))
year_vars <- paste0("year_fe_", years[-1])
for(i in seq_along(year_vars)) {
  emta[[year_vars[i]]] <- as.integer(emta$year == years[i+1])
}
message("Reference year: ", years[1])

################################################################################
# SECTION 3. AUTOMATIC SYNTAX AND ESTIMATION
################################################################################
make_syntax <- function(spec, dv="bq34") {
  rhs_comp <- c("banti", "selfemp", "channel", year_vars,
                if(spec$risk_compliance) "q15")
  structural <- c(
    spec$paths,
    "banti ~ Norms + Tax_morale + q15",
    paste0(dv, " ~ ", paste(rhs_comp, collapse=" + "))
  )
  used <- names(factors)[vapply(names(factors), function(f)
    any(grepl(paste0("\\b", f, "\\b"), structural)), logical(1))]
  measurement <- paste0(used, " =~ ", unname(factors[used]))
  paste(c(measurement, structural), collapse="\n")
}

fit_one <- function(id, dv="bq34") {
  syntax <- make_syntax(models[[id]], dv)
  active <- names(factors)[vapply(names(factors), function(f)
    grepl(paste0("\\b", f, "\\b"), syntax), logical(1))]
  item_names <- unique(unlist(regmatches(
    paste(factors[active], collapse=" + "),
    gregexpr("\\bq[0-9]+\\b", paste(factors[active], collapse=" + "))
  )))
  ord <- unique(c(item_names, "banti", dv))
  message("Estimating ", id, " | ", models[[id]]$label)
  fit <- lavaan::sem(
    syntax, data=emta,
    estimator="WLSMV",
    parameterization="theta",
    ordered=ord
  )
  list(fit=fit, syntax=syntax,
       converged=isTRUE(lavaan::lavInspect(fit, "converged")))
}

# Print model specifications
for(id in names(models)) {
  cat("\n", id, ": ", models[[id]]$label, "\n",
      make_syntax(models[[id]]), "\n", sep="")
}

# Estimate models in parallel
future::plan(future::multisession, workers=4)
results <- tryCatch(
  setNames(future.apply::future_lapply(
    names(models), fit_one, future.seed=TRUE
  ), names(models)),
  finally=future::plan(future::sequential)
)

valid_fit <- function(x) {
  if(!isTRUE(x$converged)) return(FALSE)
  pe <- lavaan::parameterEstimates(x$fit)
  all(is.finite(pe$se[pe$op %in% c("~", "=~")]))
}
status <- sapply(results, function(x)
  c(converged=x$converged, valid_se=valid_fit(x)))
print(status)

saveRDS(results, file.path(path_tables, "sem_beliefs_models.rds"))
if(!all(vapply(results, valid_fit, logical(1)))) {
  stop("Some models did not converge or have invalid standard errors")
}

################################################################################
# SECTION 4. SEM RESULTS WITH BELIEFS
################################################################################
extract_one <- function(res, model_id) {
  fit <- res$fit
  p <- lavaan::standardizedSolution(fit, type="std.all", se=TRUE)
  coefs <- p %>%
    filter(op == "~",
           !grepl("^year_fe_", rhs),
           rhs != "channel") %>%
    mutate(
      Panel=case_when(
        lhs == "Tax_morale" ~ "Attitudes model",
        lhs == "Norms"      ~ "Subjective norms model",
        lhs == "q15"        ~ "PBC model",
        lhs == "banti"      ~ "Intentions model",
        lhs == "bq34"       ~ "Compliance model"
      ),
      Path=case_when(
        rhs == "Tax_morale" ~ "Attitudes",
        rhs == "Norms"      ~ "Subjective norms",
        rhs == "q15"        ~ "PBC",
        rhs == "banti"      ~ "Intentions",
        rhs == "selfemp"    ~ "Actual control",
        rhs == "EMTA"       ~ "Beliefs (EMTA)",
        TRUE ~ rhs
      ),
      stars=case_when(
        pvalue < .001 ~ "***",
        pvalue < .01  ~ "**",
        pvalue < .05  ~ "*",
        TRUE ~ ""
      ),
      estimate=paste0(sprintf("%.3f", est.std), stars),
      stderr=paste0("(", sprintf("%.3f", se), ")")
    ) %>%
    select(Panel, Path, estimate, stderr)
  fm <- lavaan::fitMeasures(fit)
  r2 <- lavaan::inspect(fit, "r2")
  stats <- tibble(
    Panel="Model fit",
    Path=c("CFI", "TLI", "RMSEA", "SRMR",
           "R2 intentions", "R2 compliance", "Number of observations"),
    estimate=c(
      sprintf("%.3f", fm["cfi.scaled"]),
      sprintf("%.3f", fm["tli.scaled"]),
      sprintf("%.3f", fm["rmsea.scaled"]),
      sprintf("%.3f", fm["srmr"]),
      sprintf("%.3f", r2["banti"]),
      sprintf("%.3f", r2["bq34"]),
      as.character(lavaan::lavInspect(fit, "nobs"))
    ),
    stderr=""
  )
  bind_rows(coefs, stats) %>% mutate(model_id=model_id)
}

all_output <- bind_rows(
  lapply(names(results), function(id) extract_one(results[[id]], id))
)

# Define table structure
row_template <- tibble(
  Panel=c(
    rep("Attitudes model", 3),
    rep("Subjective norms model", 3),
    rep("PBC model", 1),
    rep("Intentions model", 3),
    rep("Compliance model", 2),
    rep("Model fit", 7)
  ),
  Path=c(
    "Beliefs", "Beliefs (EMTA)", "Knowledge",
    "Beliefs", "Beliefs (EMTA)", "Knowledge",
    "Knowledge",
    "Attitudes", "Subjective norms", "PBC",
    "Intentions", "Actual control",
    "CFI", "TLI", "RMSEA", "SRMR",
    "R2 intentions", "R2 compliance", "Number of observations"
  ),
  row_order=1:19
)

coef_table <- all_output %>%
  inner_join(row_template, by=c("Panel", "Path")) %>%
  pivot_longer(c(estimate, stderr),
               names_to="kind", values_to="value") %>%
  mutate(
    kind=factor(kind, levels=c("estimate", "stderr")),
    display=if_else(kind == "estimate", Path, "")
  ) %>%
  select(Panel, row_order, kind, display, model_id, value) %>%
  pivot_wider(names_from=model_id, values_from=value) %>%
  arrange(row_order, kind) %>%
  mutate(across(all_of(names(models)), ~replace_na(.x, ""))) %>%
  filter(kind == "estimate" |
           if_any(all_of(names(models)), ~.x != ""))

# Add panel headings
empty_row <- function(label) {
  out <- as_tibble(as.list(setNames(
    rep("", length(models)+1),
    c("display", names(models))
  )))
  out$display <- label
  out
}

get_panel <- function(panel) {
  coef_table %>%
    filter(Panel == panel) %>%
    arrange(row_order, kind) %>%
    select(display, all_of(names(models)))
}

panels <- c("Attitudes model", "Subjective norms model",
            "PBC model", "Intentions model", "Compliance model")

table_data <- bind_rows(
  lapply(panels, function(x)
    bind_rows(empty_row(x), get_panel(x)))
) %>%
  bind_rows(get_panel("Model fit")) %>%
  filter(display != "PBC model")

panel_rows <- which(table_data$display %in% panels)
fit_row <- which(table_data$display == "CFI")

# Format table
thin_line <- fp_border(color="black", width=0.5)

ft <- flextable(table_data) %>%
  set_header_labels(
    display="", m1="(1)", m2="(2)", m3="(3)", m4="(4)"
  ) %>%
  add_header_row(
    values=c("", "Baseline", "Beliefs", "Beliefs (EMTA)", "Knowledge"),
    colwidths=rep(1, 5), top=FALSE
  ) %>%
  font(fontname="Times New Roman", part="all") %>%
  fontsize(size=11, part="all") %>%
  bold(bold=FALSE, part="all") %>%
  color(color="black", part="all") %>%
  align(j=1, align="left", part="all") %>%
  align(j=2:5, align="center", part="all") %>%
  valign(valign="center", part="all") %>%
  padding(padding.top=1, padding.bottom=1,
          padding.left=2, padding.right=2, part="all") %>%
  line_spacing(space=1, part="all") %>%
  border_remove() %>%
  hline_top(border=thin_line, part="header") %>%
  hline(i=1, border=thin_line, part="header") %>%
  hline_bottom(border=thin_line, part="header") %>%
  hline(i=panel_rows[-1]-1, border=thin_line, part="body") %>%
  hline(i=fit_row-1, border=thin_line, part="body") %>%
  hline_bottom(border=thin_line, part="body") %>%
  width(j=1, width=1.9) %>%
  width(j=2:5, width=1.125) %>%
  set_table_properties(layout="fixed", align="left")

for(i in panel_rows) {
  ft <- merge_at(ft, i=i, j=1:5, part="body")
}

# Table notes
notes_text <- ": The dependent variable in the compliance equation is self-reported compliance (C1) in all specifications. Column (1) corresponds to column (3) in Table 2. Columns (2)-(4) extend the baseline model by including beliefs about the tax system, beliefs about the tax authorities, and knowledge of the tax system, respectively, as predictors of attitudes and subjective norms. All compliance equations include survey channel and year fixed effects. The respective coefficients are not reported. All models are estimated using WLSMV. Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001."

# Text formatting
title_style <- fp_text(font.family="Times New Roman",
                       font.size=12, bold=FALSE, color="black")
notes_style <- fp_text(font.family="Times New Roman",
                       font.size=9, color="black")
notes_label_style <- fp_text(font.family="Times New Roman",
                             font.size=9, italic=TRUE, color="black")
paragraph_style <- fp_par(text.align="left",
                          padding.top=0, padding.bottom=0,
                          line_spacing=1)

# Export to Word
doc <- read_docx() %>%
  body_add_fpar(
    fpar(ftext("Table T17. SEM results with beliefs", title_style),
         fp_p=paragraph_style)
  ) %>%
  body_add_flextable(ft) %>%
  body_add_fpar(
    fpar(ftext("Notes", notes_label_style),
         ftext(notes_text, notes_style),
         fp_p=paragraph_style)
  )

print(doc, target=file.path(path_tables, "Table_T17.docx"))
message("Saved: ", file.path(path_tables, "Table_T17.docx"))
})

# Yearly SEM: Table T18
local({
################################################################################
# SECTION 1. MODEL SPECIFICATIONS
################################################################################
library(dplyr)
library(tidyr)
library(tibble)
library(lavaan)
library(officer)
library(flextable)
library(future.apply)

path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables,recursive=TRUE,showWarnings=FALSE)
emta <- readRDS(file.path(path_data,"emta.rds"))

################################################################################
# SECTION 2. DATA PREPARATION
################################################################################
items <- c("q25","q26","q27","q10","q11","q12","q13")
ord_vars <- c(items,"banti","bq34")
num_vars <- c("q15","selfemp","channel")
stopifnot(all(c(ord_vars,num_vars,"year") %in% names(emta)))

emta[ord_vars] <- lapply(emta[ord_vars],
                         function(x) ordered(as.character(x)))
emta[num_vars] <- lapply(emta[num_vars],
                         function(x) as.numeric(as.character(x)))

emta$year <- as.character(emta$year)
years <- as.character(2018:2023)
stopifnot(setequal(unique(emta$year),years))
stopifnot(!anyNA(emta[,c(ord_vars,num_vars,"year")]))

year_vars <- paste0("year_fe_",make.names(years[-1]))
for(i in seq_along(year_vars)) {
  emta[[year_vars[i]]] <- as.integer(emta$year==years[i+1])
}

model_ids <- c("Pooled",years)
print(table(emta$year))

################################################################################
# SECTION 3. ESTIMATION
################################################################################
make_syntax <- function(pooled=FALSE) {
  controls <- c("banti","selfemp","channel")
  if(pooled) controls <- c(controls,year_vars)
  paste(c(
    "Norms =~ q25 + q26 + q27",
    "Tax_morale =~ q10 + q11 + q12 + q13",
    "banti ~ Norms + Tax_morale + q15",
    paste0("bq34 ~ ",paste(controls,collapse=" + "))
  ),collapse="\n")
}

fit_one <- function(id) {
  pooled <- id=="Pooled"
  dat <- if(pooled) emta else
    droplevels(emta[emta$year==id,])
  syntax <- make_syntax(pooled)
  message("Estimating ",id,", N = ",nrow(dat))
  fit <- lavaan::sem(
    syntax,data=dat,
    estimator="WLSMV",
    parameterization="theta",
    ordered=ord_vars
  )
  list(fit=fit,syntax=syntax,
       converged=isTRUE(lavInspect(fit,"converged")))
}

future::plan(future::multisession,workers=4)
results <- tryCatch(
  setNames(future.apply::future_lapply(
    model_ids,fit_one,future.seed=TRUE),model_ids),
  finally=future::plan(future::sequential)
)

saveRDS(results,file.path(path_tables,"sem_yearly_models.rds"))

# Check model solutions
valid_fit <- function(x) {
  if(!x$converged) return(FALSE)
  pe <- parameterEstimates(x$fit)
  isTRUE(lavInspect(x$fit,"post.check")) &&
    all(is.finite(pe$se[pe$op %in% c("~","=~")]))
}
status <- vapply(results,valid_fit,logical(1))
print(status)
if(!all(status)) {
  stop("Invalid model solution; results saved, table not generated")
}

################################################################################
# SECTION 4. EXTRACT RESULTS
################################################################################
extract_one <- function(res,id) {
  fit <- res$fit
  p <- standardizedSolution(fit,type="std.all",se=TRUE)
  coefs <- p %>%
    filter(op=="~",
           rhs %in% c("Tax_morale","Norms","q15","banti","selfemp")) %>%
    mutate(
      Path=case_when(
        rhs=="Tax_morale" ~ "Attitudes",
        rhs=="Norms" ~ "Subjective norms",
        rhs=="q15" ~ "PBC",
        rhs=="banti" ~ "Intentions",
        rhs=="selfemp" ~ "Actual control"
      ),
      stars=case_when(
        pvalue<.001 ~ "***",
        pvalue<.01 ~ "**",
        pvalue<.05 ~ "*",
        TRUE ~ ""
      ),
      estimate=paste0(sprintf("%.3f",est.std),stars),
      stderr=paste0("(",sprintf("%.3f",se),")")
    ) %>%
    select(Path,estimate,stderr)
  
  fm <- fitMeasures(fit)
  r2 <- lavInspect(fit,"r2")
  stats <- tibble(
    Path=c("CFI","TLI","RMSEA","SRMR",
           "R2 intentions","R2 compliance","Number of observations"),
    estimate=c(
      sprintf("%.3f",fm[c("cfi.scaled","tli.scaled",
                          "rmsea.scaled","srmr")]),
      sprintf("%.3f",r2["banti"]),
      sprintf("%.3f",r2["bq34"]),
      as.character(lavInspect(fit,"nobs"))
    ),
    stderr=""
  )
  bind_rows(coefs,stats) %>% mutate(model_id=id)
}

all_output <- bind_rows(
  lapply(model_ids,function(id) extract_one(results[[id]],id))
)

row_order <- c(
  "Attitudes","Subjective norms","PBC",
  "Intentions","Actual control",
  "CFI","TLI","RMSEA","SRMR",
  "R2 intentions","R2 compliance","Number of observations"
)

tab <- all_output %>%
  pivot_longer(c(estimate,stderr),
               names_to="kind",values_to="value") %>%
  filter(!(kind=="stderr" & value=="")) %>%
  mutate(
    row_order=match(Path,.env$row_order),
    kind=factor(kind,levels=c("estimate","stderr")),
    display=if_else(kind=="estimate",Path,"")
  ) %>%
  select(row_order,kind,display,model_id,value) %>%
  pivot_wider(names_from=model_id,values_from=value) %>%
  arrange(row_order,kind) %>%
  select(display,all_of(model_ids))

heading <- function(label) {
  as_tibble(as.list(setNames(
    c(label,rep("",length(model_ids))),
    c("display",model_ids)
  )))
}

i <- which(tab$display=="Intentions")
tab <- bind_rows(
  heading("Intentions model"),
  tab[seq_len(i-1),],
  heading("Compliance model"),
  tab[i:nrow(tab),]
)

print(as.data.frame(tab),row.names=FALSE)
write.csv(tab,file.path(path_tables,"sem_yearly.csv"),
          row.names=FALSE)

################################################################################
# SECTION 5. FORMAT TABLE
################################################################################
panel_rows <- which(tab$display %in%
                      c("Intentions model","Compliance model"))
fit_row <- which(tab$display=="CFI")
thin <- fp_border(color="black",width=.5)

ft <- flextable(tab) %>%
  set_header_labels(values=as.list(setNames(
    c("",paste0("(",seq_along(model_ids),")")),
    c("display",model_ids)
  ))) %>%
  add_header_row(
    values=c("",model_ids),
    colwidths=rep(1,length(model_ids)+1),
    top=FALSE
  ) %>%
  font(fontname="Times New Roman",part="all") %>%
  fontsize(size=11,part="all") %>%
  bold(bold=FALSE,part="all") %>%
  color(color="black",part="all") %>%
  align(j=1,align="left",part="all") %>%
  align(j=2:8,align="center",part="all") %>%
  valign(valign="center",part="all") %>%
  padding(padding.top=1,padding.bottom=1,
          padding.left=2,padding.right=2,part="all") %>%
  line_spacing(space=1,part="all") %>%
  border_remove() %>%
  hline_top(border=thin,part="header") %>%
  hline(i=1,border=thin,part="header") %>%
  hline_bottom(border=thin,part="header") %>%
  hline(i=panel_rows[2]-1,border=thin,part="body") %>%
  hline(i=fit_row-1,border=thin,part="body") %>%
  hline_bottom(border=thin,part="body") %>%
  width(j=1,width=1.9) %>%
  width(j=2:8,width=1.1) %>%
  set_table_properties(layout="fixed",align="left")

for(i in panel_rows) {
  ft <- merge_at(ft,i=i,j=1:8,part="body")
}

################################################################################
# SECTION 6. EXPORT TO WORD
################################################################################
notes_text <- "Column (1) presents the baseline specification estimated using the pooled sample for 2018-2023. Columns (2)-(7) present the same specification estimated separately for each survey year. All compliance equations include survey channel. Year fixed effects are included in the pooled specification only. All models are estimated using WLSMV. Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001."

title_style <- fp_text(font.family="Times New Roman",
                       font.size=12,bold=FALSE,color="black")
notes_style <- fp_text(font.family="Times New Roman",
                       font.size=9,color="black")
notes_label <- fp_text(font.family="Times New Roman",
                       font.size=9,italic=TRUE,color="black")
ps <- fp_par(text.align="left",padding.top=0,
             padding.bottom=0,line_spacing=1)

section <- prop_section(
  page_size=page_size(width=8.27,height=11.69,
                      orient="landscape"),
  page_margins=page_mar(top=.7,bottom=.7,left=.7,right=.7)
)

doc <- read_docx() %>%
  body_set_default_section(value=section) %>%
  body_add_fpar(
    fpar(ftext("Table T18. Robustness check: baseline model by survey year",
               title_style),fp_p=ps)
  ) %>%
  body_add_flextable(ft) %>%
  body_add_fpar(
    fpar(ftext("Notes",notes_label),
         ftext(paste0(": ",notes_text),notes_style),fp_p=ps)
  )

print(doc,target=file.path(path_tables,"Table_T18.docx"))
message("Saved: ",file.path(path_tables,"Table_T18.docx"))
})

# Structural invariance: models for Table T20
local({
################################################################################
# SECTION 1. DATA PREPARATION
################################################################################
library(lavaan)
library(semTools)
library(dplyr)
library(tidyr)
library(tibble)

path_data <- "Data"
path_tables <- "Output"
emta <- readRDS(file.path(path_data,"emta.rds"))

items <- c("q25","q26","q27","q10","q11","q12","q13")
ord_vars <- c(items,"banti","bq34")
num_vars <- c("q15","selfemp","channel")

stopifnot(all(c(ord_vars,num_vars,"year") %in% names(emta)))
emta[ord_vars] <- lapply(emta[ord_vars],
                         function(x) ordered(as.character(x)))
emta[num_vars] <- lapply(emta[num_vars],
                         function(x) as.numeric(as.character(x)))

emta$year <- factor(as.character(emta$year),
                    levels=as.character(2018:2023))
emta$company <- factor(
  ifelse(emta$year %in% c("2019","2020"),"B","A"),
  levels=c("A","B")
)

print(table(emta$year,emta$company))

################################################################################
# SECTION 2. MEASUREMENT AND STRUCTURAL MODEL
################################################################################
measurement <- '
  Norms =~ q25 + q26 + q27
  Tax_morale =~ q10 + q11 + q12 + q13
'

paths <- tibble(
  lhs=c("banti","banti","banti","bq34","bq34"),
  rhs=c("Tax_morale","Norms","q15","banti","selfemp"),
  Path=c("Attitudes","Subjective norms","PBC",
         "Intentions","Actual control"),
  prefix=c("att","norm","pbc","intent","actual")
)

make_labels <- function(prefix,k) {
  paste0("c(",paste0(prefix,seq_len(k),collapse=","),")")
}

make_structural <- function(k) {
  paste(c(
    paste0("banti ~ ",
           make_labels("att",k),"*Tax_morale + ",
           make_labels("norm",k),"*Norms + ",
           make_labels("pbc",k),"*q15"),
    paste0("bq34 ~ ",
           make_labels("intent",k),"*banti + ",
           make_labels("actual",k),"*selfemp + channel")
  ),collapse="\n")
}

################################################################################
# SECTION 3. MULTIGROUP SEM
################################################################################
fit_multigroup <- function(group_var) {
  k <- nlevels(emta[[group_var]])
  
  measurement_syntax <- measEq.syntax(
    configural.model=measurement,
    data=emta,
    ordered=items,
    group=group_var,
    parameterization="theta",
    ID.fac="std.lv",
    ID.cat="Wu.Estabrook.2016",
    group.equal=c("thresholds","loadings","intercepts")
  )
  
  syntax <- paste(
    as.character(measurement_syntax),
    make_structural(k),
    sep="\n"
  )
  
  message("Estimating multigroup SEM: ",group_var)
  fit <- sem(
    syntax,
    data=emta,
    group=group_var,
    group.label=levels(emta[[group_var]]),
    ordered=ord_vars,
    estimator="WLSMV",
    parameterization="theta",
    meanstructure=TRUE
  )
  
  stopifnot(lavInspect(fit,"converged"))
  stopifnot(lavInspect(fit,"post.check"))
  fit
}

fit_year <- fit_multigroup("year")
saveRDS(fit_year,file.path(path_tables,"sem_multigroup_year.rds"))

fit_company <- fit_multigroup("company")
saveRDS(fit_company,file.path(path_tables,"sem_multigroup_company.rds"))

################################################################################
# SECTION 4. WALD TESTS: UNSTANDARDISED COEFFICIENTS
################################################################################
make_constraints <- function(prefix,k) {
  paste0(prefix,"1 == ",prefix,2:k)
}

run_wald <- function(fit,constraints,label) {
  test <- lavTestWald(
    fit,
    constraints=paste(constraints,collapse="\n")
  )
  
  tibble(
    Test=label,
    Chi2=as.numeric(test$stat),
    df=as.numeric(test$df),
    p=as.numeric(test$p.value)
  )
}

test_all_paths <- function(fit,k) {
  individual <- bind_rows(lapply(seq_len(nrow(paths)),function(i) {
    run_wald(
      fit,
      make_constraints(paths$prefix[i],k),
      paths$Path[i]
    )
  }))
  
  joint_constraints <- unlist(lapply(
    paths$prefix,make_constraints,k=k
  ))
  
  bind_rows(
    individual,
    run_wald(fit,joint_constraints,"All five coefficients")
  )
}

wald_year <- test_all_paths(fit_year,6)
wald_company <- test_all_paths(fit_company,2)

################################################################################
# SECTION 5. STANDARDISED COEFFICIENTS AND WALD TESTS
################################################################################
extract_standardised <- function(fit) {
  groups <- lavInspect(fit,"group.label")
  
  standardizedSolution(fit,type="std.all",se=TRUE) %>%
    filter(op=="~") %>%
    inner_join(paths,by=c("lhs","rhs")) %>%
    mutate(Group=groups[group]) %>%
    select(Path,Group,est.std,se,pvalue)
}

std_year <- extract_standardised(fit_year)
std_company <- extract_standardised(fit_company)

test_standardised <- function(fit) {
  pt <- parTable(fit)
  ss <- standardizedSolution(fit,type="std.all",se=TRUE)
  V <- lavInspect(fit,"vcov.std.all")
  k <- lavInspect(fit,"ngroups")
  
  stopifnot(nrow(V)==max(pt$free))
  
  indices <- lapply(seq_len(nrow(paths)),function(i) {
    idx <- which(
      pt$op=="~" &
        pt$lhs==paths$lhs[i] &
        pt$rhs==paths$rhs[i]
    )
    idx <- idx[order(pt$group[idx])]
    stopifnot(length(idx)==k,all(pt$free[idx]>0))
    idx
  })
  
  idx <- unlist(indices)
  free_idx <- pt$free[idx]
  
  # Match standardised estimates to parameter-table rows
  key_pt <- paste(pt$lhs[idx],pt$op[idx],
                  pt$rhs[idx],pt$group[idx])
  key_ss <- paste(ss$lhs,ss$op,ss$rhs,ss$group)
  match_idx <- match(key_pt,key_ss)
  stopifnot(!anyNA(match_idx))
  
  b <- ss$est.std[match_idx]
  Vb <- V[free_idx,free_idx,drop=FALSE]
  
  # Verify covariance-matrix indexing against reported SEs
  stopifnot(isTRUE(all.equal(
    as.numeric(sqrt(diag(Vb))),
    as.numeric(ss$se[match_idx]),
    tolerance=1e-5
  )))
  
  D <- cbind(1,-diag(k-1))
  
  calc_wald <- function(b,Vb,R,label) {
    diff <- R %*% b
    VR <- R %*% Vb %*% t(R)
    stat <- as.numeric(crossprod(diff,solve(VR,diff)))
    df <- nrow(R)
    
    tibble(
      Test=label,
      Chi2=stat,
      df=df,
      p=pchisq(stat,df=df,lower.tail=FALSE)
    )
  }
  
  individual <- bind_rows(lapply(seq_len(nrow(paths)),function(i) {
    j <- ((i-1)*k+1):(i*k)
    calc_wald(b[j],Vb[j,j,drop=FALSE],D,paths$Path[i])
  }))
  
  R <- kronecker(diag(nrow(paths)),D)
  
  bind_rows(
    individual,
    calc_wald(b,Vb,R,"All five coefficients")
  )
}

safe_std_test <- function(fit) {
  tryCatch(
    test_standardised(fit),
    error=function(e) {
      warning("Standardised Wald test: ",conditionMessage(e))
      NULL
    }
  )
}

wald_std_year <- safe_std_test(fit_year)
wald_std_company <- safe_std_test(fit_company)

################################################################################
# SECTION 6. MODEL FIT
################################################################################
extract_fit <- function(fit,label) {
  fm <- fitMeasures(fit)
  tibble(
    Model=label,
    CFI=unname(fm["cfi.scaled"]),
    TLI=unname(fm["tli.scaled"]),
    RMSEA=unname(fm["rmsea.scaled"]),
    SRMR=unname(fm["srmr"]),
    N=sum(lavInspect(fit,"nobs"))
  )
}

fit_stats <- bind_rows(
  extract_fit(fit_year,"By year"),
  extract_fit(fit_company,"By company")
)

################################################################################
# SECTION 7. RESULTS
################################################################################
cat("\nWALD TESTS: BY YEAR\n")
print(wald_year)

cat("\nWALD TESTS: BY COMPANY\n")
print(wald_company)

cat("\nSTANDARDISED WALD TESTS: BY YEAR\n")
print(wald_std_year)

cat("\nSTANDARDISED WALD TESTS: BY COMPANY\n")
print(wald_std_company)

cat("\nSTANDARDISED COEFFICIENTS: BY YEAR\n")
print(as.data.frame(std_year),row.names=FALSE)

cat("\nSTANDARDISED COEFFICIENTS: BY COMPANY\n")
print(as.data.frame(std_company),row.names=FALSE)

cat("\nMODEL FIT\n")
print(fit_stats)

################################################################################
# SECTION 8. SAVE RESULTS
################################################################################
results <- list(
  fit_year=fit_year,
  fit_company=fit_company,
  wald_year=wald_year,
  wald_company=wald_company,
  wald_std_year=wald_std_year,
  wald_std_company=wald_std_company,
  std_year=std_year,
  std_company=std_company,
  fit_stats=fit_stats
)

saveRDS(results,file.path(path_tables,
                          "sem_structural_invariance.rds"))
})

# Provider and weight robustness and Wald tests: Tables T19 and T20
local({
################################################################################
# SECTION 1. DATA PREPARATION
################################################################################
library(dplyr)
library(tidyr)
library(tibble)
library(lavaan)
library(officer)
library(flextable)
library(future.apply)

path_data <- "Data"
path_tables <- "Output"
emta <- readRDS(file.path(path_data,"emta.rds"))

items <- c("q25","q26","q27","q10","q11","q12","q13")
ord_vars <- c(items,"banti","bq34")
num_vars <- c("q15","selfemp","channel","kaal")
stopifnot(all(c(ord_vars,num_vars,"year") %in% names(emta)))

emta[ord_vars] <- lapply(emta[ord_vars],
                         function(x) ordered(as.character(x)))
emta[num_vars] <- lapply(emta[num_vars],
                         function(x) as.numeric(as.character(x)))

emta$year <- as.character(emta$year)
years <- as.character(2018:2023)
stopifnot(setequal(unique(emta$year),years),
          nrow(emta)==7597,
          !anyNA(emta[,c(ord_vars,num_vars,"year")]))

emta$company <- ifelse(emta$year %in% c("2019","2020"),"B","A")
print(table(emta$year,emta$company))

year_vars <- paste0("year_fe_",make.names(years[-1]))
for(i in seq_along(year_vars)) {
  emta[[year_vars[i]]] <- as.integer(emta$year==years[i+1])
}

# Check survey weights
stopifnot(all(is.finite(emta$kaal)),all(emta$kaal>0))
weight_stats <- emta %>%
  group_by(year) %>%
  summarise(
    N=n(),
    Mean=mean(kaal),
    SD=sd(kaal),
    Min=min(kaal),
    Max=max(kaal),
    Sum=sum(kaal),
    ESS=sum(kaal)^2/sum(kaal^2),
    .groups="drop"
  )
print(weight_stats)

################################################################################
# SECTION 2. MODEL SPECIFICATIONS
################################################################################
make_syntax <- function(pooled=FALSE) {
  controls <- c("banti","selfemp","channel")
  if(pooled) controls <- c(controls,year_vars)
  paste(c(
    "Norms =~ q25 + q26 + q27",
    "Tax_morale =~ q10 + q11 + q12 + q13",
    "banti ~ Norms + Tax_morale + q15",
    paste0("bq34 ~ ",paste(controls,collapse=" + "))
  ),collapse="\n")
}

model_ids <- c("Pooled","Company A","Company B","Weighted")
new_ids <- model_ids[-1]

# Load the previously estimated pooled model
yearly_results <- readRDS(
  file.path(path_tables,"sem_yearly_models.rds")
)
pooled_fit <- yearly_results[["Pooled"]]$fit
stopifnot(inherits(pooled_fit,"lavaan"),
          sum(lavInspect(pooled_fit,"nobs"))==nrow(emta))

################################################################################
# SECTION 3. ESTIMATE NEW MODELS
################################################################################
fit_one <- function(id) {
  weighted <- id=="Weighted"
  dat <- switch(
    id,
    "Company A"=droplevels(emta[emta$company=="A",]),
    "Company B"=droplevels(emta[emta$company=="B",]),
    "Weighted"=emta
  )
  syntax <- make_syntax(pooled=weighted)
  message("Estimating ",id,", N = ",nrow(dat))
  args <- list(
    model=syntax,
    data=dat,
    estimator="WLSMV",
    parameterization="theta",
    ordered=ord_vars
  )
  if(weighted) {
    args$sampling.weights <- "kaal"
    args$sampling.weights.normalization <- "total"
  }
  do.call(lavaan::sem,args)
}

future::plan(future::multisession,workers=3)
new_results <- tryCatch(
  setNames(
    future.apply::future_lapply(
      new_ids,fit_one,future.seed=TRUE
    ),new_ids
  ),
  finally=future::plan(future::sequential)
)

results <- c(list(Pooled=pooled_fit),new_results)
saveRDS(results,file.path(path_tables,"sem_robustness_additional_models.rds"))

# Check model solutions
valid_fit <- function(fit) {
  if(!isTRUE(lavInspect(fit,"converged"))) return(FALSE)
  pe <- parameterEstimates(fit)
  isTRUE(lavInspect(fit,"post.check")) &&
    all(is.finite(pe$se[pe$op %in% c("~","=~")]))
}
status <- vapply(results,valid_fit,logical(1))
print(status)
stopifnot(all(status))

################################################################################
# SECTION 4. EXTRACT RESULTS FOR TABLE T20
################################################################################
extract_one <- function(fit,id) {
  p <- standardizedSolution(fit,type="std.all",se=TRUE)
  coefs <- p %>%
    filter(op=="~",
           rhs %in% c("Tax_morale","Norms","q15","banti","selfemp")) %>%
    mutate(
      Path=case_when(
        rhs=="Tax_morale" ~ "Attitudes",
        rhs=="Norms" ~ "Subjective norms",
        rhs=="q15" ~ "PBC",
        rhs=="banti" ~ "Intentions",
        rhs=="selfemp" ~ "Actual control"
      ),
      stars=case_when(
        pvalue<.001 ~ "***",
        pvalue<.01 ~ "**",
        pvalue<.05 ~ "*",
        TRUE ~ ""
      ),
      estimate=paste0(sprintf("%.3f",est.std),stars),
      stderr=paste0("(",sprintf("%.3f",se),")")
    ) %>%
    select(Path,estimate,stderr)
  
  fm <- fitMeasures(fit)
  r2 <- lavInspect(fit,"r2")
  stats <- tibble(
    Path=c("CFI","TLI","RMSEA","SRMR",
           "R2 intentions","R2 compliance","Number of observations"),
    estimate=c(
      sprintf("%.3f",fm[c("cfi.scaled","tli.scaled",
                          "rmsea.scaled","srmr")]),
      sprintf("%.3f",r2["banti"]),
      sprintf("%.3f",r2["bq34"]),
      as.character(sum(lavInspect(fit,"nobs")))
    ),
    stderr=""
  )
  bind_rows(coefs,stats) %>% mutate(model_id=id)
}

all_output <- bind_rows(
  lapply(model_ids,function(id) extract_one(results[[id]],id))
)

row_order <- c(
  "Attitudes","Subjective norms","PBC",
  "Intentions","Actual control",
  "CFI","TLI","RMSEA","SRMR",
  "R2 intentions","R2 compliance","Number of observations"
)

tab <- all_output %>%
  pivot_longer(c(estimate,stderr),
               names_to="kind",values_to="value") %>%
  filter(!(kind=="stderr" & value=="")) %>%
  mutate(
    row_order=match(Path,.env$row_order),
    kind=factor(kind,levels=c("estimate","stderr")),
    display=if_else(kind=="estimate",Path,"")
  ) %>%
  select(row_order,kind,display,model_id,value) %>%
  pivot_wider(names_from=model_id,values_from=value) %>%
  arrange(row_order,kind) %>%
  select(display,all_of(model_ids))

heading <- function(label) {
  as_tibble(as.list(setNames(
    c(label,rep("",length(model_ids))),
    c("display",model_ids)
  )))
}

i <- which(tab$display=="Intentions")
tab <- bind_rows(
  heading("Intentions model"),
  tab[seq_len(i-1),],
  heading("Compliance model"),
  tab[i:nrow(tab),]
)

print(as.data.frame(tab),row.names=FALSE)
write.csv(tab,file.path(path_tables,"sem_robustness.csv"),
          row.names=FALSE)

################################################################################
# SECTION 5. FORMAT TABLE T20
################################################################################
panel_rows <- which(tab$display %in%
                      c("Intentions model","Compliance model"))
fit_row <- which(tab$display=="CFI")
thin <- fp_border(color="black",width=.5)

ft <- flextable(tab) %>%
  set_header_labels(values=as.list(setNames(
    c("",paste0("(",seq_along(model_ids),")")),
    c("display",model_ids)
  ))) %>%
  add_header_row(
    values=c("","Pooled","Kantar Emor","Eesti Uuringukeskus","Weighted"),
    colwidths=rep(1,length(model_ids)+1),
    top=FALSE
  ) %>%
  font(fontname="Times New Roman",part="all") %>%
  fontsize(size=11,part="all") %>%
  bold(bold=FALSE,part="all") %>%
  color(color="black",part="all") %>%
  align(j=1,align="left",part="all") %>%
  align(j=2:5,align="center",part="all") %>%
  valign(valign="center",part="all") %>%
  padding(padding.top=1,padding.bottom=1,
          padding.left=2,padding.right=2,part="all") %>%
  line_spacing(space=1,part="all") %>%
  border_remove() %>%
  hline_top(border=thin,part="header") %>%
  hline(i=1,border=thin,part="header") %>%
  hline_bottom(border=thin,part="header") %>%
  hline(i=panel_rows[2]-1,border=thin,part="body") %>%
  hline(i=fit_row-1,border=thin,part="body") %>%
  hline_bottom(border=thin,part="body") %>%
  width(j=1,width=2.1) %>%
  width(j=2:5,width=1.15) %>%
  set_table_properties(layout="fixed",align="left")

for(i in panel_rows) {
  ft <- merge_at(ft,i=i,j=1:5,part="body")
}

################################################################################
# SECTION 6. EXPORT TABLE T20
################################################################################
title_style <- fp_text(font.family="Times New Roman",
                       font.size=12,bold=FALSE,color="black")
notes_style <- fp_text(font.family="Times New Roman",
                       font.size=9,color="black")
notes_label <- fp_text(font.family="Times New Roman",
                       font.size=9,italic=TRUE,color="black")
ps <- fp_par(text.align="left",padding.top=0,
             padding.bottom=0,line_spacing=1)

section <- prop_section(
  page_size=page_size(width=8.27,height=11.69,
                      orient="portrait"),
  page_margins=page_mar(top=.7,bottom=.7,left=.7,right=.7)
)

notes_text <- "Column (1) reproduces the baseline results for the pooled sample. Columns (2) and (3) present estimates for the two survey providers. Kantar Emor conducted the surveys in 2018 and 2021-2023, and Eesti Uuringukeskus in 2019-2020. Column (4) presents the baseline model estimated using survey weights. Year fixed effects are included in columns (1) and (4). All compliance equations control for survey channel. Coefficients for survey channel and year fixed effects are not reported. All models are estimated using WLSMV. Coefficients are standardised, standard errors are reported in parentheses, and statistical significance is denoted by * p<.05, ** p<.01, *** p<.001."

doc <- read_docx() %>%
  body_set_default_section(value=section) %>%
  body_add_fpar(
    fpar(ftext(
      "Table T19. Robustness checks: survey providers and survey weights",
      title_style),fp_p=ps)
  ) %>%
  body_add_flextable(ft) %>%
  body_add_fpar(
    fpar(ftext("Notes",notes_label),
         ftext(paste0(": ",notes_text),notes_style),fp_p=ps)
  )

print(doc,target=file.path(path_tables,"Table_T19.docx"))

################################################################################
# SECTION 7. WALD TESTS: LOAD SAVED RESULTS
################################################################################
invariance <- readRDS(
  file.path(path_tables,"sem_structural_invariance.rds")
)

wald_year <- invariance$wald_year
wald_company <- invariance$wald_company

stopifnot(nrow(wald_year)==6,
          nrow(wald_company)==6,
          identical(wald_year$Test,wald_company$Test))

fmt_p <- function(p) {
  ifelse(p<.001,"<0.001",sprintf("%.3f",p))
}

tab_wald <- tibble(
  Coefficient=wald_year$Test,
  chi2_year=sprintf("%.3f",wald_year$Chi2),
  df_year=as.character(wald_year$df),
  p_year=fmt_p(wald_year$p),
  chi2_company=sprintf("%.3f",wald_company$Chi2),
  df_company=as.character(wald_company$df),
  p_company=fmt_p(wald_company$p)
)

print(as.data.frame(tab_wald),row.names=FALSE)
write.csv(tab_wald,file.path(path_tables,"sem_wald_tests.csv"),
          row.names=FALSE)

################################################################################
# SECTION 8. FORMAT AND EXPORT TABLE T21
################################################################################
ft_wald <- flextable(tab_wald) %>%
  set_header_labels(
    Coefficient="Coefficient",
    chi2_year="\u03C7\u00B2",
    df_year="df",
    p_year="p-value",
    chi2_company="\u03C7\u00B2",
    df_company="df",
    p_company="p-value"
  ) %>%
  add_header_row(
    values=c("","Survey years","Survey providers"),
    colwidths=c(1,3,3),
    top=TRUE
  ) %>%
  font(fontname="Times New Roman",part="all") %>%
  fontsize(size=11,part="all") %>%
  bold(bold=FALSE,part="all") %>%
  color(color="black",part="all") %>%
  align(j=1,align="left",part="all") %>%
  align(j=2:7,align="center",part="all") %>%
  valign(valign="center",part="all") %>%
  padding(padding.top=2,padding.bottom=2,
          padding.left=2,padding.right=2,part="all") %>%
  line_spacing(space=1,part="all") %>%
  border_remove() %>%
  hline_top(border=thin,part="header") %>%
  hline(i=1,border=thin,part="header") %>%
  hline_bottom(border=thin,part="header") %>%
  hline(i=5,border=thin,part="body") %>%
  hline_bottom(border=thin,part="body") %>%
  width(j=1,width=2.0) %>%
  width(j=c(2,5),width=.9) %>%
  width(j=c(3,6),width=.5) %>%
  width(j=c(4,7),width=.85) %>%
  set_table_properties(layout="fixed",align="left")

wald_notes <- "Wald tests of equality of unstandardised structural coefficients across six survey years and two survey providers. The last row reports the joint test of equality of all five coefficients. All models are estimated using WLSMV."

doc_wald <- read_docx() %>%
  body_set_default_section(value=section) %>%
  body_add_fpar(
    fpar(ftext(
      "Table T20. Wald tests of equality of structural coefficients across survey years and providers",
      title_style),fp_p=ps)
  ) %>%
  body_add_flextable(ft_wald) %>%
  body_add_fpar(
    fpar(ftext("Notes",notes_label),
         ftext(paste0(": ",wald_notes),notes_style),fp_p=ps)
  )

print(doc_wald,target=file.path(path_tables,"Table_T20.docx"))

################################################################################
# END OF SCRIPT
################################################################################
message("Tables T19 and T20 saved to: ",path_tables)
})
