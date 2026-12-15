# Descriptive statistics and questionnaire metadata
# Run from the replication project root.
local({
################################################################################
# SECTION 1. DATA PREPARATION
################################################################################
library(dplyr)
library(tidyr)
library(tibble)
library(officer)
library(flextable)
path_data <- "Data"
path_tables <- "Output"
dir.create(path_tables,recursive=TRUE,showWarnings=FALSE)
emta <- readRDS(file.path(path_data,"emta.rds"))
emta$year <- as.character(emta$year)
years <- as.character(2018:2023)
stopifnot(!anyNA(emta$year),setequal(unique(emta$year),years),nrow(emta)==7597)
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
  "E1","EMTA","Unreliable – Reliable","q40",
  "E2","EMTA","Inefficient – Efficient","q50",
  "E3","EMTA","Rigid – Cooperative","q60",
  "E4","EMTA","Control – Advice","q70",
  "E5","EMTA","Unfair – Fair","q80",
  "K1","Knowledge","Knowledge of tax system","q1",
  "K2","Knowledge","Knowledge of paying taxes","q3",
  "K3","Knowledge","Comprehensibility of tax system","q18")
meta <- bind_rows(main,extended)
binary <- c("bq34","bq3435","banti","bsirje","bvello","bint","bint2","selfemp")
midpoint <- c("q10","q11","q12","q13","q25","q26","q27","q15","q19","q20","q2","q36","q37","q1","q3","q18")
socio_binary <- c(sugu="Women",rahvus="Estonian nationality",haridus="Higher education",tallinn="Tallinn residents",young="Age 15-24",middle="Age 25-49",adult="Age 50-74",emp="Employed",selfemp="Self-employed",channel="Telephone interviews (CATI)")
required <- unique(c(meta$var,names(socio_binary),"vanus","coping","type","kaal","anti","sirje","vello"))
stopifnot(all(required %in% names(emta)))
num <- function(x) {
  z <- as.numeric(as.character(x))
  if(any(is.na(z) & !is.na(x))) stop("Unexpected non-numeric values")
  z
}
for(v in unique(c(meta$var,names(socio_binary),"vanus"))) emta[[v]] <- num(emta[[v]])
for(v in unique(c(binary,names(socio_binary)))) stopifnot(all(na.omit(emta[[v]]) %in% 0:1))
for(v in midpoint) stopifnot(all(na.omit(emta[[v]]) %in% 1:5))
for(v in extended$var[extended$Factor=="EMTA"]) stopifnot(all(na.omit(emta[[v]]) %in% 1:7))
stopifnot(all(na.omit(emta$q32)>=0 & na.omit(emta$q32)<=100))
groups <- c(list(Pooled=emta),setNames(lapply(years,function(y) emta[emta$year==y,]),years))
N <- vapply(groups,nrow,integer(1))
print(N)
fmt <- function(x,d=2) ifelse(is.na(x),"",formatC(x,format="f",digits=d))
mean_safe <- function(x) if(all(is.na(x))) NA_real_ else mean(x,na.rm=TRUE)
sd_safe <- function(x) if(sum(!is.na(x))<2) NA_real_ else sd(x,na.rm=TRUE)
pct <- function(n,d) if(d==0) "NA" else sprintf("%.1f",100*n/d)
np <- function(n,d) paste0(n," (",pct(n,d),"%)")
headers <- paste0(names(N)," (N=",N,")")
# Exact captions and notes from the final paper and Online Appendix.
titles <- c("1"="Table 1. Summary statistics for the main variables",
  "T1"="Table T1. Variables and corresponding survey statements",
  "T2"="Table T2. Attitudes towards Tax Board variables and corresponding survey statements",
  "T3"="Table T3. Descriptive statistics: weighted sample",
  "T4"="Table T4. Descriptive statistics: additional variables",
  "T5"="Table T5. Response frequencies of the five-point items",
  "T6"="Table T6. Response frequencies of the attitudes towards Tax Board variables (EMTA)",
  "T7"="Table T7. Descriptive statistics by year: main variables",
  "T8"="Table T8. Descriptive statistics by year: additional variables",
  "T9"="Table T9. Summary statistics for control variables",
  "T10"="Table T10. “Cannot estimate” responses",
  "T21"="Table T21. Distribution of taxpayer types",
  "T22"="Table T22. Order of survey questions")
notes <- c("1"="Notes: Variables C1, C2, I1-I5, and S1 are binary. Actual control (S1) is coded 1 for self-employed respondents and 0 otherwise. C3 is measured as a percentage. The remaining variables are measured on a five-point scale ranging from 1 to 5. PBC stands for perceived behavioural control.",
  "T1"="Notes: Items other than the vignettes (I1-I5) are coded on a five-point scale from “Strongly disagree” (1) to “Strongly agree” (5), with “Cannot estimate” coded as 3. Responses to the tax incentives and excise tax vignettes range from “Always” to “Never” on a five-point scale. For the income tax vignette, respondents indicate the amount they would declare, ranging from 0 to 2000 euros. PBC stands for perceived behavioural control.",
  "T2"="Note: Statements in this group are measured on a seven-point scale, where higher values indicate a more positive assessment.",
  "T3"="Notes: Statistics are calculated using survey weights. N = 7597.",
  "T4"="Notes: Unweighted and weighted means and standard deviations. N = 7597.",
  "T5"="Notes: N = 7597. Responses range from “Strongly disagree” (1) to “Strongly agree” (5), with “Cannot estimate” coded as 3. For descriptive purposes, income tax intentions (I1) are grouped into five categories according to the amount of the bonus respondents are willing to declare:  EUR 0, (0, 500], (500, 1250], (1250, 2000), and EUR 2000. Response frequencies are expressed as percentages",
  "T6"="Notes: N = 7597. Responses are recorded on a seven-point scale, with higher values indicating a more positive assessment. Response frequencies are expressed as percentages",
  "T7"="Notes: Unweighted means with standard deviations in parentheses below. P-values are from Pearson chi-squared tests for binary variables and one-way ANOVA otherwise. General compliance is measured as the perceived share of compliant taxpayers, expressed as a percentage. CAWI stands for computer-assisted web interviewing; CATI stands for computer-assisted telephone interviewing.",
  "T8"="Notes: Unweighted means with standard deviations in parentheses below. P-values are from one-way ANOVA.",
  "T9"="Note: N=7597.",
  "T10"="Note: Midpoint responses (coded as 3) on five-point scales. N = 7597.",
  "T21"="Notes: N = 7597. Consistent taxpayers include honest taxpayers and evaders, while inconsistent taxpayers include potentially honest taxpayers and potential evaders.",
  "T22"="Notes: The table follows the order of the questions in the 2018 questionnaire and lists only the items used in the analysis. Question IDs refer to the original 2018 data.")

export <- function(id, tab, landscape=FALSE) {
  tab <- as.data.frame(tab,check.names=FALSE)
  if(id %in% c("T9","T21")) tab$N <- formatC(tab$N,format="d",big.mark=",")
  if(id=="T7") tab$Variable[tab$ID=="C3"] <- "General compliance (%)"
  thin <- fp_border(color="black",width=0.5)
  ft <- flextable(tab) %>% font(fontname="Times New Roman",part="all") %>%
    fontsize(size=11,part="all") %>% bold(bold=FALSE,part="all") %>%
    color(color="black",part="all") %>% line_spacing(space=1,part="all") %>%
    padding(padding.top=0,padding.bottom=0,padding.left=2,padding.right=2,part="all") %>%
    align(align="center",part="all") %>% align(j=1,align="left",part="all") %>%
    border_remove() %>% hline_top(border=thin,part="header") %>%
    hline_bottom(border=thin,part="header") %>% hline_bottom(border=thin,part="body") %>% autofit()
  text_cols <- intersect(c("Factor","Variable","Statement","Characteristic","Taxpayer type","Changes in wording"),names(tab))
  if(length(text_cols)) ft <- align(ft,j=text_cols,align="left",part="all")
  # Limit column widths without reducing the font size.
  max_width <- if(landscape) 10.29 else 6.87
  if(id=="T1") ft <- width(ft,j=1:4,width=c(.4,1.05,1.65,3.77))
  else if(id=="T22") ft <- width(ft,j=1:4,width=c(.9,.4,2.1,3.47))
  else if(id=="T2") ft <- width(ft,j=1:3,width=c(.4,2.0,4.47))
  else if(id %in% c("T7","T8")) ft <- width(ft,j=1:9,width=c(.35,2.05,rep(.65,6),.55))
  else {
    widths <- dim(ft)$widths
    if(sum(widths)>max_width) ft <- width(ft,j=seq_along(widths),width=widths*max_width/sum(widths))
  }
  ft <- set_table_properties(ft,layout="fixed",align="left")
  doc <- read_docx()
  doc <- body_set_default_section(doc,value=prop_section(page_size=page_size(width=8.27,height=11.69,orient=if(landscape) "landscape" else "portrait"),page_margins=page_mar(top=.7,bottom=.7,left=.7,right=.7)))
  doc <- body_add_fpar(doc,fpar(ftext(titles[[id]],fp_text(font.family="Times New Roman",font.size=12))))
  doc <- body_add_flextable(doc,ft,align="left")
  note <- notes[[id]]
  label <- sub(":.*$","",note)
  rest <- substring(note,nchar(label)+1L)
  doc <- body_add_fpar(doc,fpar(ftext(label,fp_text(font.family="Times New Roman",font.size=9,italic=TRUE)),ftext(rest,fp_text(font.family="Times New Roman",font.size=9))))
  print(doc,target=file.path(path_tables,paste0("Table_",id,".docx")))
  write.csv(tab,file.path(path_tables,paste0("Table_",id,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
  message("Saved Table ",id)
}
pooled <- function(m) {
  bind_rows(lapply(seq_len(nrow(m)),function(i) {
    x <- emta[[m$var[i]]]
    bind_cols(m[i,c("ID","Factor","Variable")],tibble(Mean=fmt(mean_safe(x)),SD=fmt(sd_safe(x)),N=sum(!is.na(x)),Missing=sum(is.na(x))))
  }))
}
stopifnot(!anyNA(emta[main$var]))

tab_main <- pooled(main) %>%
  select(ID,Factor,Variable,Mean,SD)

export("1",tab_main)
# Weighted descriptive statistics
w <- num(emta$kaal)
stopifnot(length(w)==nrow(emta),
          all(is.finite(w)),all(w>=0),sum(w)>0)

weighted_sd <- function(x,w) {
  m <- weighted.mean(x,w)
  sqrt(sum(w*(x-m)^2)/sum(w))
}

tab_main_weighted <- bind_rows(
  lapply(seq_len(nrow(main)),function(i) {
    x <- emta[[main$var[i]]]
    bind_cols(
      main[i,c("ID","Factor","Variable")],
      tibble(
        Mean=fmt(weighted.mean(x,w)),
        SD=fmt(weighted_sd(x,w))
      )
    )
  })
)

export("T3",tab_main_weighted)
stopifnot(!anyNA(emta[extended$var]))
tab_extended <- pooled(extended) %>%
  select(ID,Factor,Variable,Mean,SD)


tab_extended$`Weighted mean` <- vapply(extended$var,function(v) {
  fmt(weighted.mean(num(emta[[v]]),w),2)
},character(1))

tab_extended$`Weighted SD` <- vapply(extended$var,function(v) {
  fmt(weighted_sd(num(emta[[v]]),w),2)
},character(1))

export("T4",tab_extended,FALSE)
stopifnot(!anyNA(emta$channel),all(emta$channel %in% 0:1))

wave_p <- function(v) {
  x <- emta[[v]]; g <- emta$year; ok <- !is.na(x)
  if(length(unique(x[ok]))<2 || length(unique(g[ok]))<2) return(NA_real_)
  if(v %in% binary) return(chisq.test(table(g[ok],x[ok]))$p.value)
  summary(aov(x[ok]~factor(g[ok])))[[1]][["Pr(>F)"]][1]
}

wave_table <- function(m,include_mode=FALSE) {
  out <- m[,c("ID","Variable")]
  for(y in years) out[[as.character(y)]] <- vapply(m$var,function(v) {
    x <- groups[[y]][[v]]
    paste0(fmt(mean_safe(x)),"\n(",fmt(sd_safe(x)),")")
  },character(1))
  p <- vapply(m$var,wave_p,numeric(1))
  out$`p-value` <- ifelse(is.na(p),"",ifelse(p<.001,"<0.001",fmt(p,3)))
  
  # Survey mode
  if(include_mode) {
    mode_rows <- out[rep(1,2),,drop=FALSE]
    mode_rows[,] <- ""
    mode_rows$Variable <- c("CAWI (%)","CATI (%)")
    for(y in years) {
      mode_rows[[as.character(y)]] <- c(
        fmt(100*mean(groups[[y]]$channel==0),1),
        fmt(100*mean(groups[[y]]$channel==1),1)
      )
    }
    out <- bind_rows(out,mode_rows)
  }
  
  # Number of observations
  n_row <- out[1,,drop=FALSE]
  n_row[1,] <- ""
  n_row$Variable <- "Observations"
  for(y in years) n_row[[as.character(y)]] <- as.character(N[y])
  bind_rows(out,n_row)
}

export("T7",wave_table(main,include_mode=TRUE),FALSE)
export("T8",wave_table(extended),FALSE)
w <- num(emta$kaal)
stopifnot(all(is.finite(w)),all(w>=0),sum(w)>0)

socio_row <- function(v,label,category,value) {
  x <- as.character(emta[[v]])
  valid <- !is.na(x)
  selected <- valid & x==as.character(value)
  tibble(
    Characteristic=label,
    Category=category,
    N=sum(selected),
    Unweighted=fmt(100*sum(selected)/sum(valid),1),
    Weighted=fmt(100*sum(w[selected])/sum(w[valid]),1)
  )
}

# Binary socio-demographic characteristics
socio_tab <- bind_rows(lapply(names(socio_binary),function(v) {
  socio_row(v,unname(socio_binary[v]),"Yes",1)
}))

# Economic coping
category_table <- function(v,label) {
  lev <- sort(unique(as.character(na.omit(emta[[v]]))))
  bind_rows(lapply(seq_along(lev),function(i) {
    socio_row(v,if(i==1) label else "",lev[i],lev[i])
  }))
}

# Combine all characteristics
socio_tab <- bind_rows(
  socio_tab,
  category_table("coping","Economic coping")
)

names(socio_tab) <- c(
  "Characteristic","Category","N",
  "Unweighted (%)","Weighted (%)"
)

export("T9",socio_tab)
type_num <- num(emta$type)
stopifnot(!anyNA(type_num),all(type_num %in% 1:4))

type_groups <- list(
  "Honest"=1,
  "Potential evader"=3,
  "Potentially honest"=2,
  "Evader"=4,
  "Consistent"=c(1,4),
  "Inconsistent"=c(2,3)
)

# Pooled sample
tab_types <- bind_rows(lapply(names(type_groups),function(label) {
  n <- sum(type_num %in% type_groups[[label]])
  tibble(
    `Taxpayer type`=label,
    N=n,
    `%`=fmt(100*n/length(type_num),1)
  )
}))

export("T21",tab_types)
midpoint_vars <- c(
  "q10","q11","q12","q13","q25","q26","q27","q15",
  "q19","q20","q2","q36","q37","q1","q3","q18"
)

midpoint_map <- bind_rows(main,extended) %>%
  filter(var %in% midpoint_vars)

tab_midpoint_pooled <- bind_rows(
  lapply(seq_len(nrow(midpoint_map)),function(i) {
    x <- num(emta[[midpoint_map$var[i]]])
    n <- sum(x==3,na.rm=TRUE)
    tibble(
      ID=midpoint_map$ID[i],
      Variable=midpoint_map$Variable[i],
      N=n,
      `%`=fmt(100*n/sum(!is.na(x)),1)
    )
  })
)

export("T10",tab_midpoint_pooled)
response_table <- function(mapping,categories) {
  bind_rows(lapply(seq_len(nrow(mapping)),function(i) {
    x <- num(emta[[mapping$var[i]]])
    stopifnot(!anyNA(x),all(x %in% categories))
    shares <- sapply(categories,function(k) {
      fmt(100*mean(x==k),1)
    })
    out <- data.frame(
      ID=mapping$ID[i],
      Variable=mapping$Variable[i],
      check.names=FALSE
    )
    for(j in seq_along(categories)) {
      out[[as.character(categories[j])]] <- shares[j]
    }
    out
  }))
}

# Five-category items
# Recode income tax intentions for descriptive statistics
emta$anti5 <- case_when(
  emta$anti == 0 ~ 1L,
  emta$anti <= 500 ~ 2L,
  emta$anti <= 1250 ~ 3L,
  emta$anti < 2000 ~ 4L,
  emta$anti == 2000 ~ 5L,
  TRUE ~ NA_integer_
)

table(emta$anti5,useNA="ifany")
map_intentions <- tibble(
  var=c("anti5","sirje","vello"),
  ID=c("I1","I2","I3"),
  Variable=c("Income tax","Tax incentives","Excise tax")
)

map5 <- bind_rows(
  map_intentions,
  meta %>% filter(var %in% midpoint)
)

tab_freq5 <- response_table(map5,1:5)

export("T5",tab_freq5)
map7 <- extended %>% filter(Factor=="EMTA")
tab_freq7 <- response_table(map7,1:7)

export("T6",tab_freq7)

# Static questionnaire metadata: T1
export("T1",data.frame(
  "ID"=c("C1","C2","C3","I1","I2","I3","I4","I5","A1","A2","A3","A4","N1","N2","N3","P1","S1","B1","B2","B3","B4","B5","K1","K2","K3"),
  "Factor"=c("Compliance","Compliance","Compliance","Intentions","Intentions","Intentions","Intentions","Intentions","Attitudes","Attitudes","Attitudes","Attitudes","Subjective norms","Subjective norms","Subjective norms","PBC","Actual control","Beliefs","Beliefs","Beliefs","Beliefs","Beliefs","Knowledge","Knowledge","Knowledge"),
  "Variable"=c("Self-reported compliance","Compliance on time","Perceived share of compliant taxpayers (%)","Income tax","Tax incentives","Excise tax","All three vignettes","Tax incentives and excise tax","Important obligation","Feeling bad if evading taxes","Disapproval of shadow work","Disapproval of shadow purchases","Normative expectations","Empirical expectations","Loss of respect","Probability of audit","Self-employed","Fairness of tax system","Improved fairness of tax system","Provision of public services","Trust in government","Satisfaction with public services","Knowledge of tax system","Knowledge of paying taxes","Comprehensibility of tax system"),
  "Statement"=c("I always pay all the taxes correctly","I always pay all the taxes correctly and I always pay all the taxes on time","Estimate the share of the Estonian population that pays taxes honestly","Vignette on income tax, see text","Vignette on tax incentives, see text","Vignette on excise tax, see text","Combined measure based on all three vignettes","Combined measure based on the tax incentives and excise tax vignettes","Paying taxes is an important obligation for me as a citizen","I would feel bad if I did not pay my taxes","People should not work in the shadow economy","I do not approve if people buy goods cash-in-hand (without receipt)","Most of the people important to me believe that it is important that I pay my taxes","Most of the people important to me declare their taxes correctly","People important to me will not respect me if I do not pay my taxes correctly","If someone does not declare their revenues, it is likely that EMTA will contact them","Self-employment status","The Estonian tax system is fair","Lately, the Estonian tax system has become fairer","I know that for the taxes I have paid I get some state-provided services","I trust the Estonian government","I am satisfied with the public services in Estonia that I get for the taxes I pay","My knowledge of the Estonian tax system is good","I know how to pay taxes","The Estonian tax system is easy to understand"),
  check.names=FALSE))

# Static questionnaire metadata: T2
export("T2",data.frame(
  "ID"=c("E1","E2","E3","E4","E5"),
  "Variable"=c("Unreliable – Reliable","Inefficient – Efficient","Rigid – Cooperative","Control – Advice","Unfair – Fair"),
  "Statement"=c("Unreliable – Reliable","Inefficient – Efficient","Rigid and bureaucratic – Cooperation-oriented","Focused on control and punishment – Focused on guiding citizens","Discriminatory toward citizens – Treating citizens equally"),
  check.names=FALSE))

# Static questionnaire metadata: T22
export("T22",data.frame(
  "Question ID"=c("Q1_1","Q1_2","Q1_3","V3020_1","V3020_2","V3020_3","V3020_4","V3020_5","Q3A_1","Q3A_2","Q3A_3","Q3A_4","Q3A_6","Q3B_1","Q3B_2","Q3B_3","Q4_1","Q4_2","Q4_3","Q5_1","Q6_2","Q6_3","Q7S_1","Q8","Q9","Staatus","D7b","D8"),
  "ID"=c("K1","B3","K2","E1","E2","E3","E4","E5","A1","A2","A3","A4","P1","K3","B1","B2","N1","N2","N3","C3","C1","C2","I1","I2","I3","S1","B4","B5"),
  "Variable"=c("Knowledge of tax system","Provision of public services","Knowledge of paying taxes","Unreliable – Reliable","Inefficient – Efficient","Rigid – Cooperative","Control – Advice","Unfair – Fair","Important obligation","Feeling bad if evading taxes","Disapproval of shadow work","Disapproval of shadow purchases","Probability of audit","Comprehensibility of tax system","Fairness of tax system","Improved fairness of tax system","Normative expectations","Empirical expectations","Loss of respect","Perceived share of compliant taxpayers (%)","Self-reported compliance","Compliance on time","Income tax","Tax incentives","Excise tax","Self-employed","Trust in government","Satisfaction with public services"),
  "Changes in wording"=c("","","","","","","","","","","","Personal disapproval replaced by a normative statement in 2023","","","","","","","","","","","Low probability of detection mentioned in 2019-2020 but omitted in 2021-2023","","Uncertainty about product contents mentioned in 2019-2020 but omitted in 2021-2023","","",""),
  check.names=FALSE))

message("Descriptive tables complete: Table 1, T1-T10, T21 and T22.")
})




################################################################################
# COMBINE WORD TABLES
################################################################################

library(officer)

path_tables <- "Output"

combine_tables <- function(files, output_file) {
  
  missing_files <- files[!file.exists(files)]
  
  if (length(missing_files) > 0L) {
    stop("Missing tables:\n",
         paste(missing_files, collapse = "\n"))
  }
  
  get_layout <- function(file) {
    original <- read_docx(file)
    dims <- docx_dim(original)
    
    prop_section(
      page_size = page_size(
        width = min(dims$page),
        height = max(dims$page),
        orient = if (dims$landscape)
          "landscape" else "portrait"
      ),
      page_margins = do.call(
        page_mar, as.list(dims$margins)
      ),
      type = "nextPage"
    )
  }
  
  doc <- read_docx()
  
  for (i in seq_along(files)) {
    
    doc <- body_add_docx(doc, src = files[i])
    
    if (i < length(files)) {
      doc <- body_end_block_section(
        doc,
        block_section(get_layout(files[i]))
      )
    }
  }
  
  doc <- body_set_default_section(
    doc, get_layout(tail(files, 1))
  )
  
  print(doc, target = output_file)
  message("Saved: ", output_file)
}

# Main paper: Tables 1-6
combine_tables(
  files = file.path(
    path_tables,
    paste0("Table_", 1:6, ".docx")
  ),
  output_file = file.path(path_tables, "Tables.docx")
)

# Online Appendix: Tables T1-T22
combine_tables(
  files = file.path(
    path_tables,
    paste0("Table_T", 1:22, ".docx")
  ),
  output_file = file.path(
    path_tables,
    "Online_Appendix_Tables.docx"
  )
)

message("All 28 tables combined successfully.")
