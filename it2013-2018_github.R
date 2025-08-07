### LOADING PACKAGES, CALLING FUNCTIONS & CREATING DATASETS ====

if (!require("pacman")) install.packages("pacman") # for parallel downloading

pacman::p_load(readstata13, openxlsx, pastecs, basicspace, doBy, data.table, plyr,
               tidyr, boot, naniar, car, tidyverse, dbplyr, RSQLite, haven, spacyr,
               quanteda, quanteda.textstats, quanteda.textmodels, quanteda.textplots,
               FactoMineR, factoextra, readxl, writexl, ggplot2, tidytext)

## current R and package versions
# "R version 4.4.3 (2025-02-28 ucrt)"

# packageVersion("spacyr") # ‘1.3.0’
# packageVersion("quanteda") # ‘4.2.0’
# packageVersion("FactoMineR") # ‘2.11’
# packageVersion("factoextra") #‘1.0.7’
# packageVersion("ggplot2") # ‘3.5.1’


## call function
substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}


options(scipen=999)
options(digits=3)
options(warn=-1)
Sys.setlocale("LC_TIME", "English")

## importing data
xvii <- read.csv("chamber17.csv", sep = ",", header = T)
xvii <- xvii[-456,] #remove row 456 with no information

## creating MPs' id
xvii <- xvii %>%
  tidyr::separate(persona, c("col1", "col2", "col3", "col4", "col5", "id"), "/") %>%
  dplyr::select(-c(1:5))

xvii$id <-gsub("p","", xvii$id)

## creating groups' id
xvii <- xvii %>%
  tidyr::separate(gruppo, c("col1", "col2", "col3", "col4", "col5", "group_id"), "/") %>%
  dplyr::select(-c(13:17))

xvii$group_id <-gsub("gr","", xvii$group_id)

xvii$id <- as.numeric(xvii$id)
xvii$group_id <- as.numeric(xvii$group_id)

## transforming dates
xvii$inizioAdesione <- as.character(xvii$inizioAdesione)
xvii$fineAdesione <- as.character(xvii$fineAdesione)
xvii$dataNascita <- as.character(xvii$dataNascita)

xvii$start <- as.Date(xvii$inizioAdesione, format= "%Y%m%d")
xvii$stop <- as.Date(xvii$fineAdesione, format= "%Y%m%d")
xvii$birth_date <- as.Date(xvii$dataNascita, format= "%Y%m%d")

xvii <- xvii[order(xvii$id, xvii$start),]

## party groups with labels
xvii$group_id_factor <- dplyr::recode_factor(xvii$group_id, 
                                             "1589" = "Mixed",
                                             "1609" = "SEL",
                                             "1610" = "PDL",
                                             "1611" = "PD",
                                             "1612" = "M5S", 
                                             "1613" = "SC",
                                             "1614" = "LN",
                                             "1709" = "FdI",
                                             "1849" = "NCD",
                                             "1889" = "CD",
                                             "2670" = "MAIE",
                                             "2749" = "Art1")
levels(xvii$group_id_factor)

## switchers
s17 <- xvii %>%
  group_by(id) %>%
  dplyr::summarise(count=n())

s17$switcher[s17$count == 1] <- 0 # non-switchers
s17$switcher[s17$count > 1] <- 1 # switchers

xvii <- merge(s17, xvii, by = c("id"))


### MERGING DATASETS ----

## merge names and surnames into one column 
xvii$speaker <- paste(xvii$nome, xvii$cognome, sep = " ") 
xvii$speaker <- as.character(xvii$speaker) %>% 
  tolower()

## (optional) count the number of non-switchers 
# value_to_count <- "0"
# count <- sum(xvii$switcher == value_to_count)
# print(count) # 463 obs.

## extract non-switchers
non_switchers <- xvii[xvii$switcher == "0", ]
non_switch_unique <- unique(non_switchers[c("speaker")])


## read in and prepare the big dataset 
leg17_all_clean <- read_dta('./leg17_all_clean_filter.dta')
leg17_all_clean$nome_cognome <- as.character(leg17_all_clean$nome_cognome) %>% 
  tolower()

## remove technical members of government and senators
it_17 <- leg17_all_clean[!grepl("membro tecnico del governo", leg17_all_clean$nome_cognome),]
it_17 <- it_17[!grepl("sen." ,it_17$nome_cognome),]

it_17$speaker <- it_17$speaker%>%
  tolower()

## merge the datasets by the speaker column and dropping all switchers
it17_ns <- inner_join(it_17, non_switchers, by = "speaker")

## (optional) verify that the merged dataset does not include switchers 
# switchers <- xvii[xvii$switcher == "1", ]
# switchers_unique <- unique(switchers[c("speaker")]) # 208 obs.
# it17_check <- it17_ns[(it17_ns$speaker) %in% 
#                         (switchers_unique$speaker),] # should be 0 obs.

## filter out relevant columns for the next steps 
it17_ns_slim <- it17_ns %>% 
  select(c(4, 6, 7, 11, 20, 21, 42, 43, 53, 54, 55,
           57, 58, 59, 65, 66, 69, 72, 73, 74, 75))

colnames(it17_ns_slim)[7] <- "text"

## drop MISTO & CD (CD has only 1 speaker)
it17_ns_slim <- it17_ns_slim[!grepl("Mixed", it17_ns_slim$group_id_factor),]
it17_ns_slim <- it17_ns_slim[!grepl("CD", it17_ns_slim$group_id_factor),]

## concatenate group_id and debate_year & create a corpus
it17_ns_slim$group_year <- paste(it17_ns_slim$group_id_factor, it17_ns_slim$debate_year)
it17corp <- corpus(it17_ns_slim, text_field = "text")
# summary(it17corp,  n = 4)

## assign names to docs
docnames(it17corp) <- it17_ns_slim$group_year 
# docnames(it17corp)

## reshape to sentences, tokenise & remove symbols
it17_toks_sents <- it17corp %>%
  corpus_reshape(to = "sentences") %>% 
  tokens(remove_symbols = T) 

# it17_toks_sents


### EXTRACT SENTENSES CONTAINING EU WORDS & PHRASES USING KWIC ====

## subset the corpus to specific EU-related sentences
it17_eu <- kwic(it17_toks_sents, pattern = c("UE", "eur*", "Maastricht", "Dublino",
                                             "Lisbona", "sovran*", "BCE", "Brexit", 
                                             "Italexit", "Grexit", "Dexit", "CEE",
                                             "UEM", "Bruxelles", "PAC", "AEE",
                                             "SME", "AELS", "sussidiarietà", "MES", 
                                             phrase(c("stat* membr*", "mercato comune", 
                                                      "non elett*"))),
                window = 1000) %>% 
  as.data.frame()

## concatenate the 3 columns of text & remove the .txt suffix
it17_eu$text <- paste(it17_eu$pre, it17_eu$keyword, it17_eu$post)
it17_eu$group <- str_extract(it17_eu$docname,  "^[^.]+")

it17_eu_kw <- it17_eu %>% 
  select(1,8,9)


### CALCULATING & VISUALISING ISSUE SALIENCE ====

## count the number of references (to the EU) per party
it17_kw_count <- it17_eu_kw %>% 
  group_by(group) %>% 
  tally() %>% 
  ungroup() 

## count total number of words in speeches per party & year + proportions
it17_nwords <- aggregate(nwords ~ group_year, it17_ns_slim, sum)
colnames(it17_kw_count)[1] <- "group_year"
newtable <- merge(it17_kw_count, it17_nwords, by  = "group_year", all.x = T) 
newtable$prop <- (newtable$n / newtable$nwords)*100 

newtable <- separate(newtable, group_year, into = c("party", "year"), sep = " (?=[^ ]+$)")
newtable$year <- as.numeric(newtable$year)

## asylum per million
newtable$asylum <- c(452.3287625,
                     1098.112182,
                     1419.517086,
                     2089.344276,
                     2189.427537,
                     1018.674279,
                     452.3287625,
                     1098.112182,
                     1419.517086,
                     2089.344276,
                     2189.427537,
                     1018.674279,
                     452.3287625,
                     1098.112182,
                     1419.517086,
                     2089.344276,
                     2189.427537,
                     1018.674279,
                     452.3287625,
                     1098.112182,
                     1419.517086,
                     2089.344276,
                     2189.427537,
                     1018.674279,
                     452.3287625,
                     1098.112182,
                     1419.517086,
                     2089.344276,
                     452.3287625,
                     1098.112182,
                     1419.517086,
                     2089.344276,
                     2189.427537,
                     1018.674279)


## visualise Fig 1 with asylum applications
# asylum are trasformed per 100 inhabitants to better fit the salience scale

p_salience <- ggplot(data = newtable, mapping = aes(x = year)) +
  geom_smooth(aes(y = prop, colour = "Estimated EU Issue Salience in %"), se=F) +
  geom_smooth(aes(y = asylum/10000, colour = "Asylum Applications per 100 Inhabitants"), se=F) +
  scale_y_continuous(sec.axis = sec_axis(~., name = "Asylum Applications per 100 Inhabitants")) +
  labs(y = "Estimated EU Issue Salience in %",
       x = "Year",
       colour = "") +
  theme(legend.position = c(0.625, 0.15)) +
  scale_colour_grey()

p_salience

# ggsave("eu_salience.jpg", plot = p_salience, width = 16, height = 8.5, units = "cm", dpi = 1000)

### CREATING A CORPUS & SPACYR ====

## remove duplicates & group combined text by party
it17_eu_distinct <- it17_eu_kw %>% 
  distinct(text, .keep_all= TRUE)

it_test2 <- aggregate(text ~ group, it17_eu_distinct, paste, collapse = ", ")
it_test2$year <- as.numeric(substrRight(it_test2$group, 4))

## create corpus
mp_toks_col <- corpus(it_test2, text_field = "text", docid_field = "group")
# summary(mp_toks_col)

## prepare for spacyr
it_test3 <- it_test2 %>%
  tidyr::separate(group, c("party", "anno"), " ", remove = FALSE)

it_test3 <- select(it_test3, -anno)

split_df <- split(it_test3, it_test3$party)

ln <- split_df[["LN"]]
m5s <- split_df[["M5S"]]
pd <- split_df[["PD"]]
pdl<- split_df[["PDL"]]
sc <- split_df[["SC"]]
sel <- split_df[["SEL"]]

## initialise spacyr (you need to have python installed and a conda_env defined on your computer)
spacy_initialize(model = "it_core_news_lg", condaenv ="spacy_condaenv2") # change to your conda_env
# spacy_install()

parsedtxt_ln <- spacy_parse(ln$text, pos = TRUE, tag = TRUE)
parsedtxt_m5s <- spacy_parse(m5s$text, pos = TRUE, tag = TRUE)
parsedtxt_pd <- spacy_parse(pd$text, pos = TRUE, tag = TRUE)
parsedtxt_pdl <- spacy_parse(pdl$text, pos = TRUE, tag = TRUE)
parsedtxt_sc <- spacy_parse(sc$text, pos = TRUE, tag = TRUE)
parsedtxt_sel <- spacy_parse(sel$text, pos = TRUE, tag = TRUE)

parsedtxt_ln <- parsedtxt_ln %>% 
  mutate(doc_id = case_when(
    doc_id == "text1" ~ "LN 2013",
    doc_id == "text2" ~ "LN 2014",
    doc_id == "text3" ~ "LN 2015",
    doc_id == "text4" ~ "LN 2016",
    doc_id == "text5" ~ "LN 2017",
    doc_id == "text6" ~ "LN 2018",
    TRUE ~ doc_id))

parsedtxt_m5s <- parsedtxt_m5s %>% 
  mutate(doc_id = case_when(
    doc_id == "text1" ~ "M5S 2013",
    doc_id == "text2" ~ "M5S 2014",
    doc_id == "text3" ~ "M5S 2015",
    doc_id == "text4" ~ "M5S 2016",
    doc_id == "text5" ~ "M5S 2017",
    doc_id == "text6" ~ "M5S 2018",
    TRUE ~ doc_id))

parsedtxt_pdl <- parsedtxt_pdl %>% 
  mutate(doc_id = case_when(
    doc_id == "text1" ~ "PDL 2013",
    doc_id == "text2" ~ "PDL 2014",
    doc_id == "text3" ~ "PDL 2015",
    doc_id == "text4" ~ "PDL 2016",
    doc_id == "text5" ~ "PDL 2017",
    doc_id == "text6" ~ "PDL 2018",
    TRUE ~ doc_id))

parsedtxt_pd <- parsedtxt_pd %>% 
  mutate(doc_id = case_when(
    doc_id == "text1" ~ "PD 2013",
    doc_id == "text2" ~ "PD 2014",
    doc_id == "text3" ~ "PD 2015",
    doc_id == "text4" ~ "PD 2016",
    doc_id == "text5" ~ "PD 2017",
    doc_id == "text6" ~ "PD 2018",
    TRUE ~ doc_id))

parsedtxt_sel <- parsedtxt_sel %>% 
  mutate(doc_id = case_when(
    doc_id == "text1" ~ "SEL 2013",
    doc_id == "text2" ~ "SEL 2014",
    doc_id == "text3" ~ "SEL 2015",
    doc_id == "text4" ~ "SEL 2016",
    doc_id == "text5" ~ "SEL 2017",
    doc_id == "text6" ~ "SEL 2018",
    TRUE ~ doc_id))

parsedtxt_sc <- parsedtxt_sc %>% 
  mutate(doc_id = case_when(
    doc_id == "text1" ~ "SC 2013",
    doc_id == "text2" ~ "SC 2014",
    doc_id == "text3" ~ "SC 2015",
    doc_id == "text4" ~ "SC 2016",
    TRUE ~ doc_id))

parsedtxt <- rbind(parsedtxt_ln, parsedtxt_m5s, parsedtxt_pd, 
                   parsedtxt_pdl, parsedtxt_sc, parsedtxt_sel)
# head(parsedtxt)

parsedtxt_2 <- filter(parsedtxt, pos == c("ADJ", "NOUN", "PROPN", "VERB"))
# head(parsedtxt_2)

# parsedtxt_2 <- filter(parsedtxt_2, pos == "PROPN" & entity != c("PER_I", "PER_B"))

parsedtxt_2 <- rename(parsedtxt_2, token2 = token)
parsedtxt_2 <- rename(parsedtxt_2, token = lemma)

parsedtxt_tokens <- as.tokens(parsedtxt_2)

docvars(parsedtxt_tokens) <- docvars(mp_toks_col)

parsedtxt_tokens <- parsedtxt_tokens %>% tokens_tolower(keep_acronyms = F)

it17_dfm <- dfm(parsedtxt_tokens, remove_punct = T, remove_numbers = TRUE, 
                remove_symbols = T, remove_url = T, remove_separators = TRUE)

it17_dfm <- dfm_keep(it17_dfm, min_nchar = 2)

it17_dfm <- dfm_remove(it17_dfm, pattern = "applausi")

## (optional) check parties to define the extremes
# it17_dfm@docvars   # 7 = M5S2013; 25 = SC2013

###############################################################################
###############################################################################

it17_dfm_trim <- dfm_trim(it17_dfm, min_termfreq = 10) # min_docfreq = 2 - converges also w/out


### WORDFISH ====
tmod_wf <- textmodel_wordfish(it17_dfm_trim, dir = c(7, 25))
summary(tmod_wf)

## create a df for words and their betas 
eu_words <- as.data.frame(tmod_wf$features)
eu_words <- cbind(eu_words, beta = tmod_wf$beta) 

## visualise
fig_c1 <- textplot_scale1d(tmod_wf)
print(fig_c1)
# ggsave("fig_c1.jpg", plot = fig_c1, width = 16, height = 11, units = "cm", dpi = 1000)


fig_c2 <- textplot_scale1d(tmod_wf, groups = it17_dfm$year, sort = F) 
# sort = T, for sorting by party positions instead of years
print(fig_c2)
# ggsave("fig_c2_new.jpg", plot = fig_c2, width = 16, height = 12, units = "cm", dpi = 1000)


### CORRESPONDENCE ANALYSIS (CA) with FACTOMINER ====

## prepare the df
it17_df <- convert(it17_dfm_trim, to = "data.frame")
it17_df$doc_id <- sub("20", "'", it17_df$doc_id)
rownames(it17_df) <- it17_df$doc_id
it17_df <- it17_df %>%  #remove the first col
  select(-1) %>% 
  t()

# View(it17_df)

## run CA
it17_res.ca <- CA(it17_df, graph = FALSE)
summary(it17_res.ca)
get_eigenvalue(it17_res.ca)

## scree plot
ap_d1 <- fviz_eig(it17_res.ca, barfill = "gray", barcolor = "gray", ylim = c(0,10), 
                  title = "", ncp = 5)
# the elbow after the second dimension suggests to take the first two dims into account

# ggsave("ap_d1.jpg", plot = ap_d1, width = 16, height = 12, units = "cm", dpi = 1000)


## visualise: plot with gradient contribution values for dims 1-2
fig_3 <- fviz_ca_col(it17_res.ca, col.col = "contrib",
                     gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), 
                     repel = TRUE, axes = 1:2, ylim = c(-0.75,0.75), 
                     xlim = c(-0.75,0.75), title = "")
print(fig_3)

ggsave(filename = "fig_3.jpg", fig_3, 
       width = 16, height = 12, units = "cm", dpi = 300) 


## extract words' contribution to dimensions
ca_words <- it17_res.ca[["row"]]
ca_contrib <- as.data.frame(ca_words$contrib)
ca_contrib <- cbind(rownames(ca_contrib), 
                    data.frame(ca_contrib, row.names=NULL))
colnames(ca_contrib)[1] <- "Word"

# visualise contributing words to the relevant dimensions
ca_d1 <- read_xlsx("./ca_d1_new.xlsx")
ca_d2 <- read_xlsx("./ca_d2_new.xlsx")

ca_d1$Dim <- "1"
ca_d2$Dim <- "2"

colnames(ca_d1)[2] <- "Value"
colnames(ca_d2)[2] <- "Value"

ca_combi <- rbind(ca_d1, ca_d2)

# set options for plot dimensions
# options(
# repr.plot.width = 6,   # Width of the plot
# repr.plot.height = 9   # Height of the plot
# )

fig_2 <- ggplot(ca_combi, aes( x= Value, y = reorder_within(Word, Value, Dim))) +
  geom_point() +
  labs(x = "Contribution", y = "") +
  scale_x_continuous(limits = c(0, 3.5)) +
  theme_bw() +
  theme(legend.position = "none",
        strip.text = element_text(color = "black", size = 10, face = "bold"),
        strip.background = element_rect(fill = "lightgray", color = "black", linewidth = 0.7)) +
  facet_wrap(~ Dim, ncol = 1, scales = "free_y", strip.position = "right")

print(fig_2)

# remove "_1", "_2", etc. from y-axis labels
fig_2 <- fig_2 + scale_y_discrete(labels = function(labels) gsub("_.*$", "", labels))

ggsave(filename = "fig_2.jpg", plot = fig_2, width = 16, 
       height = 17, units = "cm", dpi = 600) 


## CROSS-VALIDATE with CHES ====

ches_cor <- read.xlsx("./ches_dims.xlsx")
ches_cor$lrecon <- as.numeric(ches_cor$lrecon)

# correlations:

# Dim.1 X eu_position: 0.673
cor(ches_cor[7], ches_cor[2], method = "spearman")
# Dim.1 X lrgen: -0.139
cor(ches_cor[7], ches_cor[3], method = "spearman")
# Dim.1 X lrecon: 0.261
cor(ches_cor[7], ches_cor[4], method = "spearman")
# Dim.1 X galtan: -0.2
cor(ches_cor[7], ches_cor[5], method = "spearman")
# Dim.1 X immigr.: -0.248
cor(ches_cor[7], ches_cor[6], method = "spearman")

# Dim.2 X eu_position: -0.212
cor(ches_cor[8], ches_cor[2], method = "spearman")
# Dim.2 X lrgen: 0.539
cor(ches_cor[8], ches_cor[3], method = "spearman")
# Dim.2 X lrecon: 0.224
cor(ches_cor[8], ches_cor[4], method = "spearman")
# Dim.2 X galtan: 0.467
cor(ches_cor[8], ches_cor[5], method = "spearman")
# Dim.2 X immigr.: 0.527
cor(ches_cor[8], ches_cor[6], method = "spearman")
