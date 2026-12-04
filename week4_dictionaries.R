# =============================================================================
# Computational Text Analysis in IR -- Week 4 lab
# Keyword counting and dictionary methods
#
# Data: us_trump_full.csv (White House releases, Jan 2025 -- Oct 2026)
#       columns: title, links, type, date, text
#
# Structure
#   0. Setup and data
#   PART A. Without quanteda (tidyverse + stringr)
#     A1. Keyword counting: does a document mention China?
#     A2. Your choices change the results: counts vs. shares
#     A3. Read before you count: a hand-made KWIC
#     A4. A small +1/-1 dictionary by hand
#   PART B. With quanteda
#     B1. Corpus, tokens, document-feature matrix (DFM)
#     B2. KWIC
#     B3. The same +1/-1 dictionary with dictionary() and dfm_lookup()
#     B4. Choices matter again: exact words vs. glob patterns (tariff vs. tariff*)
#     B5. An off-the-shelf dictionary (Lexicoder Sentiment) and its domain problems
#     B6. A dictionary as a pre-filter: which releases are about trade?
#   PART C. Other languages and validation
#     C1. A small (made-up) hand-coded dataset in 6 languages
#     C2. An English dictionary on multilingual text
#     C3. One dictionary per language
#     C4. Validation: precision and recall against the human codes
# =============================================================================


# ---- 0. Setup and data -------------------------------------------------------

# install.packages(c("tidyverse", "quanteda", "quanteda.textstats"))
library(tidyverse)
library(quanteda)
library(quanteda.textstats)

set.seed(2026)  # so everyone gets the same random samples

usa_president <- read_csv("us_trump_full.csv")

# Dates look like "October 16, 2026". Month names are in English, so we set
# the time locale to "C" (otherwise this fails on a German/Turkish system).
Sys.setlocale("LC_TIME", "C")

usa_president <- usa_president %>%
  filter(!is.na(text), text != "") %>%
  mutate(
    doc_id  = paste0("doc_", row_number()),
    date    = as.Date(date, format = "%B %d, %Y"),
    month   = floor_date(date, "month"),
    n_words = str_count(text, "\\S+")          # rough document length
  )

nrow(usa_president)              # number of documents
range(usa_president$date)        # time span
usa_president %>% count(type, sort = TRUE)     # kinds of documents
summary(usa_president$n_words)   # how long they are


# =============================================================================
# PART A. WITHOUT QUANTEDA
# =============================================================================

# ---- A1. Keyword counting ----------------------------------------------------
# The simplest measure: does a document mention a word, and how often?
# \\b = word boundary, so "China" does not match inside other words.
# (?i) = ignore upper/lower case.

usa_president <- usa_president %>%
  mutate(
    china_any   = str_detect(text, "(?i)\\bchin(a|ese)\\b"),
    china_count = str_count(text,  "(?i)\\bchin(a|ese)\\b")
  )

mean(usa_president$china_any)    # share of releases that mention China
sum(usa_president$china_count)   # total mentions

# Which releases mention China most often?
usa_president %>%
  arrange(desc(china_count)) %>%
  select(date, type, title,links, china_count) %>%
  head(10)


# ---- A2. Your choices change the results -------------------------------------
# Same keyword, three different measures per month:
#   (a) number of releases that mention China
#   (b) share of releases that mention China
#   (c) China mentions per 10,000 words
# The White House publishes different numbers of releases each month,
# so (a) can rise just because there are more releases.

china_month <- usa_president %>%
  group_by(month) %>%
  summarise(
    n_releases    = n(),
    n_mention     = sum(china_any),
    share_mention = mean(china_any),
    per_10k_words = 10000 * sum(china_count) / sum(n_words)
  )

china_month

china_month %>%
  ggplot(aes(month, n_mention)) +
  geom_line() + geom_point() +
  labs(title = "(a) Number of releases mentioning China", x = NULL, y = NULL)

china_month %>%
  ggplot(aes(month, share_mention)) +
  geom_line() + geom_point() +
  labs(title = "(b) Share of releases mentioning China", x = NULL, y = NULL)

# Question: do (a) and (b) tell the same story? Which months differ?


# ---- A3. Read before you count: a hand-made KWIC ------------------------------
# KWIC = keyword in context. We cut out a window of characters around each hit.

kwic_by_hand <- function(texts, pattern, window = 60, n = 10) {
  hits <- tibble(text = texts) %>%
    mutate(pos = str_locate_all(text, pattern)) %>%
    mutate(pos = map(pos, as_tibble)) %>%
    unnest(pos) %>%
    mutate(context = str_sub(text, pmax(1, start - window), end + window))
  hits %>%
    slice_sample(n = min(n, nrow(hits))) %>%   # a random set of hits
    pull(context)
}

kwic_by_hand(usa_president$text, "(?i)\\btariffs?\\b")

# "deal" is a typical cooperation word -- but read the contexts:
kwic_by_hand(usa_president$text, "(?i)\\bdeal\\b")
# How many of these are about an international agreement, and how many are
# "a big deal", "deal with crime", "a great deal of"?


# ---- A4. A small +1/-1 dictionary by hand ------------------------------------
# Score for document i:  t_i = (sum of word scores) / (number of words)
# Cooperation words get +1, conflict words get -1.

coop_words     <- c("agreement", "agreements", "partner", "partners", "partnership",
                    "cooperation", "cooperate", "dialogue", "negotiate", "negotiations",
                    "friendship", "ally", "allies")
conflict_words <- c("threat", "threats", "sanction", "sanctions", "tariff", "tariffs",
                    "attack", "attacks", "hostile", "retaliate", "retaliation",
                    "adversary", "adversaries", "unfair")

# Turn a word list into one regex: \b(word1|word2|...)\b
to_regex <- function(words) paste0("(?i)\\b(", paste(words, collapse = "|"), ")\\b")

usa_president <- usa_president %>%
  mutate(
    n_coop       = str_count(text, to_regex(coop_words)),
    n_conflict   = str_count(text, to_regex(conflict_words)),
    score_byhand = (n_coop - n_conflict) / n_words
  )

# Most "conflictual" and most "cooperative" releases
usa_president %>% arrange(score_byhand)       %>% select(date, title, n_coop, n_conflict) %>% head(5)
usa_president %>% arrange(desc(score_byhand)) %>% select(date, title, n_coop, n_conflict) %>% head(5)

# Face validity: do these titles look right to you?


# =============================================================================
# PART B. WITH QUANTEDA
# =============================================================================

# ---- B1. Corpus, tokens, DFM -------------------------------------------------

corp <- corpus(usa_president, docid_field = "doc_id", text_field = "text")
summary(corp, n = 5)

toks <- corp %>%
  tokens(remove_punct = TRUE, remove_numbers = TRUE, remove_symbols = TRUE) %>%
  tokens_tolower()

dfmat <- dfm(toks)
dfmat                                              # documents x features, very sparse
topfeatures(dfmat, 20)                             # mostly "the", "and", "of" ...
dfmat %>% dfm_remove(stopwords("en")) %>% topfeatures(20)   # more informative


# ---- B2. KWIC ----------------------------------------------------------------
# Much shorter than our hand-made version, and it works on tokens.

kw_china <- kwic(toks, pattern = c("china", "chinese"), window = 6)
nrow(kw_china)
head(kw_china, 10)

# Phrases: use phrase()
kwic(toks, pattern = phrase("trade deal"), window = 6) %>% head(10)

# Read a random set, not just the first ones
kw_china[sample(nrow(kw_china), 10), ]


# ---- B3. The same +1/-1 dictionary in quanteda -------------------------------

dict_coop_conf <- dictionary(list(
  cooperation = coop_words,
  conflict    = conflict_words
))
dict_coop_conf

counts <- dfmat %>%
  dfm_lookup(dictionary = dict_coop_conf) %>%
  convert(to = "data.frame")

head(counts)

usa_president <- usa_president %>%
  mutate(
    n_tokens  = ntoken(dfmat),
    score_qtd = (counts$cooperation - counts$conflict) / n_tokens
  )

# Compare with Part A: very close, but not identical. Why?
# (Hint: how did we count words in Part A vs. tokens in quanteda?)
cor(usa_president$score_byhand, usa_president$score_qtd)

# Hawkishness towards China over time: only releases that mention China
usa_president %>%
  filter(china_any) %>%
  group_by(month) %>%
  summarise(score = mean(score_qtd), n = n()) %>%
  ggplot(aes(month, score)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line() + geom_point(aes(size = n)) +
  labs(title = "Cooperation minus conflict words, releases mentioning China",
       x = NULL, y = "score (per token)")


# ---- B4. Choices matter: exact words vs. glob patterns -----------------------
# A "*" at the end matches every word that starts with that string.

dict_exact <- dictionary(list(tariff = "tariff"))
dict_glob  <- dictionary(list(tariff = "tariff*"))

dfmat %>% dfm_lookup(dict_exact) %>% sum()   # only "tariff"
dfmat %>% dfm_lookup(dict_glob)  %>% sum()   # also "tariffs", "tariffed", ...

# Which words did the glob pick up?
dfmat %>% dfm_select(pattern = "tariff*") %>% topfeatures()

# Globs can also catch words you did NOT want:
dfmat %>% dfm_select(pattern = "deal*")     %>% topfeatures()   # "dealing", "dealers"
dfmat %>% dfm_select(pattern = "sanction*") %>% topfeatures()   # "sanctioned" = approved!


# ---- B5. An off-the-shelf dictionary: Lexicoder Sentiment (LSD 2015) --------
# Comes with quanteda. Built for political news coverage, not for
# White House trade statements.

names(data_dictionary_LSD2015)

lsd <- dfmat %>%
  dfm_lookup(data_dictionary_LSD2015[1:2]) %>%
  convert(to = "data.frame")

usa_president <- usa_president %>%
  mutate(sent_lsd = (lsd$positive - lsd$negative) / n_tokens)

# What drives the scores? Look at the matched words.
dfmat %>% dfm_select(pattern = data_dictionary_LSD2015$negative) %>% topfeatures(20)
dfmat %>% dfm_select(pattern = data_dictionary_LSD2015$positive) %>% topfeatures(20)

# Questions:
#  - The most frequent "positive" word is "united" -- from "United States".
#  - "critical" (critical minerals), "vice" (Vice President), "artificial"
#    (artificial intelligence) count as negative. Check with kwic():
kw_lsd <- kwic(toks, pattern = c("critical", "vice", "artificial"), window = 4)
kw_lsd[sample(nrow(kw_lsd), 10), ]
#  - Are "illegal", "crime", "threat" negative *tone*, or just the topic?
#  -> A dictionary built for one domain can fail in another.

# Most negative and most positive releases according to LSD: do you agree?
usa_president %>% arrange(sent_lsd)       %>% select(date, title) %>% head(5)
usa_president %>% arrange(desc(sent_lsd)) %>% select(date, title) %>% head(5)


# ---- B6. A dictionary as a pre-filter ----------------------------------------
# A common, sensible use: find *potentially* trade-related releases,
# then use better (more expensive) methods or human coding on those.

dict_trade <- dictionary(list(
  trade = c("trade", "tariff*", "import*", "export*", "duty", "duties",
            "customs", "wto", "trade deal*", "trade agreement*", "deficit*")
))

# Multi-word entries ("trade deal") need tokens_lookup() on tokens,
# not dfm_lookup() on the dfm
trade_counts <- toks %>% tokens_lookup(dict_trade) %>% dfm()

usa_president <- usa_president %>%
  mutate(trade_hits = as.numeric(trade_counts[, "trade"]),
         trade_flag = trade_hits >= 3)          # our (arbitrary!) threshold

mean(usa_president$trade_flag)    # share flagged as trade-related

# Try another threshold (1, 5, 10) and see how the share changes.
# How would we know which threshold is right? -> validation (Part C).


# =============================================================================
# PART C. OTHER LANGUAGES AND VALIDATION
# =============================================================================

# ---- C1. A small hand-coded dataset in 6 languages ---------------------------
# Made up for this lab. The same 7 statements in English, German, French,
# Spanish, Turkish, and Japanese (non-Latin script, no spaces between words).
# 'human' is our hand coding: is the statement conflictual towards China?
#   s1, s2  conflict, with typical conflict words
#   s3      conflict, but WITHOUT typical words (export controls)
#   s4, s5  cooperation
#   s6      cooperation, but WITH a conflict word (removing tariffs)
#   s7      neutral (domestic topic)

multi <- tribble(
  ~lang, ~stmt, ~text,
  # English
  "en", "s1", "We will impose new tariffs on Chinese steel and answer every threat with sanctions.",
  "en", "s2", "Any threat against Taiwan will be met with tough sanctions.",
  "en", "s3", "We will cut China off from our advanced chips with new export controls.",
  "en", "s4", "Our partnership with China depends on dialogue and a fair trade agreement.",
  "en", "s5", "Today we signed a cooperation agreement with Beijing on climate change.",
  "en", "s6", "Next year we will remove all tariffs on Chinese goods.",
  "en", "s7", "The minister met farmers to discuss the harvest and new rail lines.",
  # German
  "de", "s1", "Wir verhängen neue Strafzölle auf chinesischen Stahl und antworten auf jede Drohung mit Sanktionen.",
  "de", "s2", "Jede Bedrohung Taiwans wird hart bestraft.",
  "de", "s3", "Mit neuen Exportkontrollen schneiden wir China von unseren modernen Chips ab.",
  "de", "s4", "Unsere Partnerschaft mit China beruht auf Dialog und einem fairen Handelsabkommen.",
  "de", "s5", "Heute haben wir mit Peking ein Kooperationsabkommen zum Klimaschutz unterzeichnet.",
  "de", "s6", "Im nächsten Jahr schaffen wir alle Zölle auf chinesische Waren ab.",
  "de", "s7", "Die Ministerin traf Landwirte, um über die Ernte und neue Bahnstrecken zu sprechen.",
  # French
  "fr", "s1", "Nous imposerons de nouveaux droits de douane sur l'acier chinois et répondrons à chaque menace par des sanctions.",
  "fr", "s2", "Toute menace contre Taïwan sera suivie de sanctions sévères.",
  "fr", "s3", "Avec de nouveaux contrôles à l'exportation, nous priverons la Chine de nos puces avancées.",
  "fr", "s4", "Notre partenariat avec la Chine repose sur le dialogue et un accord commercial équitable.",
  "fr", "s5", "Aujourd'hui, nous avons signé avec Pékin un accord de coopération sur le climat.",
  "fr", "s6", "L'année prochaine, nous supprimerons tous les droits de douane sur les produits chinois.",
  "fr", "s7", "La ministre a rencontré des agriculteurs pour parler de la récolte et des nouvelles lignes ferroviaires.",
  # Spanish
  "es", "s1", "Impondremos nuevos aranceles al acero chino y responderemos a cada amenaza con sanciones.",
  "es", "s2", "Cualquier amenaza contra Taiwán recibirá duras sanciones.",
  "es", "s3", "Con nuevos controles a la exportación cortaremos el acceso de China a nuestros chips avanzados.",
  "es", "s4", "Nuestra asociación con China depende del diálogo y de un acuerdo comercial justo.",
  "es", "s5", "Hoy firmamos con Pekín un acuerdo de cooperación sobre el clima.",
  "es", "s6", "El próximo año eliminaremos todos los aranceles a los productos chinos.",
  "es", "s7", "La ministra se reunió con agricultores para hablar de la cosecha y de nuevas líneas de tren.",
  # Turkish
  "tr", "s1", "Çin çeliğine yeni gümrük vergileri uygulayacağız ve her tehdide yaptırımlarla karşılık vereceğiz.",
  "tr", "s2", "Tayvan'a yönelik her tehdit sert yaptırımlarla karşılanacak.",
  "tr", "s3", "Yeni ihracat kontrolleriyle Çin'in gelişmiş çiplerimize erişimini keseceğiz.",
  "tr", "s4", "Çin ile ortaklığımız diyaloğa ve adil bir ticaret anlaşmasına dayanıyor.",
  "tr", "s5", "İşbirliğimizi Pekin ile iklim konusunda derinleştiriyoruz.",
  "tr", "s6", "Gelecek yıl Çin mallarına uygulanan tüm gümrük vergilerini kaldıracağız.",
  "tr", "s7", "Bakan, hasadı ve yeni demiryolu hatlarını konuşmak için çiftçilerle bir araya geldi.",
  # Japanese
  "ja", "s1", "我々は中国製の鉄鋼に新たな関税を課し、あらゆる脅威に制裁で対応する。",
  "ja", "s2", "台湾へのいかなる脅威にも厳しい制裁で応じる。",
  "ja", "s3", "新たな輸出規制により、中国が我々の先端半導体を入手できないようにする。",
  "ja", "s4", "中国とのパートナーシップは、対話と公正な貿易協定にかかっている。",
  "ja", "s5", "本日、我々は北京と気候変動に関する協力協定に署名した。",
  "ja", "s6", "来年、中国製品に対するすべての関税を撤廃する。",
  "ja", "s7", "大臣は農家と会い、収穫と新しい鉄道路線について話し合った。"
) %>%
  mutate(
    doc_id = paste(lang, stmt, sep = "_"),
    human  = case_when(stmt %in% c("s1", "s2", "s3") ~ "conflict",
                       stmt %in% c("s4", "s5", "s6") ~ "cooperation",
                       TRUE                          ~ "neutral")
  )

multi %>% count(lang)
multi %>% count(human)

corp_m <- corpus(multi, docid_field = "doc_id", text_field = "text")
toks_m <- corp_m %>% tokens(remove_punct = TRUE) %>% tokens_tolower()

# Japanese has no spaces between words. quanteda guesses the word boundaries
# (good, but not perfect -- e.g. "貿易協定" = "trade agreement" stays one token):
toks_m[c("ja_s1", "ja_s4")]


# ---- C2. An English dictionary on multilingual text --------------------------

toks_m %>%
  tokens_lookup(dict_coop_conf) %>%
  dfm() %>%
  convert(to = "data.frame") %>%
  head(14)
# Only the English texts get scores. Everything else looks "neutral" --
# which is wrong, not neutral.


# ---- C3. One dictionary per language ------------------------------------------
# Globs help with word endings, but each language has its own traps:
#   German:  compounds ("Strafzölle", "Handelsabkommen") -> "*zöll*", "*abkommen*";
#            umlauts: "Zoll" vs. "Zölle" are different strings;
#            prefixes: "Bedrohung" does not match "drohung*"
#   French/Spanish: multi-word terms ("droits de douane") and accents
#   Turkish: many suffixes ("yaptırımlarla" = "with sanctions") -> "yaptırım*";
#            and the capital "İ": tokens_tolower() turns "İşbirliği" into
#            "i̇şbirliği" (i + an extra dot), which no longer matches "işbirliği*"
#   Japanese: no spaces, so the tokenizer decides what a "word" is;
#            compounds like "貿易協定" (trade agreement) need "*協定*"

dict_multi <- dictionary(list(
  cooperation = c(
    "agreement*", "partner*", "cooperat*", "dialogue",                 # en
    "*abkommen*", "partnerschaft*", "kooperation*", "dialog*",         # de
    "accord*", "partenariat*", "coopération*", "dialogue",             # fr
    "acuerdo*", "asociación*", "cooperación*", "diálogo*",             # es
    "anlaşma*", "ortaklı*", "işbirliği*", "diyalo*",                   # tr
    "*協定*", "パートナーシップ*", "*協力*", "*対話*"                         # ja
  ),
  conflict = c(
    "tariff*", "sanction*", "threat*",                                 # en
    "*zoll*", "*zöll*", "sanktion*", "drohung*",                       # de
    "droits de douane", "sanction*", "menace*",                        # fr
    "arancel*", "sanci*", "amenaza*",                                  # es
    "gümrük*", "yaptırım*", "tehdi*",                                  # tr
    "*関税*", "*制裁*", "*脅威*"                                        # ja
  )
))

dict_scores <- toks_m %>%
  tokens_lookup(dict_multi) %>%
  dfm() %>%
  convert(to = "data.frame") %>%
  as_tibble()

multi <- multi %>%
  left_join(dict_scores, by = "doc_id") %>%
  mutate(dict_label = case_when(conflict > cooperation ~ "conflict",
                                cooperation > conflict ~ "cooperation",
                                TRUE                   ~ "neutral"))

multi %>% select(doc_id, human, dict_label, cooperation, conflict) %>% print(n = Inf)

# Where does the dictionary disagree with the human coding?
multi %>% filter(human != dict_label) %>% select(doc_id, human, dict_label, text)

# Use kwic() to see which words were (not) matched, e.g. in German:
kwic(toks_m, pattern = dict_multi, window = 3) %>%
  as_tibble() %>%
  filter(str_starts(docname, "de")) %>%
  distinct(docname, from, .keep_all = TRUE) %>%
  select(docname, keyword, pattern)

# And in Turkish: why is tr_s5 missing?
toks_m["tr_s5"]


# ---- C4. Validation: precision and recall ------------------------------------
# We treat the human coding as the benchmark (concurrent validity).
# For the category "conflict":
#   Precision: of the statements the dictionary calls conflict, how many are conflict?
#   Recall:    of the conflict statements, how many does the dictionary find?

validate <- function(data, category) {
  data %>%
    summarise(
      TP = sum(dict_label == category & human == category),  # found, correct
      FP = sum(dict_label == category & human != category),  # found, but wrong
      FN = sum(dict_label != category & human == category),  # missed
      precision = TP / (TP + FP),
      recall    = TP / (TP + FN),
      F1        = 2 * precision * recall / (precision + recall)
    )
}

# Confusion table: human (rows) vs. dictionary (columns)
table(human = multi$human, dictionary = multi$dict_label)

# (1) Pooled: all 42 statements together, as if they were one language
pooled <- bind_rows(
  multi %>% validate("conflict")    %>% mutate(category = "conflict"),
  multi %>% validate("cooperation") %>% mutate(category = "cooperation")
) %>%
  select(category, everything())
pooled

# (2) Per language: is the dictionary equally good in every language?
by_lang <- bind_rows(
  multi %>% group_by(lang) %>% validate("conflict")    %>% mutate(category = "conflict"),
  multi %>% group_by(lang) %>% validate("cooperation") %>% mutate(category = "cooperation")
) %>%
  select(category, lang, everything()) %>%
  arrange(category, lang)
by_lang %>% print(n = Inf)

# The pooled numbers hide that some languages do much worse than others.
by_lang %>%
  ggplot(aes(lang, recall)) +
  geom_col() +
  geom_hline(data = pooled, aes(yintercept = recall), linetype = "dashed") +
  facet_wrap(~ category) +
  labs(title = "Recall by language (dashed line = pooled recall)",
       x = NULL, y = "recall")

# Questions:
#  - Which statements are false negatives and false positives? Why?
#    (s3: export controls -- no conflict word; s6: removing tariffs;
#     de_s2: "Bedrohung" vs. "drohung*"; tr_s5: the Turkish "İ")
#  - Fix the German and Turkish problems in dict_multi (hint: "*drohung*",
#    "*şbirliğ*") and run C3 and C4 again.
#  - Add "export control*" (and its translations) to the dictionary.
#    What happens to recall? And to precision?
#  - With 42 statements, how much would you trust these numbers?
#  - Alternatives: translate everything to English first (machine translation),
#    or use multilingual models / LLMs (later in the course).
# =============================================================================
# PART D. COMPARING ACTORS
# =============================================================================
# Dictionary scores can also be used to compare actors: presidents, parties,
# ministries, international organisations ...
# A small fake dataset: 4 statements each by 5 presidents.
# (Leaders and countries are fictional.)

presidents <- tribble(
  ~president, ~text,
  "Viktor Haldane (Norvania)", "We will answer every threat with sanctions and new tariffs.",
  "Viktor Haldane (Norvania)", "Our adversaries must know that any attack will meet retaliation.",
  "Viktor Haldane (Norvania)", "Unfair trade practices will be punished with tariffs.",
  "Viktor Haldane (Norvania)", "We signed an agreement with our allies on defence spending.",
  "Amara Lindqvist (Solenne)", "Dialogue with our partners is the only way forward.",
  "Amara Lindqvist (Solenne)", "We will negotiate a new trade agreement next year.",
  "Amara Lindqvist (Solenne)", "Cooperation on climate change benefits all partners.",
  "Amara Lindqvist (Solenne)", "We will not accept threats against our allies.",
  "Rafael Montero (Estravia)", "We welcome negotiations, but tariffs remain on the table.",
  "Rafael Montero (Estravia)", "Our partnership is strong, yet we will respond to any attack.",
  "Rafael Montero (Estravia)", "Sanctions will stay until there is real dialogue.",
  "Rafael Montero (Estravia)", "We hope for a fair agreement with all partners.",
  "Ingrid Valko (Arland)",     "The economy grew by three percent this year.",
  "Ingrid Valko (Arland)",     "We opened new schools and hospitals across the country.",
  "Ingrid Valko (Arland)",     "We signed a cooperation agreement on research with our partners.",
  "Ingrid Valko (Arland)",     "The new railway line will connect our largest cities.",
  "Kemal Draganov (Torvak)",   "Hostile powers threaten our borders every day.",
  "Kemal Draganov (Torvak)",   "We will impose sanctions on every adversary.",
  "Kemal Draganov (Torvak)",   "Any attack will be met with immediate retaliation.",
  "Kemal Draganov (Torvak)",   "Tariffs protect our workers from unfair competition."
) %>%
  mutate(doc_id = paste0("p", row_number()))

pres_scores <- corpus(presidents, docid_field = "doc_id", text_field = "text") %>%
  tokens(remove_punct = TRUE) %>%
  tokens_tolower() %>%
  tokens_lookup(dict_coop_conf) %>%          # the +1/-1 dictionary from A4/B3
  dfm() %>%
  convert(to = "data.frame") %>%
  as_tibble()

presidents <- presidents %>%
  left_join(pres_scores, by = "doc_id") %>%
  mutate(n_tokens = ntoken(tokens(text, remove_punct = TRUE)),
         score    = (cooperation - conflict) / n_tokens)

# One score per president: average over their statements
pres_summary <- presidents %>%
  group_by(president) %>%
  summarise(mean_score   = mean(score),
            cooperation  = sum(cooperation),
            conflict     = sum(conflict),
            n_statements = n())
pres_summary

pres_summary %>%
  ggplot(aes(x = reorder(president, mean_score), y = mean_score)) +
  geom_col() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  coord_flip() +
  labs(
       x = NULL, y = "mean score (per token)")

# Questions:
#  - Valko (Arland) talks mostly about domestic issues. Is she "cooperative",
#    or just not talking about foreign policy? What does a score near 0 mean?
#  - Montero (Estravia) mixes both. Does the average hide anything?
#  - "We will NOT accept threats" (Lindqvist) counts as conflict. Is that right?
