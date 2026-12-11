# ------------------------------------------------------------
# Simon visual (rebuilt): Twitch languages as super-nodes
# B DATA 411: Network Analysis and Visualization, final project
# By: Nikolai Decneut and Simon Mehari
#
# This is Simon's language chart, rebuilt to match the look of the
# other project visuals. It is the same code as Visual 1 in
# "Untangling-The-Twitch-Complex.R", pulled out so it can run by itself.
#
# What the chart shows:
#   Each circle is one broadcast language (a super-node).
#   Bigger circle = more broadcasters in that language.
#   Darker purple = a higher share of affiliates.
#   Lines        = language pairs with 500 or more mutual follows.
#
# Data: Twitch Gamers Social Network (Rozemberczki & Sarkar),
# from the Stanford Network Analysis Project (SNAP), collected in
# Spring 2018.
# https://snap.stanford.edu/data/twitch_gamers.html
#
# Run it top to bottom. It takes about 1 minute.
# ------------------------------------------------------------

# 1. Setup ----------------------------------------------------

packages <- c("data.table", "dplyr", "igraph", "ggraph", "ggplot2", "scales")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}
# installed.packages() lists the packages already on this computer.
# install.packages() downloads only the ones that are missing, so the
# script does not reinstall everything each time it runs.
# repos = tells R which website to download the packages from.

library(data.table)   # fread() reads large CSV files quickly
library(dplyr)        # mutate(), group_by(), summarise() for data tables
library(igraph)       # builds the graph object and the super-nodes
library(ggraph)       # draws networks using ggplot2 style code
library(ggplot2)      # themes, titles, and saving the plot
# library() loads a package so its functions are available.

getwd()
project_folder <- "/Users/nikolaidecneut/Documents/Senior year/Network Analysis/RFiles/twitch_gamers"
if (dir.exists(project_folder)) setwd(project_folder)
# getwd() prints the folder R is working in. setwd() changes it.
# dir.exists() checks that the folder is on this computer first, so the
# script still runs on another computer. If you are on another computer,
# open this file from the folder that holds the two CSV files.

dir.create("figures", showWarnings = FALSE)
# dir.create() makes the folder where the chart gets saved.
# showWarnings = FALSE keeps R quiet if the folder already exists.


# 2. Load the data ---------------------------------------------

features <- fread("large_twitch_features.csv", data.table = FALSE)
edges    <- fread("large_twitch_edges.csv", data.table = FALSE)
# fread() reads a CSV file into a table. It is much faster than read.csv(),
# which matters here because the edge file has almost 7 million rows.
# data.table = FALSE returns a regular data frame, like read.csv() does.

head(features)
head(edges)
# head() shows the first few rows so we can check the column names.

dim(features) # 168114 accounts, 9 columns
dim(edges)    # 6797557 mutual follows, 2 columns
# dim() gives the number of rows and columns.

stopifnot(!anyDuplicated(features$numeric_id), !anyNA(features))
stopifnot(all(c(edges$numeric_id_1, edges$numeric_id_2) %in% features$numeric_id))
# stopifnot() stops the script if a check fails. These checks make sure
# every account appears once, nothing is missing, and every account in a
# tie also appears in the account table.

# The language column uses codes. This lookup gives each code a full name.
lang_names <- c(
  "CS" = "Czech",     "DA" = "Danish",    "DE" = "German",
  "EN" = "English",   "ES" = "Spanish",   "FI" = "Finnish",
  "FR" = "French",    "HU" = "Hungarian", "IT" = "Italian",
  "JA" = "Japanese",  "KO" = "Korean",    "NL" = "Dutch",
  "NO" = "Norwegian", "OTHER" = "Other",  "PL" = "Polish",
  "PT" = "Portuguese", "RU" = "Russian",  "SV" = "Swedish",
  "TH" = "Thai",      "TR" = "Turkish",   "ZH" = "Chinese"
)

features <- features %>%
  mutate(language_name = unname(lang_names[language]))
# mutate() adds a new column. lang_names[language] looks up the full name
# for each code, and unname() drops the labels so only the names are saved.

stopifnot(!anyNA(features$language_name))
# Checks that every language code was found in the lookup.


# 3. Create the graph object -----------------------------------

node_table <- features %>%
  select(numeric_id, language_name)
# select() keeps only the columns we need on the nodes. igraph treats the
# FIRST column as the node ID, so numeric_id has to come first.

twitch <- graph_from_data_frame(d = edges, vertices = node_table, directed = FALSE)
# graph_from_data_frame() turns the two edge columns into ties and attaches
# the node_table columns to the nodes. directed = FALSE because a mutual
# follow has no direction: both accounts follow each other.

vcount(twitch) # vcount() counts nodes; 168114
ecount(twitch) # ecount() counts edges; 6797557

E(twitch)$weight <- 1
# E() selects the edges. Every tie gets a weight of 1 so they can be added up.

lang_levels <- sort(unique(V(twitch)$language_name))
lang_id     <- match(V(twitch)$language_name, lang_levels)
# V() selects the nodes. match() gives each account the number of its
# language (1 to 21) in alphabetical order.


# 4. Colors and theme ------------------------------------------

# A soft University of Washington color scheme, the same one used by the other visuals.
uw_purple     <- "#4b2e83"   # Husky Purple
uw_lavender   <- "#c5b4e3"   # light purple
uw_cream      <- "#f1ead8"   # very light gold
uw_gray       <- "#8a8d93"   # neutral gray for ties and notes
uw_ink        <- "#2b2140"   # dark purple-gray for text

theme_twitch <- function() {
  theme_void(base_size = 12) +
    theme(plot.title      = element_text(face = "bold", size = 16, color = uw_purple),
          plot.subtitle   = element_text(size = 10.5, color = uw_ink,
                                         margin = margin(t = 4, b = 8)),
          plot.caption    = element_text(size = 8.5, color = uw_gray, hjust = 0),
          legend.title    = element_text(size = 9.5, color = uw_ink, face = "bold"),
          legend.text     = element_text(size = 9, color = uw_ink),
          plot.background = element_rect(fill = "white", color = NA),
          plot.margin     = margin(16, 16, 12, 16))
}
# function() saves these settings under one name so the plot can
# reuse them. theme_void() removes axes and grid lines, which a network
# plot does not need. theme() then sets the fonts, colors, and margins.

data_note <- "Data: Twitch Gamers Social Network (Rozemberczki & Sarkar), SNAP."


# 5. Build the language super-nodes ----------------------------

# A super-node stands for a whole group. Here each language becomes one
# node, and the ties between two languages are added together.

super <- contract(twitch, lang_id, vertex.attr.comb = "ignore")
# contract() merges all accounts that share a language into one node.
# The ties stay, so there are now many repeated ties between the 21 nodes.

super <- simplify(super, remove.multiple = TRUE, remove.loops = FALSE,
                  edge.attr.comb = list(weight = "sum"))
# simplify() combines the repeated ties into one tie per language pair and
# adds up their weights, so weight = number of mutual follows.
# remove.loops = FALSE keeps ties inside one language (a node tied to
# itself) so we can count them before dropping them.

V(super)$name <- lang_levels
# Names the 21 super-nodes with their language.

within_language <- sum(E(super)$weight[which_loop(super)]) / ecount(twitch)
round(within_language, 3) # 0.9
# which_loop() is TRUE for ties that start and end on the same node. This
# is the share of all mutual follows that stay inside one language.

lang_table <- features %>%
  group_by(language_name) %>%
  summarise(broadcasters   = n(),
            affiliate_rate = mean(affiliate) * 100)
# One row per language: number of accounts and the percent who are affiliates.

print(arrange(lang_table, desc(broadcasters)), n = 21)
# arrange(desc()) sorts from the largest language to the smallest.

V(super)$broadcasters   <- lang_table$broadcasters[match(V(super)$name, lang_table$language_name)]
V(super)$affiliate_rate <- lang_table$affiliate_rate[match(V(super)$name, lang_table$language_name)]
# match() lines each language in the table up with its super-node.

super <- simplify(super, remove.multiple = FALSE, remove.loops = TRUE)
super <- delete_edges(super, E(super)[weight < 500])
# The first line drops the within-language ties. delete_edges() then keeps
# only the major bridges: language pairs with 500 or more mutual follows.

ecount(super) # number of language pairs shown in the chart


# 6. Draw the chart --------------------------------------------

set.seed(42)
# Same seed as Simon's original chart, so the layout repeats every run.

simon_visual <- ggraph(super, layout = "fr") +
  geom_edge_link(aes(width = weight, alpha = weight), color = uw_gray) +
  geom_node_point(aes(size = broadcasters, fill = affiliate_rate),
                  shape = 21, color = uw_ink, stroke = 0.3) +
  geom_node_label(aes(label = name), repel = TRUE, size = 3.3,
                  color = uw_ink, fill = alpha("white", 0.8),
                  label.size = 0, label.padding = unit(0.12, "lines"),
                  box.padding = 0.5, max.overlaps = Inf, seed = 42) +
  scale_edge_width(range = c(0.3, 3), trans = "log10", guide = "none") +
  scale_edge_alpha(range = c(0.2, 0.75), trans = "log10",
                   labels = scales::comma, name = "Mutual follows") +
  scale_size_continuous(range = c(4, 20), trans = "log10",
                        labels = scales::comma, name = "Broadcasters") +
  scale_fill_gradient(low = "#e6dcc3", high = uw_purple,
                      name = "Affiliate rate (%)") +
  guides(size = guide_legend(override.aes = list(fill = uw_lavender,
                                                 color = uw_ink))) +
  scale_x_continuous(expand = expansion(mult = 0.12)) +
  scale_y_continuous(expand = expansion(mult = 0.12)) +
  labs(title    = "Twitch broadcaster languages and affiliate adoption",
       subtitle = "21 language super-nodes built from 168,114 accounts. Lines show language pairs with 500 or more mutual follows.",
       caption  = data_note) +
  theme_twitch()
# ggraph() starts the plot; layout = "fr" pulls strongly tied languages together.
# geom_edge_link() draws the ties; thicker and darker = more mutual follows.
# geom_node_point() draws the languages; bigger = more broadcasters and
# darker purple = a higher share of affiliates. shape = 21 is a filled
# circle with an outline. geom_node_label() adds the names, and
# repel = TRUE moves them so they do not overlap.
# The scale_ lines set the size and color ranges. trans = "log10" keeps
# English (74% of accounts) from making every other language tiny.
# guides() fills in the circles of the size legend so they can be seen.
# expansion() adds space around the plot so labels are not cut off.

simon_visual
ggsave("figures/simon_visual_rebuilt.png", simon_visual,
       width = 11, height = 8, dpi = 300)
# ggsave() saves the plot as an image. dpi = 300 keeps it sharp.

# WRITE-UP: describe what the language chart shows.
