# ------------------------------------------------------------
# Untangling The Twitch Complex
# B DATA 411: Network Analysis and Visualization, final project
# By: Nikolai Decneut and Simon Mehari
#
# Question: do Twitch accounts with more mutual connections also
# have more channel views, and is that different for affiliates?
#
# Data: Twitch Gamers Social Network (Rozemberczki & Sarkar),
# from the Stanford Network Analysis Project (SNAP), collected in
# Spring 2018.
# https://snap.stanford.edu/data/twitch_gamers.html
#   large_twitch_features.csv : one row per Twitch account (the nodes)
#   large_twitch_edges.csv    : one row per mutual follow (the ties)
#
# This script makes three visuals and saves them in a "figures" folder:
#   Visual 1 : language super-node network (Simon's chart)
#   Visual 2 : interactive chart about reach (connections vs. views)
#   Visual 3 : static network graph that shows what we are working with
#
# Run it top to bottom. The whole script takes about 2 minutes.
# Lines marked "WRITE-UP" are places where our own writing goes.
# ------------------------------------------------------------

# 1. Setup ----------------------------------------------------

packages <- c("data.table", "dplyr", "igraph", "ggraph",
              "ggplot2", "plotly", "htmlwidgets", "scales")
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
library(igraph)       # builds the graph object and calculates the measures
library(ggraph)       # draws networks using ggplot2 style code
library(ggplot2)      # themes, titles, and saving the static plots
library(plotly)       # makes the interactive chart
library(htmlwidgets)  # saves the interactive chart as a web page file
# library() loads a package so its functions are available.

getwd()
project_folder <- "/Users/nikolaidecneut/Documents/Senior year/Network Analysis/RFiles/twitch_gamers"
if (dir.exists(project_folder)) setwd(project_folder)
# getwd() prints the folder R is working in. setwd() changes it.
# dir.exists() checks that the folder is on this computer first, so the
# script still runs on another computer. If you are on another computer,
# open this file from the folder that holds the two CSV files.

dir.create("figures", showWarnings = FALSE)
# dir.create() makes the folder where the three visuals get saved.
# showWarnings = FALSE keeps R quiet if the folder already exists.

set.seed(411)
# set.seed() makes random choices (samples and layouts) repeat every run.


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
  mutate(language_name   = unname(lang_names[language]),
         affiliate_group = if_else(affiliate == 1, "Affiliate", "Not affiliate"))
# mutate() adds new columns. lang_names[language] looks up the full name
# for each code, and unname() drops the labels so only the names are saved.
# if_else() turns the 1/0 affiliate column into readable labels.

stopifnot(!anyNA(features$language_name))
# Checks that every language code was found in the lookup.


# 3. Create the graph object -----------------------------------

node_table <- features %>%
  select(numeric_id, language_name, affiliate_group, views)
# select() keeps only the columns we need on the nodes. igraph treats the
# FIRST column as the node ID, so numeric_id has to come first.

twitch <- graph_from_data_frame(d = edges, vertices = node_table, directed = FALSE)
# graph_from_data_frame() turns the two edge columns into ties and attaches
# the node_table columns to the nodes. directed = FALSE because a mutual
# follow has no direction: both accounts follow each other.

vcount(twitch) # vcount() counts nodes; 168114
ecount(twitch) # ecount() counts edges; 6797557
is_simple(twitch)    # TRUE means no repeated ties and no self ties
is_connected(twitch) # TRUE means every account can reach every other one
components(twitch)$no # number of connected components; 1


# 4. Network measures ------------------------------------------

# 4a. Whole network: how tightly is it tied together?
net_density      <- edge_density(twitch)
net_transitivity <- transitivity(twitch, type = "global")
net_central      <- centr_degree(twitch, loops = FALSE)$centralization
# edge_density() is the share of all possible ties that actually exist.
# transitivity() is the share of "two friends of one account" pairs that
# are also tied to each other (closed triangles).
# centr_degree() shows how much the ties pile up on a few accounts
# (0 = everyone equal, 1 = one account holds everything).

round(c(density = net_density, transitivity = net_transitivity,
        centralization = net_central), 4)
# density 0.0005, transitivity 0.0184, centralization 0.2094

# 4b. Each account: how many mutual connections does it have?
features$connections <- degree(twitch)[as.character(features$numeric_id)]
# degree() counts the ties on each node. Matching on the node name makes
# sure each count lands on the right account even if the row order differs.

stopifnot(!anyNA(features$connections))
summary(features$connections)
# summary() gives the smallest, middle, average, and largest values.
# The median account has 32 connections, but the largest has 35279.

quantile(features$connections, c(0.50, 0.90, 0.99))
# quantile() gives the value that a chosen share of accounts fall below.

# 4c. Our main question: do connections and views rise together?
# Views are extremely uneven (a few accounts hold most of them), so we use
# the Spearman correlation. It compares RANKS, not raw numbers, so a few
# giant accounts cannot drive the answer. 0 = no pattern, 1 = perfect.
reach_all <- cor(features$connections, features$views, method = "spearman")

reach_by_status <- features %>%
  group_by(affiliate_group) %>%
  summarise(accounts           = n(),
            median_connections = median(connections),
            median_views       = median(views),
            spearman           = cor(connections, views, method = "spearman"))
# group_by() splits the accounts by affiliate status, and summarise()
# calculates one row of results for each group. n() counts the rows.

round(reach_all, 3) # 0.514
reach_by_status

# 4d. Connection bands, used for the lines in Visual 2.
# Each band doubles: 1, 2-3, 4-7, 8-15, ... so both small and huge
# accounts get a fair number of points.
band_table <- features %>%
  mutate(band = floor(log2(connections))) %>%
  group_by(affiliate_group, band) %>%
  summarise(accounts     = n(),
            connections  = median(connections),
            median_views = median(views),
            .groups = "drop") %>%
  filter(accounts >= 30) %>%
  mutate(band_label = paste0(2^band, " to ", 2^(band + 1) - 1))
# log2() and floor() place each account in its band. filter() drops bands
# with fewer than 30 accounts because their medians are not reliable.
# paste0() builds the label for the band, such as "8 to 15".

print(band_table, n = 40)

# 4e. Language: do accounts mostly connect within their own language?
E(twitch)$weight <- 1
# E() selects the edges. Every tie gets a weight of 1 so they can be added up.

lang_levels <- sort(unique(V(twitch)$language_name))
lang_id     <- match(V(twitch)$language_name, lang_levels)
# V() selects the nodes. match() gives each account the number of its
# language (1 to 21) in alphabetical order.

lang_assort <- assortativity_nominal(twitch, lang_id, directed = FALSE)
round(lang_assort, 3) # 0.625
# assortativity_nominal() measures whether ties connect accounts in the
# same category. 0 = language does not matter, 1 = ties never cross languages.

# 4f. Hubs: checking the numbers quoted in the write-up.
top_cut <- quantile(features$connections, 0.99)
top_ids <- features$numeric_id[features$connections >= top_cut]
# quantile() finds the connection count that 99% of accounts fall below
# (741). Accounts at or above it are the top 1% of hubs.

touches_hub <- edges$numeric_id_1 %in% top_ids | edges$numeric_id_2 %in% top_ids
# %in% checks whether each end of a tie is one of the hubs. The | means
# "or", so a tie counts if at least one of its two accounts is a hub.

length(top_ids)             # 1685 accounts
round(mean(touches_hub), 3) # 0.453
# length() counts the hubs. mean() of TRUE/FALSE values gives the share
# that are TRUE, so 45.3% of all mutual follows touch a top 1% hub.

spotlight_columns <- c("numeric_id", "language_name", "views", "connections")
features[which.max(features$views), spotlight_columns]
features[which.max(features$connections), spotlight_columns]
# which.max() gives the row with the largest value. The first line is the
# most viewed account (Russian) and the second is the biggest hub (English).

# WRITE-UP (analysis): explain what density, transitivity, centralization,
# the Spearman correlations, and language assortativity tell us.


# 5. Colors and theme ------------------------------------------

# A soft University of Washington color scheme, used by all three visuals.
uw_purple     <- "#4b2e83"   # Husky Purple
uw_gold       <- "#b7a57a"   # Husky Gold
uw_gold_dark  <- "#85754d"   # Metallic gold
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
# function() saves these settings under one name so both static plots can
# reuse them. theme_void() removes axes and grid lines, which a network
# plot does not need. theme() then sets the fonts, colors, and margins.

data_note <- "Data: Twitch Gamers Social Network (Rozemberczki & Sarkar), SNAP."


# 6. Visual 1: language super-nodes (Simon's chart) ------------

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

set.seed(42)
# Same seed as Simon's original chart, so the layout repeats every run.

visual1 <- ggraph(super, layout = "fr") +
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

visual1
ggsave("figures/visual1_language_supernodes.png", visual1,
       width = 11, height = 8, dpi = 300)
# ggsave() saves the plot as an image. dpi = 300 keeps it sharp.

# WRITE-UP (Visual 1): describe what the language chart shows.


# 7. Visual 2: interactive reach chart -------------------------

# Do better-connected accounts have more views? Each dot is one account.
# Drawing all 168,114 dots would be slow in a browser, so we draw a
# random sample of dots. The lines still use EVERY account.

dot_sample <- features %>%
  group_by(affiliate_group) %>%
  slice_sample(n = 2500) %>%
  ungroup() %>%
  mutate(hover = paste0("Account ", numeric_id, " (", language_name, ")",
                        "<br>", affiliate_group,
                        "<br>Mutual connections: ", scales::comma(connections),
                        "<br>Channel views: ", scales::comma(views)))
# slice_sample() picks 2500 random accounts from each affiliate group.
# The hover column is the text that pops up for each dot. <br> starts a
# new line, and comma() adds thousands separators.

band_table <- band_table %>%
  mutate(hover = paste0(affiliate_group, " accounts with ", band_label,
                        " connections",
                        "<br>Accounts in this band: ", scales::comma(accounts),
                        "<br>Median views: ", scales::comma(median_views)))

status_colors <- c("Affiliate" = uw_purple, "Not affiliate" = uw_gold)
line_colors   <- c("Affiliate" = "#32006e", "Not affiliate" = uw_gold_dark)
# One color per affiliate group: lighter for the dots, darker for the lines.

rho <- setNames(round(reach_by_status$spearman, 2), reach_by_status$affiliate_group)
# setNames() labels each correlation with its group so we can look it up.

visual2 <- plot_ly()
# plot_ly() starts an empty interactive chart. Layers get added below.

for (group in names(status_colors)) {
  dots <- filter(dot_sample, affiliate_group == group)
  visual2 <- add_trace(visual2, data = dots, type = "scattergl", mode = "markers",
                       x = ~connections, y = ~views + 1,
                       name = paste(group, "accounts"), legendgroup = group,
                       text = ~hover, hoverinfo = "text",
                       marker = list(color = status_colors[[group]],
                                     size = 5, opacity = 0.35))
}
# for() repeats the code once per affiliate group. add_trace() adds a layer
# of dots. "scattergl" is a faster kind of scatter plot for many points.
# views + 1 lets accounts with zero views appear on a log scale.

for (group in names(status_colors)) {
  band <- filter(band_table, affiliate_group == group)
  visual2 <- add_trace(visual2, data = band, type = "scatter", mode = "lines+markers",
                       x = ~connections, y = ~median_views + 1,
                       name = paste(group, "median"), legendgroup = group,
                       text = ~hover, hoverinfo = "text",
                       line = list(color = line_colors[[group]], width = 3),
                       marker = list(color = line_colors[[group]], size = 8,
                                     line = list(color = "white", width = 1)))
}
# This layer adds one line per group: the median views in each connection band.

axis_style <- list(gridcolor = "#ece8f1", zeroline = FALSE,
                   linecolor = "#cfc8dc", tickfont = list(color = uw_ink))
# list() bundles settings. This one is shared by both axes.

visual2 <- visual2 %>%
  layout(
    title = list(text = paste0(
      "<b>Do better-connected accounts have more views?</b>",
      "<br><sup>Rank correlation between connections and views: ",
      rho[["Affiliate"]], " for affiliates, ",
      rho[["Not affiliate"]], " for non-affiliates</sup>"),
      x = 0.02, xanchor = "left", font = list(color = uw_purple, size = 19)),
    xaxis = c(list(title = "Mutual connections (degree)", type = "log"), axis_style),
    yaxis = c(list(title = "Channel views", type = "log"), axis_style),
    legend = list(orientation = "h", x = 0, y = -0.18,
                  font = list(color = uw_ink)),
    font = list(family = "Open Sans, Helvetica, Arial, sans-serif", color = uw_ink),
    margin = list(t = 110, r = 30, b = 60, l = 70),
    paper_bgcolor = "white", plot_bgcolor = "white",
    updatemenus = list(list(
      type = "buttons", direction = "right", showactive = TRUE,
      x = 1, xanchor = "right", y = 1.12, yanchor = "top",
      bgcolor = "white", bordercolor = "#cfc8dc",
      font = list(color = uw_ink, size = 11),
      buttons = list(
        list(label = "Log scale", method = "relayout",
             args = list(list(xaxis.type = "log", yaxis.type = "log"))),
        list(label = "Regular scale", method = "relayout",
             args = list(list(xaxis.type = "linear", yaxis.type = "linear"))))))
  ) %>%
  config(displaylogo = FALSE)
# layout() sets the title, axes, legend, and margins. type = "log" spaces
# the axes by multiples (10, 100, 1000) so small and huge accounts fit.
# updatemenus adds the two buttons that switch between the log scale and
# the regular scale. config() hides the plotly logo.

visual2
saveWidget(visual2, file.path(getwd(), "figures", "visual2_reach.html"),
           selfcontained = TRUE,
           title = "Untangling The Twitch Complex: reach")
# saveWidget() saves the interactive chart as one HTML file that opens in
# any browser. This is the file the GitHub Pages site will show.

unlink("figures/visual2_reach_files", recursive = TRUE)
# saveWidget() can leave a helper folder behind. unlink() deletes it,
# since everything the chart needs is already inside the HTML file.

# How to use it: hover over a dot to see one account, hover over a line to
# see a band, click a name in the legend to hide or show it, drag to zoom,
# and double click to reset.

# WRITE-UP (Visual 2): describe what the reach chart shows and how to use it.


# 8. Visual 3: static network graph ----------------------------

# The full network has almost 7 million ties, far too many to draw.
# Instead we draw a random 10% of the accounts and the ties among them.

set.seed(411)
keep <- sample(vcount(twitch), size = round(0.10 * vcount(twitch)))
twitch_sample <- induced_subgraph(twitch, keep)
# sample() picks 10% of the node numbers at random. induced_subgraph()
# keeps those accounts and only the ties between two kept accounts.

V(twitch_sample)$connections <- degree(twitch)[V(twitch_sample)$name]
# Saves each account's connections in the FULL network, so node size
# still shows how connected the account really is.

parts <- components(twitch_sample)
twitch_sample <- induced_subgraph(twitch_sample,
                                  which(parts$membership == which.max(parts$csize)))
# Sampling leaves some accounts with no sampled neighbors. components()
# finds the connected pieces, and we keep the largest one so the plot is
# not surrounded by loose dots.

vcount(twitch_sample) # accounts drawn
ecount(twitch_sample) # ties drawn

top_languages <- c("English", "German", "French", "Spanish", "Russian")
V(twitch_sample)$language_group <- ifelse(
  V(twitch_sample)$language_name %in% top_languages,
  V(twitch_sample)$language_name, "Other languages")
# ifelse() keeps the five largest languages and labels the rest "Other
# languages", so the legend stays short.

language_colors <- c("English" = uw_lavender,  "German"  = uw_gold_dark,
                     "French"  = "#32006e",    "Spanish" = "#4f8a8b",
                     "Russian" = "#b0566e",    "Other languages" = "#9aa0a6")
V(twitch_sample)$language_group <- factor(V(twitch_sample)$language_group,
                                          levels = names(language_colors))
# factor() fixes the order of the languages in the legend.

set.seed(411)
sample_layout <- layout_with_drl(twitch_sample, weights = NA)
# layout_with_drl() calculates where each node goes. DrL is built for
# large networks and places tightly tied accounts close together.
# weights = NA tells it to treat every tie the same.

sample_layout <- layout_with_fr(twitch_sample, coords = sample_layout,
                                niter = 20, start.temp = 5,
                                grid = "grid", weights = NA)
# DrL packs each group into a very tight dot. A short run of
# layout_with_fr() (Fruchterman-Reingold) starting from the DrL positions
# spreads the accounts out a little so each group can be seen.
# coords = starting positions, niter = 20 short steps, and
# start.temp = 5 keeps the nodes from moving far.

visual3 <- ggraph(twitch_sample, layout = "manual",
                  x = sample_layout[, 1], y = sample_layout[, 2]) +
  geom_edge_link0(color = uw_purple, alpha = 0.02, width = 0.12) +
  geom_node_point(aes(color = language_group, size = connections), alpha = 0.8) +
  scale_color_manual(values = language_colors, name = "Broadcast language") +
  scale_size_continuous(range = c(0.3, 6), trans = "sqrt",
                        breaks = c(100, 1000, 10000), labels = scales::comma,
                        name = "Mutual connections\n(full network)") +
  guides(color = guide_legend(override.aes = list(size = 4, alpha = 1))) +
  coord_fixed() +
  labs(title    = "Untangling The Twitch Complex: accounts tied by mutual follows",
       subtitle = paste0("A random 10% sample of the network: ",
                         scales::comma(vcount(twitch_sample)), " accounts and ",
                         scales::comma(ecount(twitch_sample)),
                         " mutual follows.\nAccounts that sit close together share many ties."),
       caption  = data_note) +
  theme_twitch()
# layout = "manual" uses the DrL positions calculated above.
# geom_edge_link0() draws very faint ties so the nodes stay visible.
# geom_node_point() colors each account by language and sizes it by its
# connections. scale_color_manual() applies our language colors.
# trans = "sqrt" keeps a few huge accounts from shrinking everyone else.
# guides() makes the legend dots large enough to read.
# coord_fixed() keeps the layout from being stretched.

visual3
ggsave("figures/visual3_network_sample.png", visual3,
       width = 11, height = 9, dpi = 300)

# WRITE-UP (Visual 3): introduce the network to the audience.


# 9. Numbers for the write-up ----------------------------------

cat("\nAccounts (nodes):", scales::comma(vcount(twitch)),
    "\nMutual follows (edges):", scales::comma(ecount(twitch)),
    "\nDensity:", format(round(net_density, 5), scientific = FALSE),
    "\nTransitivity:", round(net_transitivity, 4),
    "\nDegree centralization:", round(net_central, 3),
    "\nMedian connections:", median(features$connections),
    "\nLargest number of connections:", scales::comma(max(features$connections)),
    "\nSpearman, all accounts:", round(reach_all, 3),
    "\nSpearman, affiliates:", rho[["Affiliate"]],
    "\nSpearman, non-affiliates:", rho[["Not affiliate"]],
    "\nLanguage assortativity:", round(lang_assort, 3),
    "\nShare of ties within one language:", scales::percent(within_language, 0.1),
    "\n")
# cat() prints the key results in one place so they are easy to copy
# into the written sections.
