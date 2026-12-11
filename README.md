# Untangling The Twitch Complex

Final project for B DATA 411, Network Analysis and Visualization (Professor Ferrare).

**Authors:** Nikolai Decneut and Simon Mehari

**Web page:** https://nikolaidecneut.github.io/Network-analysis-and-visualization-project/

**Google Drive files:** https://drive.google.com/drive/folders/1dW7O5FcvVjKvgkOv2gc9_U8P0X3lXB6w?usp=sharing

(Commentor only)

## What is in this repository

| File or folder | What it is |
| --- | --- |
| `index.html` | The project web page (shown by GitHub Pages). |
| `Untangling-The-Twitch-Complex.R` | The full R script: setup, network measures, and all three visuals. |
| `Simon-visual-rebuilt.R` | A stand-alone script that draws only the language super-node chart. |
| `figures/` | The charts the scripts save (two images and one interactive HTML chart). |
| `assets/` | The style sheet and smaller copies of the images used by the web page. |
| `large_twitch_edges.csv` | The edge list: 6,797,557 mutual follows. |
| `large_twitch_features.csv` | The node table: 168,114 Twitch accounts. |
| `DATA-README.txt` | The original description that came with the dataset. |

## How to run the script

1. Download this repository so the two CSV files sit in the same folder as the R script.
2. Open `Untangling-The-Twitch-Complex.R` in RStudio and set the working directory to that folder.
3. Run the script. It installs any missing packages, then saves the three visuals into `figures/`.

## Data

Twitch Gamers Social Network, collected by Benedek Rozemberczki and Rik Sarkar in Spring 2018, from the Stanford Network Analysis Project (SNAP): https://snap.stanford.edu/data/twitch_gamers.html
