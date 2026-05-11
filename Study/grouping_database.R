library(readxl)
library(dplyr)
library(stringr)
library(tidyverse)


folder_path <- "G:/Protected Ranking - WTA/Protected Ranking - WTA/Data/"

# Combine path and filename
full_path <- paste0(folder_path, "Protected Ranking Entries.xlsx") 
# Import the data
pr_excel <- read_excel(full_path)

data_GS_PRvsPR <- data %>%
  filter(
    year >= 2000, 
    year <= 2024, 
    tourney_level_bucket == "Grand Slams", 
    PRW == 1, 
    PRL == 1
  )

#################################################

load("../Data/datos_combinados.RData")
data <- datos_combinados
# Data from only Grand Slams, from 2000 to 2024 and without unnecessary columns

data_GS <- data %>%
  filter(year >= 2000, year <= 2024, tourney_level_bucket == "Grand Slams") %>%
  dplyr::select(
    -best_of, 
    -Source, 
    -sum_age, 
    -mean_age, 
    -sum_rank, 
    -mean_rank, 
    -winner_age_21, 
    -loser_age_21,
    -dif_age_0, 
    -mean_age_21, 
    -winner_rank_400, 
    -loser_rank_400, 
    -dif_rank_70, 
    -Source_Def, 
    -has_dash, 
    -dif_age_0.2, 
    -dif_rank_45
  )
# Before grouping PR
print(table(data_GS$PR))


# # There are problems with the other categories for some years.
# other_cat <- data_GS %>%
#   filter(
#     winner_entry %in% c("Wild Card", "Lucky Loser") |
#       loser_entry  %in% c("Alternate", "Lucky Loser"))
# 
# 
# 
# PR_summary <- data_GS %>%
#   group_by(year) %>%
#   summarise(count = sum(PR == "Yes"))
# 
# # 2. Create the bar chart
# ggplot(PR_summary, aes(x = year, y = count)) +
#   geom_col(fill = "skyblue", color = "black") +
#   # Force the x-axis to show every 2 years specifically
#   scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) +
#   scale_y_continuous(breaks = seq(0, 100, by = 10), limits = c(0, 100.5))+
#   labs(title = "Number of Matches Played with a Protected Ranking (2000–2024)",
#        subtitle = "Displaying total match count per year where PR = 'Yes'",
#        x = "Year",
#        y = "Number of Matches") +
#   theme_minimal() +
#   theme(plot.title = element_text(face = "bold", size = 14),
#         axis.text.x = element_text(angle = 45, hjust = 1))
#################################################################


# --- STEP 1: PLAYER NAME REPLACEMENTS ---
# Creating a mapping for players who have different names in the databases
name_replacements <- c(
  "Zheng Saisai"        = "Saisai Zheng",
  "Viktoriya Kutuzova"  = "Viktoria Kutuzova",
  "Chan Yung Jan"       = "Yung Jan Chan",
  "Iveta Melzer"        = "Iveta Benesova",
  "Peng Shuai"          = "Shuai Peng",
  "CoCo Vandeweghe"     = "Coco Vandeweghe",
  "CiCi Bellis"         = "Catherine Cartan Bellis",
  "Daria Gavrilova"     = "Daria Saville",
  "Kateryna Kozlova"    = "Kateryna Baindl",
  "Tszvetana Pironkova" = "Tsvetana Pironkova",
  "Evgenia Rodina"      = "Evgeniya Rodina",
  "Margarita Betova"    = "Margarita Gasparyan",
  "Wang Qiang"          = "Qiang Wang",
  "Zhang Shuai"         = "Shuai Zhang"
)

# Targeted update for the specific match involving Yung Jan Chan in 2014 
data_matches <- data_matches %>%
  mutate(
    # Update loser_entry
    loser_entry = ifelse(tourney_id == "2014-W-SL-AUS-01A-2014" & loser_name == "Yung Jan Chan", 
                         "Protected Ranking", loser_entry),
    # Update PRL (Protected Ranking Loser)
    PRL = ifelse(tourney_id == "2014-W-SL-AUS-01A-2014" & loser_name == "Yung Jan Chan", 
                 1, PRL),
    # Update PR (Protected Ranking flag)
    PR = ifelse(tourney_id == "2014-W-SL-AUS-01A-2014" & loser_name == "Yung Jan Chan", 
                "Yes", PR))


# Apply replacements and remove duplicates from the Excel reference
pr_excel_clean <- pr_excel %>%
  mutate(Player = ifelse(Player %in% names(name_replacements), 
                         name_replacements[Player], 
                         Player)) %>%
  distinct(Year, Slam, Player)

# --- STEP 2: PREPARE LOOKUP KEYS ---
# Normalizing names and tournament names for a perfect match
pr_lookup_keys <- pr_excel_clean %>%
  mutate(
    # Use lowercase and normalize French Open to Roland Garros
    Slam_norm = Slam %>% 
      tolower() %>% 
      str_replace("french open", "roland garros"),
    
    # Format name: "Anna Lena" (Capital letters, no dashes)
    Player_formatted = Player %>% 
      str_replace_all("-", " ") %>% 
      str_squish() %>% 
      str_to_title(),
    
    key = paste(Year, Slam_norm, Player_formatted, sep = "_")
  ) %>%
  pull(key)

# --- STEP 3: UPDATE DATABASE & HANDLE PROMOTION LOGIC ---
data_matches <- data_GS %>%
  mutate(
    # Normalize tournament names to catch "Aus Open Qualies" as "Australian Open"
    match_tourney_norm = case_when(
      str_detect(tourney_name_norm, "australian open|aus open qualies") ~ "australian open",
      str_detect(tourney_name_norm, "roland garros|french open")       ~ "roland garros",
      str_detect(tourney_name_norm, "wimbledon")                       ~ "wimbledon",
      str_detect(tourney_name_norm, "us open")                        ~ "us open",
      TRUE ~ tourney_name_norm
    ),
    
    # Clean names in the current database for comparison
    winner_name_clean = winner_name %>% str_replace_all("-", " ") %>% str_squish() %>% str_to_title(),
    loser_name_clean  = loser_name %>% str_replace_all("-", " ") %>% str_squish() %>% str_to_title(),
    
    # Initial PR detection based on the Excel list
    winner_is_pr = paste(year, match_tourney_norm, winner_name_clean, sep = "_") %in% pr_lookup_keys,
    loser_is_pr  = paste(year, match_tourney_norm, loser_name_clean, sep = "_") %in% pr_lookup_keys,
    
    # First update: update flags based on direct matches
    PRW = ifelse(winner_is_pr, 1, PRW),
    PRL = ifelse(loser_is_pr, 1, PRL),
    PR  = ifelse(winner_is_pr | loser_is_pr, "Yes", PR),
    
    winner_entry = ifelse(winner_is_pr, "Protected Ranking", winner_entry),
    loser_entry  = ifelse(loser_is_pr, "Protected Ranking", loser_entry)
  ) %>%
  # --- STEP 4: QUALIFIER TO PR PROMOTION ---
  # If a player was PR in Qualies, ensure they are PR in Main Draw matches too
  group_by(year, tourney_id) %>%
  mutate(
    # Identify all players who have at least one match flagged as PR in this specific tournament
    pr_players_in_event = list(unique(c(winner_name_clean[winner_is_pr], 
                                        loser_name_clean[loser_is_pr])))
  ) %>%
  rowwise() %>%
  mutate(
    # If the player exists in the "PR list" for this tournament, force PR status
    is_winner_promoted = winner_name_clean %in% pr_players_in_event,
    is_loser_promoted  = loser_name_clean %in% pr_players_in_event,
    
    PRW = ifelse(is_winner_promoted, 1, PRW),
    PRL = ifelse(is_loser_promoted, 1, PRL),
    PR  = ifelse(is_winner_promoted | is_loser_promoted, "Yes", PR),
    
    winner_entry = ifelse(is_winner_promoted, "Protected Ranking", winner_entry),
    loser_entry  = ifelse(is_loser_promoted, "Protected Ranking", loser_entry)
  ) %>%
  ungroup() %>%
  # Clean up temporary helper columns
  dplyr::select(-winner_name_clean, -loser_name_clean, -winner_is_pr, -loser_is_pr, 
                -match_tourney_norm, -pr_players_in_event, -is_winner_promoted, -is_loser_promoted)

# Final check: Row count should remain 21,779
print(paste("Final Row Count:", nrow(data_matches)))
# Verification
# How many yes (before + new ones) ?
table(data_matches$PR)

PR_summary2 <- data_matches %>%
  group_by(year) %>%
  summarise(count = sum(PR == "Yes"))

# 2. Create the bar chart
ggplot(PR_summary2, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 100, by = 10), limits = c(0, 100.5))+
  labs(title = "Number of Matches Played with a Protected Ranking (2000–2024)",
       subtitle = "Displaying total match count per year where PR = 'Yes'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))


PR_summary3 <- pr_excel %>%
  group_by(Year) %>% 
  summarise(count= n())


data_PR <- data_matches %>%
  filter(PR == "Yes")

data_PRvsPR <- data_PR %>%
  filter(PRW == 1 & PRL == 1)


##################################################################################
# Counting approx if we have the good number of PR matches
# in the xl file we have 46 duplicated matches, in the main database, 
# in total we have  4 matches with PR vs PR that was in the xl sheet (we have 5 in the main but i think 1 was already in the 91 yes RP)
# after researching missing data, we found 4 missing ligns that does not exist in our main database
# we have to do nb_tot_pr - 50 - 4 + 91.

# 1. We create the calculation logic based on your mapping
pr_summary <- pr_excel %>%
  mutate(
    # Define base matches for each result
    # We include both 1R and R1 formats to be safe
    base_matches = case_when(
      Result == "Q1" ~ 1,
      Result == "Q2" ~ 2,
      Result == "Q3" ~ 3,
      Result %in% c("R1", "1R") ~ 1,
      Result %in% c("R2", "2R") ~ 2,
      Result %in% c("R3", "3R") ~ 3,
      Result %in% c("R4", "4R") ~ 4,
      Result == "QF" ~ 5,
      Result == "SF" ~ 6,
      Result %in% c("F", "W")   ~ 7, # W (Winner) usually counts as 7 matches too
      TRUE ~ 0
    ),
    
    # 2. Add 3 matches if the player came from qualifications (Finished R1 == "qualif")
    # This logic only applies to Main Draw results (R1 to F)
    total_matches = ifelse(
      `Finished R1?` == "qualif" & !Result %in% c("Q1", "Q2", "Q3"),
      base_matches + 3,
      base_matches
    )
  )

# 3. Calculate the total sum
total_matches_sum <- sum(pr_summary$total_matches, na.rm = TRUE)

# Print the result
cat("The total number of matches played by PR players is:", total_matches_sum)

# We found 712 matches, look at our calcul: 712 + 91 - 50 - 4  = 749
# We have 746 obs, 3 are missing but this could be my mistake when i wrote with my hand



 
  
  
# Targeted update for the specific match involving Yung Jan Chan in 2014
data_matches <- data_matches %>%
  mutate(
      # Update loser_entry
    loser_entry = ifelse(tourney_id == "2014-W-SL-AUS-01A-2014" & loser_name == "Yung Jan Chan", 
                           "Protected Ranking", loser_entry),
    # Update PRL (Protected Ranking Loser)
    PRL = ifelse(tourney_id == "2014-W-SL-AUS-01A-2014" & loser_name == "Yung Jan Chan", 
                   1, PRL),
    # Update PR (Protected Ranking flag)
    PR = ifelse(tourney_id == "2014-W-SL-AUS-01A-2014" & loser_name == "Yung Jan Chan", 
                  "Yes", PR))
  


############################################################################
# This is the garbage of the WTA Analysis.Rmd


# ### Fitting the adjusted BT model with rank (first approach) (did not work, same as the ATP study)
# 
# For fitting the adjusted model, we define player A and player B at random by 
# assigning random labels (A/B) to the two players (winner/loser) in each match.
# We defined the dif_rank, the dif_rank log, we tried to remove NA and divide the def_rank by 100 to converge but it did not work.
# 
# ```{r}
# # Allocate random labels and create new variables
# set.seed(12345)
# data1 <- data1 %>% 
#   mutate(who_wins      = sample(c('A','B'),nrow(data1),rep=TRUE)) %>% 
#   mutate(rank_player_A = if_else(who_wins=="A",winner_rank,loser_rank)) %>% 
#   mutate(rank_player_B = if_else(who_wins=="B",winner_rank,loser_rank)) %>% 
#   mutate(dif_rank      = rank_player_B-rank_player_A) %>%  # Higher values --> better for A
#   mutate(dif_rank_log  = log(rank_player_B) - log(rank_player_A)) %>%  # Higher values --> better for A
#   mutate(win_A         = as.numeric(who_wins=='A'))  %>% 
#   mutate(win_B         = as.numeric(who_wins=='B'))  %>% 
#   mutate(entry_A0      = factor(if_else(win_A==1,winner_entry,loser_entry),levels=LEV))  %>%
#   mutate(entry_B0      = factor(if_else(win_B==1,winner_entry,loser_entry),levels=LEV))  %>%
#   mutate(entry_A       = factor(if_else(entry_A0 == "Protected Ranking",'PR','NON-PR'))) %>% 
#   mutate(entry_B       = factor(if_else(entry_B0 == "Protected Ranking",'PR','NON-PR'))) 
# 
# #filtering NA and for convergence datas
# data1_complete <- data1 %>% 
#   filter(complete.cases(dif_rank)) 
# #mutate(dif_rank_sc=dif_rank/100) 
# ```
# 
# 
# ```{r}
# adj_bt_model <- BTm(
#   outcome = cbind(win_A, win_B),
#   player1 = entry_A0,
#   player2 = entry_B0,
#   ~ dif_rank,
#   data = data1_complete
# )
# 
# summary(adj_bt_model)
# ```
# Several attempts were made to fit the model while adjusting for ranking differences. 
# However, convergence problems arose in all scenarios. We tried:
#   
#   - Removing missing values
# - Dividing the rank difference by 100 to avoid large values
# - Adjusting using the difference of logarithms instead of the raw ranking difference
# 
# None of these solutions proved successful. But a logistic regression may resolve the convergence problem.


####

#Trying to find if LL in the PR players from the tournament


LL_PR_candidates <- data_GS %>%
  filter(
    round == "Q3", 
    loser_entry == "Protected Ranking"
  )





q3_pr_losers <- data_GS %>%
  filter(round == "Q3", loser_entry == "Protected Ranking") %>%
  dplyr::select(year, tourney_name_norm, loser_name) %>%
  distinct()



matches_won_as_ll <- data_GS %>%
  filter(round_level == "Preliminary Round") %>%
  inner_join(q3_pr_losers, by = c("year", "tourney_name_norm", "winner_name" = "loser_name"))

# 2. Identify matches in the Preliminary Round where the Q3 loser was the LOSER
matches_lost_as_ll <- data_GS %>%
  filter(round_level == "Preliminary Round") %>%
  inner_join(q3_pr_losers, by = c("year", "tourney_name_norm", "loser_name"))

# 3. Combine them into one final list of Main Draw appearances
ll_main_draw_list <- bind_rows(matches_won_as_ll, matches_lost_as_ll) %>%
  distinct()


# View the final list
print(ll_main_draw_list)


###################################################################
# Graph analysis for the Paper

# Graph 1 for Appendix, full database

data_before <- data %>%
  filter(year >= 2000, year <= 2024)

PR_summary_before <- data_before %>%
  group_by(year) %>%
  summarise(count = sum(PR == "Yes"))

# 2. Create the bar chart
ggplot(PR_summary_before, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 100, by = 10), limits = c(0, 100.5))+
  labs(title = "Number of Matches Played with a Protected Ranking (2000–2024)",
       subtitle = "Displaying total match count per year where PR = 'Yes'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))


# Graph 2 for Appendix, PR with GS, originally

data_GS_before <- data %>%
  filter(year >= 2000, year <= 2024, tourney_level_bucket == "Grand Slams")

PR_summary_before2 <- data_GS_before %>%
  group_by(year) %>%
  summarise(count = sum(PR == "Yes"))

# 2. Create the bar chart
ggplot(PR_summary_before2, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 100, by = 10), limits = c(0, 40.5))+
  labs(title = "Number of Matches Played with a Protected Ranking \nin Grand Slam tournaments (2000–2024)",
       subtitle = "Displaying total match count per year where PR = 'Yes'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))

data_PR_before <- data_GS_before %>% 
  filter(PR == "Yes")
# only 91 PR match out of 21779 matches


data_PR_before_before <- data %>% 
  filter(PR == "Yes")
# only 443 PR match out of 110675 matches


# Graph 3 of Appendix, the reconstitued database:

PR_summary <- data_GS %>%
  group_by(year) %>%
  summarise(count = sum(PR == "Yes"))

# 2. Create the bar chart
ggplot(PR_summary, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 100, by = 10), limits = c(0, 100.5))+
  labs(title = "Number of Matches Played with a Protected Ranking player in Grand \nSlam tournaments with the reconstruction of the database (2000–2024)",
       subtitle = "Displaying total match count per year where PR = 'Yes'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))

data_PR <- data_GS %>% 
  filter(PR == "Yes")
# 746 PR match out of 21779 matches


# Graph 4 of Appendix, missing data for Q players:


Q_summary <- data_GS %>%
  group_by(year) %>%
  summarise(count = sum(winner_entry == "Qualifier" | loser_entry == "Qualifier", na.rm = TRUE))

# 2. Create the bar chart
ggplot(Q_summary, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 130, by = 10), limits = c(0, 130.5))+
  labs(title = "Number of Matches Played with a Qualifier player \nin Grand Slam tournament (2000–2024)",
       subtitle = "Displaying total match count per year where winner entry or/and loser entry = 'Qualifier'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))



# Graph 5 of Appendix, missing data for Q players:

WC_summary <- data_GS %>%
  group_by(year) %>%
  summarise(count = sum(winner_entry == "Wild Card" | loser_entry == "Wild Card", na.rm = TRUE))

# 2. Create the bar chart
ggplot(WC_summary, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 130, by = 10), limits = c(0, 130.5))+
  labs(title = "Number of Matches Played with a Wild Card player \nin Grand Slam tournament (2000–2024)",
       subtitle = "Displaying total match count per year where winner entry or/and loser entry = 'Wild Card'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))


# Graph 6 of Appendix, missing data for LL players:

LL_summary <- data_GS %>%
  group_by(year) %>%
  summarise(count = sum(winner_entry == "Lucky Loser" | loser_entry == "Lucky Loser", na.rm = TRUE))

# 2. Create the bar chart
ggplot(LL_summary, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 30, by = 10), limits = c(0, 30.5))+
  labs(title = "Number of Matches Played with a Lucky Loser player \nin Grand Slam tournament (2000–2024)",
       subtitle = "Displaying total match count per year where winner entry or/and loser entry = 'Lucky Loser'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))


# Graph 7 of Appendix, missing data for Alternate players:

A_summary <- data_GS %>%
  group_by(year) %>%
  summarise(count = sum(winner_entry == "Alternate" | loser_entry == "Alternate", na.rm = TRUE))

# 2. Create the bar chart
ggplot(A_summary, aes(x = year, y = count)) +
  geom_col(fill = "skyblue", color = "black") + 
  # Force the x-axis to show every 2 years specifically
  scale_x_continuous(breaks = seq(2000, 2024, by = 2), limits = c(1999.5, 2024.5)) + 
  scale_y_continuous(breaks = seq(0, 15, by = 5), limits = c(0, 15.5))+
  labs(title = "Number of Matches Played with a Alternate player \nin Grand Slam tournament (2000–2024)",
       subtitle = "Displaying total match count per year where winner entry or/and loser entry = 'Alternate'",
       x = "Year",
       y = "Number of Matches") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1))



# To see missing data: 



library(dplyr)
library(tidyr)

# 1. Define your target columns
target_cols <- c("winner_hand", "winner_age", "winner_rank", 
                 "loser_hand", "loser_age", "loser_rank", 
                 "score")

# 2. Generate the summary table
missing_summary <- data_GS %>%
  summarise(
    # Count NAs for every column
    across(all_of(target_cols), ~sum(is.na(.)), .names = "NA_{.col}"),
    
    # Count "U" (Unknown) specifically for hand columns
    winner_hand_U = sum(winner_hand == "U", na.rm = TRUE),
    loser_hand_U  = sum(loser_hand == "U", na.rm = TRUE)
  ) %>%
  # Make it pretty and vertical
  pivot_longer(everything(), names_to = "Data_Issue", values_to = "Total_Count")

# 3. Print the results
print(missing_summary)




