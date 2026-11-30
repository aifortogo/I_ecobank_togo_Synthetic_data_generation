# ==============================================================================
# SCRIPT BANCAIRE COMPLET : ECOBANK TOGO
# Intégration des Canaux de Transaction (Ecobank Mobile, T-Money, Moov, Guichet)
# ==============================================================================
rm(list = ls())
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)
library(lubridate)
library(scales)

set.seed(228) # Code pays du Togo 🇹🇬

# Configuration des volumes de données
n_branches     <- 50
n_customers    <- 5000
n_transactions <- 15000

# ==============================================================================
# 1. SIMULATION DES STRUCTURES GÉOGRAPHIQUES ET DÉMOGRAPHIQUES
# ==============================================================================
togo_regions <- c("Maritime", "Plateaux", "Centrale", "Kara", "Savanes")
togo_cities_mapping <- list(
  "Maritime" = list(urban = c("Lomé", "Tsévié"), rural = c("Aného", "Tabligbo", "Kévé")),
  "Plateaux" = list(urban = c("Kpalimé", "Atakpamé"), rural = c("Badou", "Notse", "Elavagnon")),
  "Centrale" = list(urban = c("Sokodé"), rural = c("Blitta", "Tchamba", "Sotouboua")),
  "Kara"     = list(urban = c("Kara"), rural = c("Bafilo", "Niamtougou", "Pagouda")),
  "Savanes"  = list(urban = c("Dapaong"), rural = c("Mango", "Mandouri", "Tandjouaré"))
)

raw_ages <- round(rgamma(n_customers * 2, shape = 2.2, rate = 0.1))
togo_bank_ages <- raw_ages[raw_ages >= 15 & raw_ages <= 85][1:n_customers]

# DATASET 1: Agences Ecobank Togo
synthetic_branches <- tibble(
  Branch_ID = 1000:(1000 + n_branches - 1),
  Region    = sample(togo_regions, size = n_branches, replace = TRUE, prob = c(0.45, 0.20, 0.12, 0.13, 0.10)),
  Environment = sample(c("Urban", "Rural"), size = n_branches, replace = TRUE, prob = c(0.45, 0.55))
) %>%
  rowwise() %>%
  mutate(
    City = if(Environment == "Urban") sample(togo_cities_mapping[[Region]]$urban, 1) else sample(togo_cities_mapping[[Region]]$rural, 1),
    Firm_Revenue = if(Environment == "Urban") round(rnorm(1, mean = 85000000, sd = 12000000)) else round(rnorm(1, mean = 35000000, sd = 6000000)),
    Expenses     = round(Firm_Revenue * runif(1, 0.65, 0.88)),
    Profit_Margin = round(((Firm_Revenue - Expenses) / Firm_Revenue) * 100, 2)
  ) %>% ungroup()

# DATASET 2: Clients avec Numéros de Compte Officiels (RIB Togo)
synthetic_customers <- tibble(
  Customer_ID   = 200000:(200000 + n_customers - 1),
  Age           = togo_bank_ages,
  Gender        = sample(c("F", "M"), size = n_customers, replace = TRUE, prob = c(0.51, 0.49)),
  Customer_Type = sample(c("Individual", "Business", "Employee"), size = n_customers, replace = TRUE, prob = c(0.60, 0.25, 0.15)),
  Bank_Name     = "ECOBANK",
  # SOLUTION : On échantillonne pour CHAQUE client (n_customers) et non par agence
  Branch_ID     = sample(synthetic_branches$Branch_ID, size = n_customers, replace = TRUE),
  Creation_Year = sample(c(2024, 2025, 2026), size = n_customers, replace = TRUE, prob = c(1.0, 1.023, 1.023^2))
) %>%
  left_join(synthetic_branches %>% select(Branch_ID, City, Region, Environment), by = "Branch_ID") %>%
  mutate(
    # SOLUTION : Utilisation de size = n() pour que le sample génère un vecteur compatible avec if_else
    Customer_Type = if_else(
      Gender == "F" & Customer_Type == "Business", 
      sample(c("Business", "Individual"), size = n(), replace = TRUE, prob = c(0.8, 0.2)), 
      Customer_Type
    ),
    Ecobank_RIB_Account = paste0(
      "TG054", 
      sprintf("%05d", as.numeric(Branch_ID)), 
      sprintf("%011d", as.numeric(Customer_ID)), 
      sprintf("%02d", as.numeric(Customer_ID) %% 97)
    )
  )

# DATASET 3: Portefeuille de Micro-Crédits
synthetic_credits <- synthetic_customers %>%
  filter(!is.na(Age)) %>%
  mutate(Credit_Prob = case_when(
    Customer_Type == "Business" ~ 0.45,
    Gender == "F" & Environment == "Urban" ~ 0.35, 
    Environment == "Rural" & Age > 25 ~ 0.20,      
    TRUE ~ 0.08
  )) %>%
  rowwise() %>%
  filter(runif(1) < Credit_Prob) %>%
  mutate(
    Credit_ID = 400000 + row_number(),
    Sector    = case_when(
      Customer_Type == "Business" ~ sample(c("Commerce", "Services", "Logistique"), 1),
      Environment == "Rural" ~ "Agriculture/Élevage",
      TRUE ~ sample(c("Artisanat", "Petit Commerce", "Consommation"), 1)
    ),
    Credit_Amount = case_when(
      Sector == "Commerce" ~ round(runif(1, 5000000, 15000000)),
      Sector == "Agriculture/Élevage" ~ round(runif(1, 300000, 2000000)),
      TRUE ~ round(runif(1, 500000, 3500000))
    ),
    Interest_Rate = if_else(Sector == "Agriculture/Élevage", runif(1, 6.5, 9.5), runif(1, 10.0, 14.5)) %>% round(2),
    Credit_Status = sample(c("Actif", "Remboursé", "Défaut"), 1, prob = c(0.82, 0.13, 0.05))
  ) %>%
  ungroup() %>%
  select(Credit_ID, Customer_ID, Ecobank_RIB_Account, Sector, Credit_Amount, Interest_Rate, Credit_Status)


# ==============================================================================
# DATASET 4: TRANSACTIONS & MODULE DE FRAUDES & CANAUX DE DISTRIBUTION
# ==============================================================================
print("Simulation des transactions avec segmentation par canal...")

# Canaux disponibles
transaction_channels <- c("Ecobank Mobile", "Mobile Money (T-Money/Moov)", "Branch", "ATM")

synthetic_transactions <- tibble(
  Transaction_ID     = 300000:(300000 + n_transactions - 1),
  Customer_ID        = sample(synthetic_customers$Customer_ID, size = n_transactions, replace = TRUE)
) %>%
  left_join(synthetic_customers %>% select(Customer_ID, Creation_Year, Age, Gender, Customer_Type, Environment, Ecobank_RIB_Account), by = "Customer_ID") %>%
  rowwise() %>%
  mutate(
    Account_Type = case_when(Customer_Type == "Business" ~ "Business", !is.na(Age) & Age < 25 ~ "Savings", TRUE ~ sample(c("Savings", "Current"), 1, prob = c(0.75, 0.25))),
    
    # Heure de transaction de base
    Transaction_Hour = sample(0:23, 1, prob = c(rep(0.01, 6), rep(0.08, 12), rep(0.03, 6))), 
    Transaction_Date = sample(seq.Date(as.Date(paste0(Creation_Year, "-01-01")), as.Date("2026-12-31"), by="day"), 1),
    
    # RÈGLE MÉTIER CANAL : Attribution probabiliste du canal selon le profil du client et son milieu
    Channel = case_when(
      Customer_Type == "Business" ~ sample(transaction_channels, 1, prob = c(0.15, 0.05, 0.75, 0.05)), # Entreprises -> Guichet
      !is.na(Age) & Age < 25 ~ sample(transaction_channels, 1, prob = c(0.40, 0.45, 0.05, 0.10)),     # Jeunes -> Digital / Mobile Money
      !is.na(Environment) & Environment == "Rural" ~ sample(transaction_channels, 1, prob = c(0.05, 0.80, 0.10, 0.05)), # Ruraux -> Mobile Money (Partenaires)
      TRUE ~ sample(transaction_channels, 1, prob = c(0.35, 0.25, 0.15, 0.25))                        # Urbains standards
    ),
    
    # Ajustement des multiplicateurs financiers de base
    Milieu_Multiplier = if(!is.na(Environment) & Environment == "Urban") 1.4 else 0.7,
    Age_Multiplier    = if(is.na(Age)) 1.0 else if(Age < 25) 0.5 else if(Age < 55) 1.6 else 0.8,
    Type_Multiplier   = if(Customer_Type == "Business") 2.5 else 1.0,
    
    # RÈGLE FINANCIÈRE PAR CANAL : Les montants s'adaptent logiquement au canal choisi
    Channel_Multiplier = case_when(
      Channel == "Mobile Money (T-Money/Moov)" ~ runif(1, 0.1, 0.4), # Petits montants/micro-paiement
      Channel == "Branch" ~ runif(1, 1.8, 3.5),                      # Gros montants en agence
      Channel == "ATM" ~ runif(1, 0.6, 1.1),                         # Retraits plafonnés
      TRUE ~ 1.0                                                     # Application mobile standard
    ),
    
    Final_Multiplier  = Milieu_Multiplier * Age_Multiplier * Type_Multiplier * Channel_Multiplier,
    
    Total_Balance      = round(exp(rnorm(1, mean = 11.8, sd = 0.9)) * Final_Multiplier),
    Transaction_Amount = round(pmin(exp(rnorm(1, mean = 8.8, sd = 0.8)) * Final_Multiplier, Total_Balance * 0.45)),
    
    Investment_Amount  = if(Account_Type == "Business") round(Total_Balance * runif(1, 0.15, 0.4)) else if(Account_Type == "Savings") round(Total_Balance * runif(1, 0.05, 0.2)) else 0,
    Investment_Type    = case_when(Investment_Amount == 0 ~ NA_character_, Account_Type == "Business" ~ "Fixed Deposit", TRUE ~ sample(c("Fixed Deposit", "Recurring Deposit", "Mutual Fund"), 1, prob = c(0.4, 0.4, 0.2))),
    
    Is_Fraud = 0
  ) %>% 
  ungroup()

# INJECTION DE LA FRAUDE (1.5% des transactions) avec corrélation sur le canal
print("Injection des patterns de fraude corrélés aux canaux digitaux...")
n_frauds <- round(n_transactions * 0.015)
fraud_indices <- sample(1:n_transactions, n_frauds)

synthetic_transactions[fraud_indices, ] <- synthetic_transactions[fraud_indices, ] %>%
  mutate(
    Is_Fraud = 1,
    # La fraude cible majoritairement les canaux digitaux à distance (Ecobank Mobile et Mobile Money détourné)
    Channel = sample(c("Ecobank Mobile", "Mobile Money (T-Money/Moov)"), n(), replace = TRUE, prob = c(0.65, 0.35)),
    Transaction_Hour = sample(1:4, n(), replace = TRUE), # Heures suspectes (nuit)
    Transaction_Amount = round(Total_Balance * runif(n(), 0.85, 0.98)) # Virement/retrait massif de sécurité
  )

# Assemblage final du Timestamp
synthetic_transactions <- synthetic_transactions %>%
  mutate(Transaction_Timestamp = as.POSIXct(paste(Transaction_Date, sprintf("%02d:00:00", Transaction_Hour)), format="%Y-%m-%d %H:%M:%S"))

# ==============================================================================
# EXPORTATION DES BASES DE DONNÉES EN CSV
# ==============================================================================
print("Sauvegarde des fichiers de production...")
write.csv(synthetic_branches, "Ecobank_Togo_Branches.csv", row.names = FALSE)
write.csv(synthetic_customers %>% select(-Creation_Year, -Environment, -Region, -City), "Ecobank_Togo_Customers.csv", row.names = FALSE)
write.csv(synthetic_credits, "Ecobank_Togo_Microcredits.csv", row.names = FALSE)

# Structuration finale de la table transactionnelle incluant le canal de transaction
final_transactions <- synthetic_transactions %>%select(Transaction_ID, Customer_ID, Ecobank_RIB_Account, Account_Type, Channel, Total_Balance, Transaction_Amount, Investment_Amount, Investment_Type, Transaction_Timestamp, Is_Fraud)
write.csv(final_transactions, "Ecobank_Togo_Transactions.csv", row.names = FALSE)
#==============================================================================
#  5. TABLEAU DE BORD KPI ET ANALYSE DE LA DISTRIBUTION PAR CANAL
#==============================================================================
cat("\n=======================================================================\n")
cat("          TABLEAU DE BORD KPI : CANAUX DE DISTRIBUTION & FRAUDES        ")
cat("\n=======================================================================\n")

#==============================================================================
#KPI 1 : Analyse d'utilisation et paniers moyens par canal

channel_report <- final_transactions %>%
  group_by(Channel) %>%
  summarise(Nombre_Transactions = n(),Part_de_Marche = round((n() / nrow(final_transactions)) * 100, 1),Panier_Moyen_FCFA = round(mean(Transaction_Amount)),Taux_Fraude_Canal = round((sum(Is_Fraud == 1) / n()) * 100, 2)) %>%
  arrange(desc(Nombre_Transactions))
print(as.data.frame(channel_report))
#==============================================================================
#KPI 2 : Taux de défaut global sur les micro-crédits
total_credit_default <- synthetic_credits %>%
  summarise(Volume_Octroye = sum(Credit_Amount), Defaut_Moyen = mean(Credit_Amount[Credit_Status == "Défaut"]), Part_Defaut = round((sum(Credit_Status == "Défaut") / n()) * 100, 2))
cat("\n--- PORTFEUILLE CRÉDIT & RISQUES ---\n")
cat(paste0("• Volume d'injection de liquidités via Micro-crédit : ", format(total_credit_default$Volume_Octroye, big.mark = " "), " F CFA\n"))
cat(paste0("• Risque de défaut constaté sur le portefeuille      : ", total_credit_default$Part_Defaut, " %\n"))
cat("=======================================================================\n")



### 📈 Qu'est-ce que cette architecture apporte à vos analyses ?

#1. **Analyse de la transformation digitale :** Le tableau de bord (`channel_report`) vous permet de constater la pénétration du numérique. On observe par exemple que le canal **Mobile Money** détient une part de marché volumique immense (liée à la population rurale et jeune), mais avec un panier moyen très faible, fidèle à l'usage du transfert d'argent mobile au Togo.
#2. **Vulnérabilité Cyber/Sécurité :** L'injection de la fraude a été ciblée sur les canaux distants (`Ecobank Mobile` et `Mobile Money`). Le tableau de bord met en évidence que le taux de fraude y est mécaniquement plus élevé, offrant un terrain d'expérimentation parfait pour concevoir des règles d'alerte basées sur le canal d'accès au système d'information.
#3. **Segmentation Financière Précise :** Le croisement des multiplicateurs (`Channel_Multiplier`) évite qu'une transaction effectuée par un partenaire de transfert d'argent de rue génère des flux de plusieurs dizaines de millions, une opération qui reste l'exclusivité du canal physique en agence (`Branch`).

#Les quatre fichiers CSV indispensables à votre environnement de simulation pour **Ecobank Togo** sont maintenant entièrement paramétrés et générés. Souhaitez-vous que l'on passe à une étape d'implémentation de modèles prédictifs sur ces données ou y a-t-il d'autres variables opérationnelles à ajuster ?