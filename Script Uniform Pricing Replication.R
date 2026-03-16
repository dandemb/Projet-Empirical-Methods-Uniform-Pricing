rm(list = ls())

# =====================================================
# 1. LIBRARIES
# =====================================================

library(data.table)
library(haven)
library(ggplot2)
library(fixest)

# =====================================================
# 2. PATHS
# =====================================================

base_path <- "C:/Users/marwa/OneDrive/Documents/M2 Data Analyst/S4 - Marwane/Empirical Methods/Article/Base de données"
output_path <- "C:/Users/marwa/OneDrive/Documents/M2 Data Analyst/S4 - Marwane/Empirical Methods/Article/Sorties"

dir.create(output_path, showWarnings = FALSE, recursive = TRUE)

# =====================================================
# 3. IMPORT DATA
# =====================================================

df <- rbindlist(list(
  fread(file.path(output_path,"jointure_wana_upcana.csv"))[,market:="ANA"],
  fread(file.path(output_path,"jointure_wbat_upcbat.csv"))[,market:="BAT"],
  fread(file.path(output_path,"jointure_wber_upcber.csv"))[,market:="BER"]
), use.names = TRUE)

# =====================================================
# 4. CLEAN DATA
# =====================================================

df <- df[PRICE > 0 & MOVE >= 0]

df[, STORE := as.character(STORE)]
df[, UPC := as.character(UPC)]
df[, WEEK := as.integer(WEEK)]

df[, log_price := log(PRICE)]
df[, log_quantity := log(MOVE + 1)]

# =====================================================
# 5. DESCRIPTIVE STATISTICS
# =====================================================

cat("=================================\n")
cat("DESCRIPTIVE STATISTICS\n")
cat("=================================\n")

cat("Observations :",nrow(df),"\n")
cat("Stores :",uniqueN(df$STORE),"\n")
cat("Products :",uniqueN(df$UPC),"\n")
cat("Weeks :",uniqueN(df$WEEK),"\n\n")

desc <- df[,.(
  
  mean_price = mean(PRICE,na.rm=TRUE),
  sd_price = sd(PRICE,na.rm=TRUE),
  median_price = median(PRICE,na.rm=TRUE),
  
  mean_quantity = mean(MOVE,na.rm=TRUE),
  sd_quantity = sd(MOVE,na.rm=TRUE)
  
)]

print(desc)

# =====================================================
# 6. GRAPH 1 — PRICE DISTRIBUTION
# =====================================================

g_price <- ggplot(df,aes(x=PRICE))+
  
  geom_histogram(
    aes(y=after_stat(density)),
    bins=60,
    fill="steelblue",
    color="white"
  )+
  
  labs(
    title="Distribution des prix",
    x="Prix",
    y="Probabilité"
  )+
  
  theme_minimal()

ggsave(
  filename=file.path(output_path,"price_distribution.png"),
  plot=g_price,
  width=7,
  height=4.5,
  dpi=300
)

# =====================================================
# 7. GRAPH 2 — PRICE DISPERSION ACROSS STORES
# =====================================================

price_store <- df[,.(mean_price=mean(PRICE)),by=STORE]

g_disp <- ggplot(price_store,aes(x=mean_price))+
  
  geom_histogram(
    aes(y=after_stat(density)),
    bins=40,
    fill="darkorange",
    color="white"
  )+
  
  labs(
    title="Dispersion des prix entre magasins",
    x="Prix moyen du magasin",
    y="Probabilité"
  )+
  
  theme_minimal()

ggsave(
  filename=file.path(output_path,"price_dispersion_store.png"),
  plot=g_disp,
  width=7,
  height=4.5,
  dpi=300
)

# =====================================================
# 8. GRAPH 3 — PRICE SYNCHRONIZATION
# =====================================================

top_upc <- df[, .N, by = UPC][order(-N)][1, UPC]

stores_sample <- sample(df[UPC==top_upc, unique(STORE)],5)

df_sync <- df[UPC==top_upc & STORE %in% stores_sample]

g_sync <- ggplot(df_sync,
                 aes(x=WEEK,y=PRICE,color=STORE))+
  
  geom_line(linewidth=1)+
  
  labs(
    title=paste("Synchronisation des prix (UPC",top_upc,")"),
    x="Semaine",
    y="Prix"
  )+
  
  theme_minimal()

ggsave(
  filename=file.path(output_path,"price_synchronization.png"),
  plot=g_sync,
  width=7,
  height=4.5,
  dpi=300
)

# =====================================================
# 9. GRAPH 4 — DEMAND RELATION (LOG-LOG)
# =====================================================

set.seed(1)

df_plot <- df[sample(.N,min(.N,40000))]

g_demand <- ggplot(df_plot,
                   aes(x=log_price,y=log_quantity))+
  
  geom_point(alpha=0.12,color="darkgreen")+
  
  geom_smooth(
    method="lm",
    color="red",
    se=FALSE
  )+
  
  labs(
    title="Relation log(prix) – log(quantité)",
    x="log(prix)",
    y="log(quantité)"
  )+
  
  theme_minimal()

ggsave(
  filename=file.path(output_path,"demand_loglog.png"),
  plot=g_demand,
  width=7,
  height=4.5,
  dpi=300
)

# =====================================================
# 10. DEMAND ESTIMATION
# =====================================================

model_ols <- feols(
  
  log_quantity ~ log_price,
  
  data=df
  
)

model_fe <- feols(
  
  log_quantity ~ log_price
  | STORE + UPC + WEEK,
  
  data=df
  
)

cat("\n=================================\n")
cat("ELASTICITE PRIX\n")
cat("=================================\n")

print(summary(model_ols))
print(summary(model_fe))

# =====================================================
# 11. GRAPH 5 — ELASTICITY VISUALIZATION
# =====================================================

elasticity <- coef(model_fe)["log_price"]

g_elasticity <- ggplot(df_plot,
                       aes(x=log_price,y=log_quantity))+
  
  geom_point(alpha=0.08)+
  
  geom_abline(
    slope=elasticity,
    intercept=mean(df_plot$log_quantity)-elasticity*mean(df_plot$log_price),
    color="red",
    linewidth=1.3
  )+
  
  labs(
    title=paste("Elasticité prix estimée =",round(elasticity,2)),
    x="log(prix)",
    y="log(quantité)"
  )+
  
  theme_minimal()

ggsave(
  filename=file.path(output_path,"elasticity_visualization.png"),
  plot=g_elasticity,
  width=7,
  height=4.5,
  dpi=300
)

# =====================================================
# END
# =====================================================

cat("\nScript terminé avec succès\n")
