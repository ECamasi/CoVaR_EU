




tickers <- c("SAN.MC", "UCG.MI", "BNP.PA","BBVA.MC", "ISP.MI","DBK.DE","GLE.PA","CBK.DE")
getSymbols(tickers, src = "yahoo", from = "2014-01-01", to =  "2023-12-31")

SX7E<- read_csv("C:/Users/ecama/Desktop/Systemic Risk and Monte Carlo Sim/R env/SX7E 2014_2023.csv")
SX7E$Date <- as.Date(SX7E$Date, format = "%m/%d/%Y")
SX7E <- xts(SX7E$Price , order.by = as.Date(SX7E$Date))
colnames(SX7E)<- "Close"

VSTOXX <- read_csv("C:/Users/ecama/Desktop/Systemic Risk and Monte Carlo Sim/R env/VSTOXX.csv")
VSTOXX$Data <- as.Date(VSTOXX$Data, format = "%d.%m.%Y")
VSTOXX <- xts(VSTOXX$Ultimo , order.by = as.Date(VSTOXX$Data))
colnames(VSTOXX)<- "Close"

data_adj<-merge(SAN.MC$SAN.MC.Adjusted, UCG.MI$UCG.MI.Adjusted, BNP.PA$BNP.PA.Adjusted, BBVA.MC$BBVA.MC.Adjusted, ISP.MI$ISP.MI.Adjusted, DBK.DE$DBK.DE.Adjusted, GLE.PA$GLE.PA.Adjusted, CBK.DE$CBK.DE.Adjusted)


head(data_adj)
head(SX7E)
head(VSTOXX)

Ri <- na.omit(diff(log(data_adj)))
head(Ri)

Rs <- na.omit(diff(log(SX7E)))
head(Rs)

data_full <- merge(Ri, Rs,VSTOXX)
data_full <- na.omit(data_full)

colnames(data_full) <- c("Santander","Unicredit","BNP","BBVA","ISP","Deutsche Bank","Soc. Generale","Commerzbank","RSys","VSTOXX")



rq_Santander <- rq(data_full$RSys ~ data_full$Santander+data_full$VSTOXX, tau = 0.05)
VaR_Santander <- quantile(data_full$Santander, probs = 0.05)
summary(rq_Santander)


plot(density(data_full$Santander, na.rm = TRUE), main = "Densità rendimenti Santander",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_Santander, col = "red", lwd = 2, lty = 2)
text(VaR_Santander, 0, labels = paste0("VaR 5% = ", round(VaR_Santander, 4)),
     col = "red", pos = 4)

rq_Unicredit <- rq(data_full$RSys ~ data_full$Unicredit+data_full$VSTOXX, tau = 0.05)
VaR_Unicredit <- quantile(data_full$Unicredit, probs = 0.05)
summary(rq_Unicredit)




plot(density(data_full$Unicredit, na.rm = TRUE), main = "Densità rendimenti Unicredit",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_Unicredit, col = "red", lwd = 2, lty = 2)
text(VaR_Unicredit, 0, labels = paste0("VaR 5% = ", round(VaR_Unicredit, 4)),
     col = "red", pos = 4)


rq_BNP <- rq(data_full$RSys ~ data_full$BNP+data_full$VSTOXX, tau = 0.05)
VaR_BNP <- quantile(data_full$BNP, probs = 0.05)
summary(rq_BNP)




plot(density(data_full$BNP, na.rm = TRUE), main = "Densità rendimenti BNP",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_BNP, col = "red", lwd = 2, lty = 2)
text(VaR_BNP, 0, labels = paste0("VaR 5% = ", round(VaR_BNP, 4)),
     col = "red", pos = 4)



rq_BBVA <- rq(data_full$RSys ~ data_full$BBVA+data_full$VSTOXX, tau = 0.05)
VaR_BBVA<- quantile(data_full$BBVA, probs = 0.05)
summary(rq_BBVA)




plot(density(data_full$BBVA, na.rm = TRUE), main = "Densità rendimenti BBVA",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_BBVA, col = "red", lwd = 2, lty = 2)
text(VaR_BBVA, 0, labels = paste0("VaR 5% = ", round(VaR_BBVA, 4)),
     col = "red", pos = 4)



rq_BBVA <- rq(data_full$RSys ~ data_full$BBVA+data_full$VSTOXX, tau = 0.05)
VaR_BBVA<- quantile(data_full$BBVA, probs = 0.05)
summary(rq_BBVA)




plot(density(data_full$BBVA, na.rm = TRUE), main = "Densità rendimenti BBVA",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_BBVA, col = "red", lwd = 2, lty = 2)
text(VaR_BBVA, 0, labels = paste0("VaR 5% = ", round(VaR_BBVA, 4)),
     col = "red", pos = 4)


rq_DB <- rq(data_full$RSys ~ data_full$`Deutsche Bank`+data_full$VSTOXX, tau = 0.05)
VaR_DB <- quantile(data_full$`Deutsche Bank`, probs = 0.05)
summary(rq_DB)




plot(density(data_full$`Deutsche Bank`, na.rm = TRUE), main = "Densità rendimenti Deutsche Bank",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_DB, col = "red", lwd = 2, lty = 2)
text(VaR_DB, 0, labels = paste0("VaR 5% = ", round(VaR_DB, 4)),
     col = "red", pos = 4)


rq_SocGen <- rq(data_full$RSys ~ data_full$`Soc. Generale`+data_full$VSTOXX, tau = 0.05)
VaR_SocGen <- quantile(data_full$`Soc. Generale`, probs = 0.05)
summary(rq_SocGen)




plot(density(data_full$`Soc. Generale`, na.rm = TRUE), main = "Densità rendimenti Soc. Generale",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_SocGen, col = "red", lwd = 2, lty = 2)
text(VaR_SocGen, 0, labels = paste0("VaR 5% = ", round(VaR_SocGen, 4)),
     col = "red", pos = 4)


rq_Commerzbank <- rq(data_full$RSys ~ data_full$Commerzbank+data_full$VSTOXX, tau = 0.05)
VaR_Commerzbank <- quantile(data_full$Commerzbank, probs = 0.05)
summary(rq_Commerzbank)




plot(density(data_full$Commerzbank, na.rm = TRUE), main = "Densità rendimenti Commerzbank",
     xlab = "Rendimento", ylab = "Densità", col = "steelblue")
abline(v = VaR_Commerzbank, col = "red", lwd = 2, lty = 2)
text(VaR_Commerzbank, 0, labels = paste0("VaR 5% = ", round(VaR_Commerzbank, 4)),
     col = "red", pos = 4)



tau <- 0.05
quantile_value <- quantile(data_full$RSys, tau)

risultati <- data.frame(
  Banca = c("Santander","Unicredit","BNP","BBVA","ISP",
            "Deutsche Bank","Soc. Generale","Commerzbank"),
  Varianza = c(
    var(data_full$Santander),
    var(data_full$Unicredit),
    var(data_full$BNP),
    var(data_full$BBVA),
    var(data_full$ISP),
    var(data_full$`Deutsche Bank`),
    var(data_full$`Soc. Generale`),
    var(data_full$Commerzbank)
  ),
  Varianza_5perc = c(
    var(data_full$Santander[data_full$RSys <= quantile_value]),
    var(data_full$Unicredit[data_full$RSys <= quantile_value]),
    var(data_full$BNP[data_full$RSys <= quantile_value]),
    var(data_full$BBVA[data_full$RSys <= quantile_value]),
    var(data_full$ISP[data_full$RSys <= quantile_value]),
    var(data_full$`Deutsche Bank`[data_full$RSys <= quantile_value]),
    var(data_full$`Soc. Generale`[data_full$RSys <= quantile_value]),
    var(data_full$Commerzbank[data_full$RSys <= quantile_value])
  ),
  Cor_VSTOXX_5perc = c(
    cor(data_full$Santander[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value]),
    cor(data_full$Unicredit[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value]),
    cor(data_full$BNP[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value]),
    cor(data_full$BBVA[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value]),
    cor(data_full$ISP[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value]),
    cor(data_full$`Deutsche Bank`[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value]),
    cor(data_full$`Soc. Generale`[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value]),
    cor(data_full$Commerzbank[data_full$RSys <= quantile_value],
        data_full$VSTOXX[data_full$RSys <= quantile_value])
  ),
  Median = c(
    median(data_full$Santander),
    median(data_full$Unicredit),
    median(data_full$BNP),
    median(data_full$BBVA),
    median(data_full$ISP),
    median(data_full$`Deutsche Bank`),
    median(data_full$`Soc. Generale`),
    median(data_full$Commerzbank))
)

print(risultati)


# Santander
boxplot(data_full$Santander[data_full$RSys <= quantile_value],
        main="Boxplot 5% - Santander", ylab="Santander")

# Unicredit
boxplot(data_full$Unicredit[data_full$RSys <= quantile_value],
        main="Boxplot 5% - Unicredit", ylab="Unicredit")

# BNP
boxplot(data_full$BNP[data_full$RSys <= quantile_value],
        main="Boxplot 5% - BNP", ylab="BNP")

# BBVA
boxplot(data_full$BBVA[data_full$RSys <= quantile_value],
        main="Boxplot 5% - BBVA", ylab="BBVA")

# ISP
boxplot(data_full$ISP[data_full$RSys <= quantile_value],
        main="Boxplot 5% - ISP", ylab="ISP")

# Soc. Generale
boxplot(data_full$`Soc. Generale`[data_full$RSys <= quantile_value],
        main="Boxplot 5% - Soc. Generale", ylab="Soc. Generale")

# Commerzbank
boxplot(data_full$Commerzbank[data_full$RSys <= quantile_value],
        main="Boxplot 5% - Commerzbank", ylab="Commerzbank")

coeff_banche<- data.frame(
  Banca = c("Santander","Unicredit","BNP","BBVA","ISP",
            "Deutsche Bank","Soc. Generale","Commerzbank"),
  Intercetta = c(rq_Santander$coefficients[1],rq_Unicredit$coefficients[1],rq_BNP$coefficients[1],
                 rq_BBVA$coefficients[1],rq_ISP$coefficients[1],rq_DB$coefficients[1],
                 rq_SocGen$coefficients[1],rq_Commerzbank$coefficients[1]),
  Beta_Ri = c(rq_Santander$coefficients[2],rq_Unicredit$coefficients[2],rq_BNP$coefficients[2],
              rq_BBVA$coefficients[2],rq_ISP$coefficients[2],rq_DB$coefficients[2],
              rq_SocGen$coefficients[2],rq_Commerzbank$coefficients[2]),
  VaR = c(VaR_Santander,VaR_Unicredit,VaR_BNP,VaR_BBVA,VaR_ISP,VaR_DB,VaR_SocGen,VaR_Commerzbank),
  Mediana_Ri = c(risultati$Median)
)

rownames(coeff_banche) <- NULL
print(coeff_banche)


CoVaRFun <- function(df, ordina_per_assoluto = TRUE){
  
  df$Delta_CoVaR <- df$Beta_Ri * (df$VaR - df$Mediana_Ri)
  df_out <- df[, c("Banca", "Delta_CoVaR")]
  if(ordina_per_assoluto){
    df_out <- df_out[order(abs(df_out$Delta_CoVaR), decreasing = TRUE), ]
  } else {
    df_out <- df_out[order(df_out$Delta_CoVaR), ]
  }
  rownames(df_out) <- NULL
  return(df_out)
}

CoVaR_UE <- CoVaRFun(coeff_banche)
print(CoVaR_UE)

ggplot(CoVaR_UE, aes(x = reorder(Banca, Delta_CoVaR), y = Delta_CoVaR)) +
  geom_col(fill = "steelblue") + 
  labs(title = "Delta CoVaR delle Banche",  
       x = "Banca", 
       y = "Delta CoVaR") +
  geom_text(aes(label = sprintf("%.4f", Delta_CoVaR)), 
            vjust = 1.5,  
            color = "red",  
            size = 3.5) +
  theme_minimal() 

cc <- ggplot(CoVaR_UE, aes(x = reorder(Banca, Delta_CoVaR), y = Delta_CoVaR)) +
  geom_col(fill = "steelblue") + 
  labs(title = "Delta CoVaR delle Banche",  
       x = "Banca", 
       y = "Delta CoVaR") +
  geom_text(aes(label = sprintf("%.4f", Delta_CoVaR)), 
            vjust = 1.5,  
            color = "red",  
            size = 3.5) +
  theme_minimal() 

