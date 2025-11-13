library(tidyverse)
library(broom)
library(ggplot2)
#library(broom.mixed) # zeroinflオブジェクトをtidyにするため


#HC <- read.xlsx("HC4.xlsx")
#HC <- HC[,c(-4)]
#保健所設置の有無 <- c(rep(1, length(HC$人口)))
#HC <- cbind(HC, 保健所設置の有無)

#phn <- read.xlsx("noHC4_ver2.xlsx")
#保健所設置の有無 <- rep(0, length(phn$人口))
#phn <- cbind(phn, 保健所設置の有無)

#phn_merge <- rbind(phn, HC)
#phn2020 <- phn_merge[,c(1,2,3,4,5,6,7,8,11,15,16)]

#write.csv(phn2020, "R用データ_0908.csv")
phn2020 <- read.csv("R用データ_0908.csv", header = T)
target_vars <- c("採用者数2020", "統括保健師数", "人口", "常勤保健師数", "退職者数2019","退職者数2020", "合併の有無", "保健所設置の有無")

phn2020_na_rows <- phn2020[!complete.cases(phn2020[, target_vars]), ]

phn2020_clean <- phn2020[complete.cases(phn2020[, 
                                                c("採用者数2020", "統括保健師数", "人口", "常勤保健師数", 
                                                  "退職者数2019","退職者数2020", "合併の有無", "保健所設置の有無")]), ]


###多変量ポアソン回帰分析
multivariate_glm <- glm(
  採用者数2020 ~ 統括保健師数 + offset(log(人口)) + 常勤保健師数 + 保健所設置の有無 + 退職者数2020 ,
  data = phn2020_clean,
  family = poisson(link = "log")
)
summary(multivariate_glm)

tidy_results_glm <- broom::tidy(multivariate_glm, conf.int = TRUE, conf.level = 0.95)
irr_results_glm<- tidy_results_glm%>%
  dplyr::mutate(
    irr = exp(estimate),
    irr_conf.low = exp(conf.low),
    irr_conf.high = exp(conf.high)
  )
print(irr_results_glm %>% dplyr::select(term, estimate, irr, irr_conf.low, irr_conf.high, p.value))
write.csv(irr_results_glm, "possion.csv")

library(MASS)


##過分散の確認
#dispersiontest() はポアソンモデルの分散が平均に比べて過大かどうかを検定します。
#p値 < 0.05 → 過分散あり と判断。
library(AER)
dispersiontest(multivariate_glm)

##zero過剰の確認
library(pscl)
multivariate_glm <- glm(
  採用者数2020 ~ 統括保健師数 + log(人口) + 常勤保健師数 + 保健所設置の有無 + 退職者数2020 ,
  data = phn2020_clean,
  family = poisson(link = "log")
)

zip_model <- zeroinfl(  
  採用者数2020 ~ 統括保健師数 + log(人口) + 常勤保健師数 + 保健所設置の有無 + 退職者数2020 |
    log(人口),
  data = phn2020_clean,
  dist = "poisson")
summary(zip_model)

vuong(zip_model, multivariate_glm)


##zero過剰負の二項回帰
zinb_model <- zeroinfl(
  採用者数2020 ~ 統括保健師数 + log(人口) + 常勤保健師数 +保健所設置の有無 + 退職者数2020 ,   
  data = phn2020_clean,
  dist = "negbin"
)
summary(zinb_model)

##モデル比較での確認
#ZINBが本当に適しているか、AIC/BICとVuong検定で最終確認します：
#負の二項回帰
library(MASS)
nb_model <- glm.nb(
  採用者数2020 ~ 統括保健師数 + log(人口) + 常勤保健師数 + 保健所設置の有無 + 退職者数2020 ,
  data = phn2020_clean
)
summary(nb_model)
tidy_results_nb <- broom::tidy(nb_model, conf.int = TRUE, conf.level = 0.95)
irr_results_nb<- tidy_results_nb%>%
  dplyr::mutate(
    irr = exp(estimate),
    irr_conf.low = exp(conf.low),
    irr_conf.high = exp(conf.high)
  )
print(irr_results_nb %>% dplyr::select(term, estimate, irr, irr_conf.low, irr_conf.high, p.value))
#write.csv(irr_results_nb, "nbmodel.csv")

# 適合度比較
AIC(multivariate_glm, nb_model, zip_model, zinb_model)
BIC(multivariate_glm, nb_model, zip_model, zinb_model)

# Vuong検定（ZINB vs NB）
vuong(zinb_model, nb_model)

nb_model2 <- glm.nb(
  採用者数2020 ~ 統括保健師数 + offset(log(人口)) + 常勤保健師数 +
    保健所設置の有無 + 退職者数2020 +統括保健師数*log(人口)  ,
  data = phn2020_clean
)
summary(nb_model2)