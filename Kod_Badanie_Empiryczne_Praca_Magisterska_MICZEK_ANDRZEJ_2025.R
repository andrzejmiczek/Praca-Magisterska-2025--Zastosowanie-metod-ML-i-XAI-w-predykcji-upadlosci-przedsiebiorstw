### KOD DO BADAN EMPIRYCZNYCH PRACY MAGISTERSKIEJ - ANDRZEJ MICZEK ###

# 1. Zalaczenie potrzebnych bibliotek ----
library(MASS)
library(ggplot2)
#install.packages("caret")
library(caret)
#install.packages("writexl")
library("writexl")

# 2. Zalaczenie danych ----
dane<-read.csv2("csv_result-5year.csv",sep=",")
str(dane)

# 3. Oczyszczanie danych i zmiana formatu na numeryczne ----
dane[dane=="?"]<-NA
dane<-na.omit(dane)
sum(!complete.cases(dane))
dane<-dane[,-1]
dane[,1:64]<-as.data.frame(sapply(dane[1:64],as.numeric))
str(dane)
dane<-dane[!is.na(dane$Attr1),]
dane<-dane[!is.na(dane$Attr4),]
dane[is.na(dane)] <- 0
dane<-na.omit(dane)

# 4. Obliczenie statystyk opisowych ----
sum(dane[,65])
summary(dane)
apply(dane[1:64], 2, mean)
apply(dane[1:64], 2, sd)
set.seed(20)

# 5. Balansowanie danych ----
barplot(table(dane$class))
dane_0<-dane[1:2929,]
dane_1<-dane[2930:3031,]
balansowanie<- sample(2929,102,prob=NULL,replace=FALSE)
daneB<-dane[balansowanie,]
daneB[103:204,]<-dane_1
table(daneB$class)
barplot(table(daneB$class))

# 6. Podzial na zbior treningowy i testowy ----
sample <- sample(c(TRUE, FALSE), nrow(daneB), replace=TRUE, prob=c(0.80,0.20))
train <- daneB[sample, ]
test  <- daneB[!sample, ] 
table(train$class)
table(test$class)

# 7. Obliczenie wybranych modeli dyskryminacyjnych ----
# 7.1 Model "poznanski" M.Hamrol
# Z=3,562*x1+1,588*x2+4,288*x3+6,719*x4-2,368
dane_H<-daneB[,c(1,46,38,19)]
for(i in 1:nrow(dane_H)){
  dane_H[i,5]<-((3.562*dane_H[i,1]+1.588*dane_H[i,2]+4.288*dane_H[i,3]+6.719*dane_H[i,4])-2.368)
  if(dane_H[i,5]<0) dane_H[i,6]=1 else dane_H[i,6]=0
}
Wyniki_H<-confusionMatrix(as.factor(dane_H$V6),as.factor(daneB$class),positive="1")
Wyniki_H
# LDA dla modelu "poznanskiego" M.Hamrol
model <- lda(class~Attr1+Attr46+Attr38+Attr19, data=train)
model
predicted <- predict(model, test)
Wyniki_H2<-confusionMatrix(as.factor(predicted$class),as.factor(test$class),positive="1")
Wyniki_H2

# 7.2 Model B.Prusaka
# Z=6.5245*x1+0.1480*x2+0.4061*x3+2.1754*x4-1.5685
dane_P<-daneB[,c(22,33,4,42)]
for(i in 1:nrow(dane_P)){
  dane_P[i,5]<-6.5245*dane_P[i,1]+0.1480*dane_P[i,2]+0.4061*dane_P[i,3]+2.1754*dane_P[i,4]-1.5685
  if(dane_P[i,5]<0.65) dane_P[i,6]=1 else dane_P[i,6]=0
}
Wyniki_P<-confusionMatrix(as.factor(dane_P$V6),as.factor(daneB$class),positive="1")
Wyniki_P
# LDA dla modelu B.Prusaka
model <- lda(class~Attr22+Attr33+Attr4+Attr42, data=train)
model
predicted <- predict(model, test)
Wyniki_P2<-confusionMatrix(as.factor(predicted$class),as.factor(test$class),positive="1")
Wyniki_P2

# 7.3 Model E.Maczynskiej
# Z=9.498*x1+3.566*x2+2.903*x3+0.452*x4-1.498
dane_M<-daneB[,c(7,10,26,4)]
for(i in 1:nrow(dane_M)){
  dane_M[i,5]<-9.498*dane_M[i,1]+3.566*dane_M[i,2]+2.903*dane_M[i,3]+0.452*dane_M[i,4]-1.498
  if(dane_M[i,5]<0) dane_M[i,6]=1 else dane_M[i,6]=0
}
sum(dane_M[,6])
Wyniki_M<-confusionMatrix(as.factor(dane_M$V6),as.factor(daneB$class),positive="1")
Wyniki_M
# LDA dla modelu E.Maczynskiej
model <- lda(class~Attr7+Attr10+Attr26+Attr4, data=train)
model
predicted <- predict(model, test)
Wyniki_M2<-confusionMatrix(as.factor(predicted$class),as.factor(test$class),positive="1")
Wyniki_M2

# 8. Utworzenie zbioru danych dla wlasnego modelu dyskryminacyjnego ----
dane_W<-daneB[,c(4,7,10,27,38,2,19,12,17,65)]

# 9. Utworzenie modelu ----
model <- lda(class~Attr4+Attr7+Attr10+Attr27+Attr38+Attr2+Attr19+Attr12+Attr17, data=train)
model

# 10. Predykcja dla zbioru testowego ----
predicted <- predict(model, test)

# 11. Przedstawienie wynikow ----
Wyniki_W<-confusionMatrix(as.factor(predicted$class),as.factor(test$class),positive="1")
Wyniki_W
head(predicted$class)
head(predicted$posterior)
head(predicted$x)
mean(predicted$class==test$class)
model
predicted_values_lda_train <- predict(model, train)
predicted_values_lda_test  <- predict(model, test)
confusionMatrix(predicted_values_lda_train$class,as.factor(train$class),positive="1")
confusionMatrix(predicted_values_lda_test$class,as.factor(test$class),positive="1")

# 12. Obliczenie LDA dla wszystkich dostepnych zmiennych ---- 
model <- lda(class~., data=train)
model
predicted <- predict(model, test)
Wyniki_WD<-confusionMatrix(as.factor(predicted$class),as.factor(test$class),positive="1")
Wyniki_WD

# 13. Podsumowanie wszystkich wyników ----
Wyniki_Spe<-data.frame(Wyniki_H$byClass[2],Wyniki_H2$byClass[2],Wyniki_P$byClass[2],Wyniki_P2$byClass[2],
                       Wyniki_M$byClass[2],Wyniki_M2$byClass[2],Wyniki_W$byClass[2],Wyniki_WD$byClass[2])
WYNIKI_Sen<-data.frame(Wyniki_H$byClass[1],Wyniki_H2$byClass[1],Wyniki_P$byClass[1],Wyniki_P2$byClass[1],
                       Wyniki_M$byClass[1],Wyniki_M2$byClass[1],Wyniki_W$byClass[1],Wyniki_WD$byClass[1])
WYNIKI_Acc<-data.frame(Wyniki_H$overall[1],Wyniki_H2$overall[1],Wyniki_P$overall[1],Wyniki_P2$overall[1],
                       Wyniki_M$overall[1],Wyniki_M2$overall[1],Wyniki_W$overall[1],Wyniki_WD$overall[1])
Names<-c("W.Hamrola","LDA-W.Hamrola","W.Prusaka","LDA-W.Prusaka","W.Maczynskiej","LDA-W.Maczynskiej",
         "LDA-Wlasne wspolczynniki","LDA-Wszystkie dane")
colnames(WYNIKI_Sen)<-Names  
colnames(WYNIKI_Acc)<-Names   
colnames(Wyniki_Spe)<-Names   
WYNIKI<-rbind(WYNIKI_Sen,WYNIKI_Acc)  
WYNIKI<-rbind(WYNIKI,Wyniki_Spe)  
WYNIKI$AVG<-rowMeans(WYNIKI)
print(WYNIKI)

# 14. Eksport wynikow do formatu excel ----
#WYNIKI1 <- cbind(" "=rownames(WYNIKI), WYNIKI)
#write_xlsx(WYNIKI1,"C:/Users/gosc/Desktop/BadanieEmpi_AM/WYNIKIBADANEMPIRYCZNYCH.xlsx")

# 15. Przygotowanie danych pod zastosowanie w wielu algorytmach ----
model_vars <- list(
  Hamrol = c("Attr1", "Attr19", "Attr38", "Attr46"),
  Prusak = c("Attr4", "Attr22", "Attr33", "Attr42"),
  Maczynska = c("Attr4", "Attr7", "Attr10", "Attr26"),
  Wlasny   = c("Attr2", "Attr4", "Attr7", "Attr10", "Attr12", "Attr17", "Attr27", "Attr38")
)



# 16. Elastic Net – kod ----
install.packages("glmnet")
library(glmnet)
library(caret)
library(pROC)

train_glm <- train
test_glm  <- test
train_glm$class <- as.numeric(as.character(train_glm$class))
test_glm$class  <- as.numeric(as.character(test_glm$class))

set.seed(123)

en_results <- list()
en_metrics <- data.frame(
  Model = character(),
  Accuracy = numeric(),
  Sensitivity = numeric(),
  Specificity = numeric(),
  BalancedAccuracy = numeric(),
  AUC = numeric(),
  stringsAsFactors = FALSE
)

for (model_name in names(model_vars)) {
  vars <- model_vars[[model_name]]
  x_train <- as.matrix(train_glm[, vars])
  x_test  <- as.matrix(test_glm[, vars])
  y_train <- train_glm$class
  y_test  <- test_glm$class
  
  model <- cv.glmnet(
    x_train, y_train,
    family = "binomial",
    alpha = 0.5,
    nfolds = 5
  )
  
  pred_probs <- as.numeric(predict(model, newx = x_test, s = "lambda.min", type = "response"))
  pred_classes <- factor(ifelse(pred_probs > 0.5, 1, 0), levels = c(0, 1))
  true_classes <- factor(y_test, levels = c(0, 1))
  
  confusion <- confusionMatrix(pred_classes, true_classes, positive = "1")
  roc_obj <- roc(true_classes, pred_probs, direction = "<")
  
  cat("\n==============================\n")
  cat("Model:", model_name, "\n")
  print(confusion)
  cat("AUC:", round(auc(roc_obj), 4), "\n")
  
  en_results[[model_name]] <- list(
    model = model,
    vars = vars,
    probs = pred_probs,
    pred = pred_classes,
    true = true_classes,
    cm = confusion,
    roc = roc_obj
  )
  
  en_metrics <- rbind(
    en_metrics,
    data.frame(
      Model = model_name,
      Accuracy = as.numeric(confusion$overall["Accuracy"]),
      Sensitivity = as.numeric(confusion$byClass["Sensitivity"]),
      Specificity = as.numeric(confusion$byClass["Specificity"]),
      BalancedAccuracy = as.numeric(confusion$byClass["Balanced Accuracy"]),
      AUC = as.numeric(auc(roc_obj)),
      stringsAsFactors = FALSE
    )
  )
}

# 16a. Elastic Net – wykresy ----
library(ggplot2)

# ROC (nakładane krzywe dla wszystkich zestawów zmiennych)
plot(en_results[[1]]$roc, col = 2, lwd = 2,
     main = "Elastic Net (alpha = 0.5) – krzywe ROC")
legend_labels <- names(en_results)
i <- 2
for (nm in names(en_results)[-1]) {
  plot(en_results[[nm]]$roc, col = i + 1, lwd = 2, add = TRUE)
  i <- i + 1
}
abline(0, 1, lty = 2)
legend("bottomright",
       legend = paste0(legend_labels, " (AUC=", sprintf("%.3f", en_metrics$AUC), ")"),
       col = 2:(length(en_results)+1), lwd = 2, cex = 0.9, bty = "n")

# Słupki AUC (porównanie modeli)
ggplot(en_metrics, aes(x = Model, y = AUC, fill = Model)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.3f", AUC)), vjust = -0.3, size = 3.5) +
  ylim(0, 1.05) +
  labs(title = "Elastic Net – porównanie AUC",
       x = "Zestaw zmiennych", y = "AUC") +
  theme_minimal() +
  theme(legend.position = "none")

# Macierz pomyłek (heatmapa) dla najlepszego modelu wg AUC
best_name <- en_metrics$Model[which.max(en_metrics$AUC)]
best_cm <- en_results[[best_name]]$cm
cm_df <- as.data.frame(best_cm$table)
colnames(cm_df) <- c("Reference", "Prediction", "Freq")

ggplot(cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), color = "white", size = 6, fontface = "bold") +
  scale_fill_gradient(low = "steelblue", high = "firebrick") +
  labs(title = paste0("Elastic Net – macierz pomyłek (", best_name, ")"),
       x = "Klasa rzeczywista", y = "Klasa przewidziana") +
  theme_minimal()

# 16b. Elastic Net – XAI ----
# SHAP
#### Globalny SHAP dla Elastic Net – wariant "Wlasny"

library(fastshap)
library(ggplot2)


model_name <- "Wlasny"  

en_cv   <- en_results[[model_name]]$model  
vars    <- en_results[[model_name]]$vars

X_train <- as.data.frame(train_glm[, vars])


beta_all <- as.matrix(coef(en_cv, s = "lambda.min"))

intercept <- as.numeric(beta_all[1, ])
beta      <- as.numeric(beta_all[-1, ])

names(beta) <- rownames(beta_all)[-1]


beta <- beta[colnames(X_train)]


en_flat <- list(
  intercept = intercept,
  beta      = beta
)

## 3. Definicja pred_wrapper dla fastshap 
predict_en_flat <- function(object, newdata, ...) {
  X <- as.matrix(newdata)
  # bezpieczeństwo: dopasuj kolumny do nazw beta
  X <- X[, names(object$beta), drop = FALSE]
  eta <- as.numeric(object$intercept + X %*% object$beta)
  1 / (1 + exp(-eta))   # logistyczne P(Y=1)
}

## 4. Obliczenie globalnych wartości SHAP 
set.seed(123)

shap_values_en <- fastshap::explain(
  object       = en_flat,
  X            = X_train,
  pred_wrapper = predict_en_flat,
  nsim         = 100,
  parallel     = FALSE
)

## 5. Dane do wykresu summary 
shap_long_en <- data.frame(
  Variable = rep(colnames(shap_values_en), each = nrow(shap_values_en)),
  SHAP     = as.vector(as.matrix(shap_values_en))
)

## 6. Globalny SHAP summary plot 
ggplot(shap_long_en, aes(x = SHAP, y = Variable)) +
  geom_boxplot() +
  labs(
    title = paste("Globalny SHAP summary – Elastic Net (", model_name, ")", sep = ""),
    x = "Wartość SHAP (wpływ na P(upadłości))",
    y = "Zmienna"
  )

## 7. Ranking wg średniego |SHAP| 
shap_imp_en <- data.frame(
  Variable    = colnames(shap_values_en),
  MeanAbsSHAP = colMeans(abs(shap_values_en), na.rm = TRUE)
)

shap_imp_en <- shap_imp_en[order(-shap_imp_en$MeanAbsSHAP), ]

ggplot(shap_imp_en, aes(x = reorder(Variable, MeanAbsSHAP), y = MeanAbsSHAP)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste("Ranking zmiennych wg średniego |SHAP| – Elastic Net (", model_name, ")", sep = ""),
    x = "Zmienna",
    y = "Średnie |SHAP|"
  )

shap_imp_en

shap_long_en$Variable <- factor(
  shap_long_en$Variable,
  levels = shap_imp_en$Variable[order(shap_imp_en$MeanAbsSHAP)]
)

base_size <- 10

ggplot(shap_long_en, aes(x = SHAP, y = Variable)) +
  geom_boxplot(width = 0.5, outlier.size = 1.8) +
  geom_vline(xintercept = 0, linewidth = 0.4, linetype = "dashed") +
  labs(
    title = "Globalny SHAP summary – Elastic Net (model własny)",
    subtitle = "Rozkład wpływu poszczególnych zmiennych na P(upadłości)",
    x = "Wartość SHAP (zmiana przewidywanego prawdopodobieństwa)",
    y = "Zmienna"
  ) +
  theme_minimal(base_size = base_size) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "#333333"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )
#### Ranking zmiennych wg średniego SHAP – Elastic Net (model własny) 

base_size <- 10

shap_imp_en$Variable <- factor(
  shap_imp_en$Variable,
  levels = shap_imp_en$Variable[order(shap_imp_en$MeanAbsSHAP)]
)

ggplot(shap_imp_en,
       aes(x = Variable, y = MeanAbsSHAP)) +
  geom_col(width = 0.6) +
  coord_flip() +
  labs(
    title = "Ranking zmiennych wg średniego SHAP – Elastic Net (model własny)",
    subtitle = "Wyższa wartość oznacza większy średni wpływ na P(upadłości)",
    x = "Zmienna",
    y = "Średnia wartość bezwzględna SHAP"
  ) +
  theme_minimal(base_size = base_size) +
  theme(
    plot.title      = element_text(face = "bold", hjust = 0.5),
    plot.subtitle   = element_text(hjust = 0.5),
    axis.title.x    = element_text(face = "bold"),
    axis.title.y    = element_text(face = "bold"),
    axis.text       = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )



#### Globalny SHAP dla Elastic Net – wariant "Wlasny" ----

library(fastshap)
library(ggplot2)


model_name <- "Wlasny" 

en_model <- en_results[[model_name]]$model
vars     <- en_results[[model_name]]$vars

X_train <- as.data.frame(train_glm[, vars])

predict_en <- function(object, newdata, ...) {
  newdata_mat <- as.matrix(newdata)
  as.numeric(
    predict(
      object,
      newx = newdata_mat,
      s = "lambda.min",
      type = "response"
    )
  )
}


shap_values_en <- fastshap::explain(
  object = en_model,
  X = X_train,
  pred_wrapper = predict_en,
  nsim = 100,
  parallel = FALSE   # ważne
)


shap_long_en <- data.frame(
  Variable = rep(colnames(shap_values_en), each = nrow(shap_values_en)),
  SHAP     = as.vector(as.matrix(shap_values_en))
)

## 5. Globalny SHAP summary plot
ggplot(shap_long_en, aes(x = SHAP, y = Variable)) +
  geom_boxplot() +
  labs(
    title = paste("Globalny SHAP summary – Elastic Net (", model_name, ")", sep = ""),
    x = "Wartość SHAP (wpływ na predykcję)",
    y = "Zmienna"
  )

## 6. Ranking wg średniego |SHAP| 
shap_imp_en <- data.frame(
  Variable    = colnames(shap_values_en),
  MeanAbsSHAP = colMeans(abs(shap_values_en), na.rm = TRUE)
)

shap_imp_en <- shap_imp_en[order(-shap_imp_en$MeanAbsSHAP), ]

ggplot(shap_imp_en, aes(x = reorder(Variable, MeanAbsSHAP), y = MeanAbsSHAP)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste("Ranking zmiennych wg średniego |SHAP| – Elastic Net (", model_name, ")", sep = ""),
    x = "Zmienna",
    y = "Średnie |SHAP|"
  )

shap_imp_en


# PDP
#library(iml)
#library(ggplot2)

## 1. Zmienne modelu Elastic Net (Własny)
full_vars <- en_results[["Wlasny"]]$vars   
X_full    <- as.data.frame(train_glm[, full_vars])
y_full    <- train_glm$class

## 2. Funkcja predykcji spójna z modelem EN
predict_en <- function(object, newdata, ...) {
  new_x <- as.matrix(newdata[, full_vars, drop = FALSE])
  as.numeric(predict(
    object,
    newx = new_x,
    s = "lambda.min",
    type = "response"
  ))
}

## 3. Obiekt Predictor na pełnym zbiorze cech
predictor_en <- iml::Predictor$new(
  model = en_results[["Wlasny"]]$model,
  data  = X_full,
  y     = y_full,
  predict.function = predict_en
)

## 4. PDP dla wszystkich 8 zmiennych
pdp_list <- lapply(full_vars, function(f) {
  fe <- iml::FeatureEffect$new(
    predictor_en,
    feature = f,
    method = "pdp",
    grid.size = 25
  )
  df <- fe$results
  df$Variable <- f
  names(df)[names(df) == f] <- "feature_value"
  df
})

pdp_all <- do.call(rbind, pdp_list)

# wykres 2x4

base_size <- 10

ggplot(pdp_all, aes(x = feature_value, y = .value)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ Variable, scales = "free_x", ncol = 4) +
  theme_minimal(base_size = base_size) +
  labs(
    title = "Partial Dependence Plots – Elastic Net (model własny)",
    subtitle = "Średni wpływ zmiennych modelu na przewidywane P(upadłości)",
    x = "Wartość zmiennej finansowej",
    y = "Średnie przewidywane prawdopodobieństwo upadłości"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    strip.text    = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

#### Feature Importance – Elastic Net (model własny) ----

library(iml)
library(ggplot2)

full_vars <- en_results[["Wlasny"]]$vars
X_full    <- as.data.frame(train_glm[, full_vars])

# y jako factor (klasy 0/1) – kluczowe dla poprawnego "ce"
y_factor <- factor(train$class, levels = c(0, 1))

predict_en_prob <- function(object, newdata, ...) {
  new_x <- as.matrix(newdata[, full_vars, drop = FALSE])
  as.numeric(
    predict(
      object,
      newx = new_x,
      s = "lambda.min",
      type = "response"
    )
  )
}

predictor_en_fi <- iml::Predictor$new(
  model = en_results[["Wlasny"]]$model,
  data  = X_full,
  y     = y_factor,
  predict.function = predict_en_prob
)

set.seed(123)
imp_en <- iml::FeatureImp$new(
  predictor_en_fi,
  loss = "ce",
  n.repetitions = 50
)

imp_data <- imp_en$results
imp_data <- imp_data[order(imp_data$importance, decreasing = TRUE), ]

base_size <- 10

ggplot(imp_data,
       aes(x = reorder(feature, importance),
           y = importance)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title = "Feature Importance – Elastic Net (model własny)",
    subtitle = "Permutacyjna ważność zmiennych",
    x = "Zmienna finansowa",
    y = "Ważność (spadek jakości po permutacji)"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )



# 17. Random Forest – kod ----
library(randomForest)
library(caret)
library(pROC)

train_rf <- train
test_rf  <- test
train_rf$class <- as.factor(train_rf$class)
test_rf$class  <- as.factor(test_rf$class)

for (model_name in names(model_vars)) {
  vars <- model_vars[[model_name]]
  formula_text <- paste("class ~", paste(vars, collapse = " + "))
  formula_obj <- as.formula(formula_text)
  model <- randomForest(formula_obj, data = train_rf, ntree = 500, mtry = floor(sqrt(length(vars))),
                        importance = TRUE)
  pred_classes <- predict(model, newdata = test_rf, type = "response")
  pred_probs <- predict(model, newdata = test_rf, type = "prob")[, "1"]
  pred_classes <- factor(pred_classes, levels = c("0", "1"))
  true_classes <- factor(test_rf$class, levels = c("0", "1"))
  confusion <- confusionMatrix(pred_classes, true_classes, positive = "1")
  roc_obj <- roc(true_classes, pred_probs)
  cat("\n==============================\n")
  cat("Model:", model_name, "\n")
  print(confusion)
  cat("AUC:", round(auc(roc_obj), 4), "\n")
  cat("Feature Importance:\n")
  print(importance(model))
}

# 18. Extra Trees – kod ----
#install.packages("extraTrees")
#library(extraTrees)
library(caret)
library(pROC)
library(ranger)
train_et <- train
test_et  <- test
train_et$class <- as.factor(train_et$class)
test_et$class  <- as.factor(test_et$class)

for (model_name in names(model_vars)) {
  vars <- model_vars[[model_name]]
  formula_text <- paste("class ~", paste(vars, collapse = " + "))
  formula_obj <- as.formula(formula_text)
  model <- ranger(
    formula = formula_obj,
    data = train_et,
    num.trees = 500,
    splitrule = "extratrees",
    probability = TRUE,
    importance = "impurity"
  )
  pred_probs <- predict(model, data = test_et)$predictions[, "1"]
  pred_classes <- ifelse(pred_probs > 0.5, "1", "0")
  pred_classes <- factor(pred_classes, levels = c("0", "1"))
  true_classes <- factor(test_et$class, levels = c("0", "1"))
  confusion <- confusionMatrix(pred_classes, true_classes, positive = "1")
  roc_obj <- roc(true_classes, pred_probs)
  cat("\n==============================\n")
  cat("Model:", model_name, "\n")
  print(confusion)
  cat("AUC:", round(auc(roc_obj), 4), "\n")
}


# 19. XGBoost – kod ----
install.packages("xgboost")
library(xgboost)
library(caret)
library(pROC)

for (model_name in names(model_vars)) {
  vars <- model_vars[[model_name]]
  train_x <- as.matrix(train[, vars])
  test_x  <- as.matrix(test[,  vars])
  train_y <- as.numeric(as.character(train$class))
  test_y  <- as.numeric(as.character(test$class))
  dtrain <- xgb.DMatrix(data = train_x, label = train_y)
  dtest  <- xgb.DMatrix(data = test_x,  label = test_y)
  model <- xgboost(data = dtrain, nrounds = 100, objective = "binary:logistic", verbose = 0)
  pred_probs <- predict(model, dtest)
  pred_classes <- ifelse(pred_probs > 0.5, 1, 0)
  pred_classes <- factor(pred_classes, levels = c(0, 1))
  true_classes <- factor(test_y, levels = c(0, 1))
  confusion <- confusionMatrix(pred_classes, true_classes, positive = "1")
  roc_obj <- roc(true_classes, pred_probs)
  cat("\n==============================\n")
  cat("Model:", model_name, "\n")
  print(confusion)
  cat("AUC:", round(auc(roc_obj), 4), "\n")
}

for (model_name in names(model_vars)) {
  vars <- model_vars[[model_name]]
  
 
  train_x <- as.matrix(train[, vars, drop = FALSE])
  test_x  <- as.matrix(test[,  vars, drop = FALSE])
  train_y <- as.numeric(as.character(train$class))  # 0/1
  test_y  <- as.numeric(as.character(test$class))   # 0/1
  
 
  inTrain <- createDataPartition(train_y, p = 0.80, list = FALSE)
  x_tr <- train_x[inTrain, , drop = FALSE]
  y_tr <- train_y[inTrain]
  x_va <- train_x[-inTrain, , drop = FALSE]
  y_va <- train_y[-inTrain]
  
  dtrain <- xgb.DMatrix(data = x_tr, label = y_tr)
  dtest  <- xgb.DMatrix(data = test_x, label = test_y)
  

  pos <- sum(y_tr == 1)
  neg <- sum(y_tr == 0)
  spw <- if (pos > 0) neg / pos else 1
  
  params <- list(
    objective = "binary:logistic",
    eval_metric = "auc",
    eta = 0.05,
    max_depth = 3,
    subsample = 0.8,
    colsample_bytree = 0.8,
    min_child_weight = 1,
    scale_pos_weight = spw,
    nthread = 0
  )
  
  
  use_es <- length(unique(y_va)) == 2 && length(y_va) > 0
  if (use_es) {
    dvalid <- xgb.DMatrix(data = x_va, label = y_va)
    watchlist <- list(train = dtrain, valid = dvalid)
    model <- xgb.train(
      params = params,
      data = dtrain,
      nrounds = 2000,
      watchlist = watchlist,
      early_stopping_rounds = 50,
      verbose = 0
    )
  } else {
    
    model <- xgb.train(
      params = params,
      data = dtrain,
      nrounds = 500,
      verbose = 0
    )
  }
  
  # Predykcja na TEST ---
  pred_probs <- predict(model, dtest)
  pred_classes <- factor(ifelse(pred_probs > 0.5, 1, 0), levels = c(0, 1))
  true_classes <- factor(test_y, levels = c(0, 1))
  
  confusion <- confusionMatrix(pred_classes, true_classes, positive = "1")
  roc_obj <- roc(true_classes, pred_probs)
  
  cat("\n==============================\n")
  cat("Model:", model_name, "\n")
  print(confusion)
  cat("AUC:", round(as.numeric(auc(roc_obj)), 4), "\n")
  if (use_es) cat("Best iteration (ES):", model$best_iteration, "\n") else cat("No ES, nrounds=500\n")
}
# 20. Support Vector Machine – SVM – kod ----
install.packages("e1071")
library(e1071)
library(caret)
library(pROC)

train_svm <- train
test_svm  <- test
train_svm$class <- as.factor(train_svm$class)
test_svm$class  <- as.factor(test_svm$class)

for (model_name in names(model_vars)) {
  vars <- model_vars[[model_name]]
  formula_text <- paste("class ~", paste(vars, collapse = " + "))
  formula_obj <- as.formula(formula_text)
  model <- svm(
    formula_obj,
    data = train_svm,
    kernel = "radial",
    probability = TRUE
  )
  pred_classes <- predict(model, newdata = test_svm, probability = TRUE)
  probs_attr <- attr(pred_classes, "probabilities")
  pred_probs <- probs_attr[, "1"]
  pred_classes <- factor(pred_classes, levels = c("0", "1"))
  true_classes <- factor(test_svm$class, levels = c("0", "1"))
  confusion <- confusionMatrix(pred_classes, true_classes, positive = "1")
  roc_obj <- roc(true_classes, pred_probs)
  cat("\n==============================\n")
  cat("Model:", model_name, "\n")
  print(confusion)
  cat("AUC:", round(auc(roc_obj), 4), "\n")
}



# 20b. SVM – XAI ----
#### SHAP – SVM (model Własny) 

#library(fastshap)
#library(ggplot2)

vars_svm <- model_vars$Wlasny
formula_svm <- as.formula(paste("class ~", paste(vars_svm, collapse = " + ")))

set.seed(20)
svm_wlasny <- e1071::svm(
  formula_svm,
  data = train_svm,
  kernel = "radial",
  probability = TRUE
)

# Dane wejściowe
X_svm <- as.data.frame(train_svm[, vars_svm, drop = FALSE])

# 3. Funkcja predykcji
predict_svm_prob <- function(object, newdata, ...) {
  p <- predict(object, newdata = newdata[, vars_svm, drop = FALSE],
               probability = TRUE)
  probs <- attr(p, "probabilities")
  as.numeric(probs[, "1"])
}

# Globalny SHAP z fastshap
set.seed(123)
shap_svm <- fastshap::explain(
  object       = svm_wlasny,
  X            = X_svm,
  pred_wrapper = predict_svm_prob,
  nsim         = 100,
  parallel     = FALSE
)

# dane Long + ranking
shap_long_svm <- data.frame(
  Variable = rep(colnames(shap_svm), each = nrow(shap_svm)),
  SHAP     = as.vector(as.matrix(shap_svm))
)

shap_imp_svm <- data.frame(
  Variable    = colnames(shap_svm),
  MeanAbsSHAP = colMeans(abs(shap_svm), na.rm = TRUE)
)
shap_imp_svm <- shap_imp_svm[order(-shap_imp_svm$MeanAbsSHAP), ]

shap_long_svm$Variable <- factor(
  shap_long_svm$Variable,
  levels = shap_imp_svm$Variable
)

base_size <- 10

# Globalny SHAP summary – SVM (Własny)
ggplot(shap_long_svm, aes(x = SHAP, y = Variable)) +
  geom_boxplot(width = 0.5, outlier.size = 1.8) +
  geom_vline(xintercept = 0, linewidth = 0.4, linetype = "dashed") +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Globalny SHAP – SVM (model własny)",
    subtitle = "Rozkład wpływu zmiennych na przewidywane P(upadłości)",
    x        = "Wartość SHAP (zmiana przewidywanego prawdopodobieństwa)",
    y        = "Zmienna"
  ) +
  theme(
    plot.title        = element_text(face = "bold", hjust = 0.5),
    plot.subtitle     = element_text(hjust = 0.5),
    axis.title        = element_text(face = "bold"),
    axis.text         = element_text(color = "#333333"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank()
  )

# Ranking wg średniego SHAP – SVM (Własny)
ggplot(shap_imp_svm,
       aes(x = reorder(Variable, MeanAbsSHAP),
           y = MeanAbsSHAP)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Ranking zmiennych wg średniego |SHAP| – SVM (model własny)",
    subtitle = "Wyższa wartość = większy średni wpływ na P(upadłości)",
    x        = "Zmienna",
    y        = "Średnia wartość bezwzględna SHAP"
  ) +
  theme(
    plot.title      = element_text(face = "bold", hjust = 0.5),
    plot.subtitle   = element_text(hjust = 0.5),
    axis.title.x    = element_text(face = "bold"),
    axis.title.y    = element_text(face = "bold"),
    axis.text       = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )

#### PDP – SVM (model własny) ----

library(iml)
library(ggplot2)

vars_svm <- model_vars$Wlasny
X_svm    <- as.data.frame(train_svm[, vars_svm, drop = FALSE])
y_svm    <- train_svm$class  # factor 0/1

# Funkcja predykcji
predict_svm_prob <- function(object, newdata, ...) {
  p <- predict(
    object,
    newdata = newdata[, vars_svm, drop = FALSE],
    probability = TRUE
  )
  probs <- attr(p, "probabilities")
  as.numeric(probs[, "1"])
}

# Obiekt Predictor dla iml
predictor_svm <- iml::Predictor$new(
  model = svm_wlasny,
  data  = X_svm,
  y     = y_svm,
  predict.function = predict_svm_prob
)

# PDP dla wszystkich zmiennych modelu własnego
pdp_list_svm <- lapply(vars_svm, function(f) {
  fe <- iml::FeatureEffect$new(
    predictor_svm,
    feature   = f,
    method    = "pdp",
    grid.size = 25
  )
  df <- fe$results
  df$Variable <- f
  names(df)[names(df) == f] <- "feature_value"
  df
})

pdp_all_svm <- do.call(rbind, pdp_list_svm)

# Wykres zbiorczy 
base_size <- 10

ggplot(pdp_all_svm, aes(x = feature_value, y = .value)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ Variable, scales = "free_x", ncol = 4) +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Partial Dependence Plots – SVM (model własny)",
    subtitle = "Średni wpływ zmiennych na przewidywane P(upadłości)",
    x        = "Wartość zmiennej finansowej",
    y        = "Średnie przewidywane prawdopodobieństwo upadłości"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    strip.text    = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

#### Feature Importance – SVM (model własny) ----



imp_svm <- iml::FeatureImp$new(
  predictor_svm,
  loss = "ce",
  n.repetitions = 50
)

imp_data_svm <- imp_svm$results
imp_data_svm <- imp_data_svm[order(imp_data_svm$importance, decreasing = TRUE), ]

base_size <- 10

ggplot(imp_data_svm,
       aes(x = reorder(feature, importance),
           y = importance)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Feature Importance – SVM (model własny)",
    subtitle = "Permutacyjna ważność zmiennych (loss: cross-entropy)",
    x        = "Zmienna finansowa",
    y        = "Ważność (spadek jakości po permutacji)"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )
#### Feature Importance – SVM (model własny, loss = 1 - accuracy) ----

vars_svm <- model_vars$Wlasny

predict_svm_prob <- function(object, newdata, ...) {
  p <- predict(
    object,
    newdata = newdata[, vars_svm, drop = FALSE],
    probability = TRUE
  )
  probs <- attr(p, "probabilities")
  as.numeric(probs[, "1"])
}

predictor_svm_fi <- iml::Predictor$new(
  model = svm_wlasny,
  data  = as.data.frame(train_svm[, vars_svm, drop = FALSE]),
  y     = factor(train_svm$class, levels = c("0", "1")),
  predict.function = predict_svm_prob
)

set.seed(20)
imp_svm_acc <- iml::FeatureImp$new(
  predictor_svm_fi,
  loss = loss_misclass,
  n.repetitions = 50
)

imp_svm_df <- imp_svm_acc$results
imp_svm_df <- imp_svm_df[order(imp_svm_df$importance, decreasing = TRUE), ]

ggplot(imp_svm_df,
       aes(x = reorder(feature, importance),
           y = importance)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Feature Importance – SVM (model własny)",
    subtitle = "Permutacyjna ważność zmiennych (loss: 1 - accuracy)",
    x        = "Zmienna finansowa",
    y        = "Spadek trafności po permutacji"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )


# 21. Sieć neuronowa – MLP – kod ----
#install.packages("nnet")
library(nnet)
library(caret)
library(pROC)

train_mlp <- train
test_mlp  <- test
train_mlp$class <- as.factor(train_mlp$class)
test_mlp$class  <- as.factor(test_mlp$class)

for (model_name in names(model_vars)) {
  vars <- model_vars[[model_name]]
  formula_text <- paste("class ~", paste(vars, collapse = " + "))
  formula_obj <- as.formula(formula_text)
  model <- nnet(
    formula = formula_obj,
    data = train_mlp,
    size = 5,
    decay = 0.1,
    maxit = 200,
    trace = FALSE
  )
  pred_probs <- predict(model, newdata = test_mlp, type = "raw")
  pred_classes <- ifelse(pred_probs > 0.5, "1", "0")
  pred_classes <- factor(pred_classes, levels = c("0", "1"))
  true_classes <- factor(test_mlp$class, levels = c("0", "1"))
  confusion <- confusionMatrix(pred_classes, true_classes, positive = "1")
  roc_obj <- roc(true_classes, pred_probs)
  cat("\n==============================\n")
  cat("Model:", model_name, "\n")
  print(confusion)
  cat("AUC:", round(auc(roc_obj), 4), "\n")
}
#zwraca komunikat ostrzegawczy, ale wszystko jest ok

# 21b. Sieć neuronowa – MLP – XAI ----
#### SHAP – Sieć neuronowa (wariant Mączyńska) ----

# Trenowanie MLP tylko dla wariantu Mączyńska
set.seed(20)
vars_m <- model_vars$Maczynska
formula_m <- as.formula(paste("class ~", paste(vars_m, collapse = " + ")))

set.seed(20)
mlp_maczynska <- nnet::nnet(
  formula = formula_m,
  data    = train_mlp,
  size    = 5,
  decay   = 0.1,
  maxit   = 200,
  trace   = FALSE
)

# Dane wejściowe do SHAP
X_m <- as.data.frame(train_mlp[, vars_m, drop = FALSE])

# Funkcja predykcji: zwraca P(klasa = "1")
predict_mlp_m <- function(object, newdata, ...) {
  new_x <- newdata[, vars_m, drop = FALSE]
  as.numeric(predict(object, newdata = new_x, type = "raw"))
}

# Globalny SHAP z fastshap

shap_m_mlp <- fastshap::explain(
  object       = mlp_maczynska,
  X            = X_m,
  pred_wrapper = predict_mlp_m,
  nsim         = 100,
  parallel     = FALSE
)

# Dane do wykresów
shap_long_m_mlp <- data.frame(
  Variable = rep(colnames(shap_m_mlp), each = nrow(shap_m_mlp)),
  SHAP     = as.vector(as.matrix(shap_m_mlp))
)

# Ranking wg średniego SHAP
shap_imp_m_mlp <- data.frame(
  Variable    = colnames(shap_m_mlp),
  MeanAbsSHAP = colMeans(abs(shap_m_mlp), na.rm = TRUE)
)
shap_imp_m_mlp <- shap_imp_m_mlp[order(-shap_imp_m_mlp$MeanAbsSHAP), ]

shap_long_m_mlp$Variable <- factor(
  shap_long_m_mlp$Variable,
  levels = shap_imp_m_mlp$Variable
)

base_size <- 10

# Globalny SHAP summary – MLP (Mączyńska)
ggplot(shap_long_m_mlp, aes(x = SHAP, y = Variable)) +
  geom_boxplot(width = 0.5, outlier.size = 1.8) +
  geom_vline(xintercept = 0, linewidth = 0.4, linetype = "dashed") +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Globalny SHAP – Sieć neuronowa (model Mączyńskiej)",
    subtitle = "Rozkład wpływu zmiennych na przewidywane P(upadłości)",
    x        = "Wartość SHAP (zmiana przewidywanego prawdopodobieństwa)",
    y        = "Zmienna"
  ) +
  theme(
    plot.title      = element_text(face = "bold", hjust = 0.5),
    plot.subtitle   = element_text(hjust = 0.5),
    axis.title      = element_text(face = "bold"),
    axis.text       = element_text(color = "#333333"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank()
  )

# Ranking zmiennych wg średniego SHAP – MLP (Mączyńska)
ggplot(shap_imp_m_mlp,
       aes(x = reorder(Variable, MeanAbsSHAP),
           y = MeanAbsSHAP)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Ranking zmiennych wg średniego SHAP – Sieć neuronowa (model Mączyńskiej)",
    subtitle = "Wyższa wartość = większy średni wpływ na P(upadłości)",
    x        = "Zmienna",
    y        = "Średnia wartość bezwzględna SHAP"
  ) +
  theme(
    plot.title      = element_text(face = "bold", hjust = 0.5),
    plot.subtitle   = element_text(hjust = 0.5),
    axis.title.x    = element_text(face = "bold"),
    axis.title.y    = element_text(face = "bold"),
    axis.text       = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )
#### PDP – Sieć neuronowa (model Mączyńskiej) ----

#library(iml)
#library(ggplot2)

vars_m <- model_vars$Maczynska
X_m    <- as.data.frame(train_mlp[, vars_m, drop = FALSE])
y_m    <- train_mlp$class

# Funkcja predykcji
predict_mlp_m <- function(object, newdata, ...) {
  new_x <- newdata[, vars_m, drop = FALSE]
  as.numeric(predict(object, newdata = new_x, type = "raw"))
}

# Obiekt Predictor dla iml
predictor_mlp_m <- iml::Predictor$new(
  model = mlp_maczynska,
  data  = X_m,
  y     = y_m,
  predict.function = predict_mlp_m
)

# PDP dla wszystkich zmiennych modelu Mączyńskiej
pdp_list_m <- lapply(vars_m, function(f) {
  fe <- iml::FeatureEffect$new(
    predictor_mlp_m,
    feature   = f,
    method    = "pdp",
    grid.size = 25
  )
  df <- fe$results
  df$Variable <- f
  names(df)[names(df) == f] <- "feature_value"
  df
})

pdp_all_m <- do.call(rbind, pdp_list_m)


base_size <- 10

ggplot(pdp_all_m, aes(x = feature_value, y = .value)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ Variable, scales = "free_x", ncol = 2) +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Partial Dependence Plots – Sieć neuronowa (model Mączyńskiej)",
    subtitle = "Średni wpływ zmiennych na przewidywane P(upadłości)",
    x        = "Wartość zmiennej finansowej",
    y        = "Średnie przewidywane prawdopodobieństwo upadłości"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    strip.text    = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
#### Feature Importance – Sieć neuronowa (model Mączyńskiej) ----
predictor_mlp_fi <- iml::Predictor$new(
  model = mlp_maczynska,
  data  = as.data.frame(train_mlp[, vars_m, drop = FALSE]),
  y     = factor(train_mlp$class, levels = c("0", "1")),
  predict.function = predict_mlp_m
)

imp_mlp <- iml::FeatureImp$new(
  predictor_mlp_fi,
  loss = "ce",
  n.repetitions = 50
)

imp_data_mlp <- imp_mlp$results
imp_data_mlp <- imp_data_mlp[order(imp_data_mlp$importance, decreasing = TRUE), ]

base_size <- 10

ggplot(imp_data_mlp,
       aes(x = reorder(feature, importance),
           y = importance)) +
  geom_col(width = 0.6) +          # bez koloru -> domyślna szarość, jak wcześniej
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Feature Importance – Sieć neuronowa (model Mączyńskiej)",
    subtitle = "Permutacyjna ważność zmiennych (loss: cross-entropy)",
    x        = "Zmienna finansowa",
    y        = "Ważność (spadek jakości po permutacji)"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )

#### Wspólna funkcja straty do Feature Importance (dla wszystkich modeli) ----
loss_misclass <- function(y, yhat) {
  y_num <- ifelse(y == "1", 1, 0)
  pred_class <- ifelse(yhat >= 0.5, 1, 0)
  1 - mean(pred_class == y_num)
}

vars_m <- model_vars$Maczynska

predict_mlp_m <- function(object, newdata, ...) {
  new_x <- newdata[, vars_m, drop = FALSE]
  as.numeric(predict(object, newdata = new_x, type = "raw"))
}

predictor_mlp_fi <- iml::Predictor$new(
  model = mlp_maczynska,
  data  = as.data.frame(train_mlp[, vars_m, drop = FALSE]),
  y     = factor(train_mlp$class, levels = c("0", "1")),
  predict.function = predict_mlp_m
)

imp_mlp_acc <- iml::FeatureImp$new(
  predictor_mlp_fi,
  loss = loss_misclass,
  n.repetitions = 50
)

imp_mlp_df <- imp_mlp_acc$results
imp_mlp_df <- imp_mlp_df[order(imp_mlp_df$importance, decreasing = TRUE), ]

ggplot(imp_mlp_df,
       aes(x = reorder(feature, importance),
           y = importance)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Feature Importance – Sieć neuronowa (model Mączyńskiej)",
    subtitle = "Permutacyjna ważność zmiennych (loss: 1 - accuracy)",
    x        = "Zmienna finansowa",
    y        = "Spadek trafności po permutacji"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )

#### Feature Importance – Elastic Net (model własny, loss = 1 - accuracy) ----

full_vars_en <- en_results[["Wlasny"]]$vars

predict_en_prob <- function(object, newdata, ...) {
  new_x <- as.matrix(newdata[, full_vars_en, drop = FALSE])
  as.numeric(predict(
    object,
    newx = new_x,
    s = "lambda.min",
    type = "response"
  ))
}

predictor_en_fi <- iml::Predictor$new(
  model = en_results[["Wlasny"]]$model,
  data  = as.data.frame(train_glm[, full_vars_en, drop = FALSE]),
  y     = factor(train_glm$class, levels = c(0, 1)),
  predict.function = predict_en_prob
)

set.seed(123)
imp_en_acc <- iml::FeatureImp$new(
  predictor_en_fi,
  loss = loss_misclass,
  n.repetitions = 50
)

imp_en_df <- imp_en_acc$results
imp_en_df <- imp_en_df[order(imp_en_df$importance, decreasing = TRUE), ]

base_size <- 10

ggplot(imp_en_df,
       aes(x = reorder(feature, importance),
           y = importance)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Feature Importance – Elastic Net (model własny)",
    subtitle = "Permutacyjna ważność zmiennych (loss: 1 - accuracy)",
    x        = "Zmienna finansowa",
    y        = "Spadek trafności po permutacji"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )
####Feature Importance – Elastic Net (model własny, loss = 1 - accuracy) ----

#library(iml)
#library(ggplot2)

# Dane
full_vars_en <- en_results[["Wlasny"]]$vars
X_en <- as.data.frame(train_glm[, full_vars_en, drop = FALSE])
y_en <- factor(train_glm$class, levels = c(0, 1))

# 2. Spłaszczony model na podstawie cv.glmnet (lambda.min)
en_cv <- en_results[["Wlasny"]]$model
beta_all <- as.matrix(coef(en_cv, s = "lambda.min"))

intercept_en <- as.numeric(beta_all[1, ])
beta_en      <- as.numeric(beta_all[-1, ])
names(beta_en) <- rownames(beta_all)[-1]

# upewniam się, że kolejność współczynników odpowiada kolumnom X_en
beta_en <- beta_en[colnames(X_en)]

en_flat <- list(
  intercept = intercept_en,
  beta      = beta_en
)

# 3. Funkcja predykcji dla spłaszczonego modelu
predict_en_flat <- function(object, newdata, ...) {
  X <- as.matrix(newdata[, names(object$beta), drop = FALSE])
  eta <- as.numeric(object$intercept + X %*% object$beta)
  1 / (1 + exp(-eta))  # P(upadłości)
}

# 4. Predictor + FeatureImp z loss_misclass
predictor_en_fi <- iml::Predictor$new(
  model = en_flat,
  data  = X_en,
  y     = y_en,
  predict.function = predict_en_flat
)


imp_en_acc <- iml::FeatureImp$new(
  predictor_en_fi,
  loss = loss_misclass,   # 1 - accuracy
  n.repetitions = 50
)

imp_en_df <- imp_en_acc$results
imp_en_df <- imp_en_df[order(imp_en_df$importance, decreasing = TRUE), ]

base_size <- 10

ggplot(imp_en_df,
       aes(x = reorder(feature, importance),
           y = importance)) +
  geom_col(width = 0.6) +
  coord_flip() +
  theme_minimal(base_size = base_size) +
  labs(
    title    = "Feature Importance – Elastic Net (model własny)",
    subtitle = "Permutacyjna ważność zmiennych (loss: 1 - accuracy)",
    x        = "Zmienna finansowa",
    y        = "Spadek trafności po permutacji"
  ) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title    = element_text(face = "bold"),
    axis.text     = element_text(color = "#333333"),
    panel.grid.minor = element_blank()
  )
