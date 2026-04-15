# The Political Economy of Housing Wealth Transfer

이 저장소는 한국의 주거 자산 이전과 재분배 선호에 관한 연구의 분석 코드와 재현 데이터를 담고 있습니다.

## 포함 파일
- `SSK2025_P1202.R`: 주요 통계 분석 및 그래프 생성 R 스크립트

## 실행 방법
1. R 또는 RStudio를 실행합니다.
2. 필요한 패키지(`lavaan`, `dplyr` 등)를 설치합니다.
3. `SSK2025_P1202.R` 파일을 실행하여 분석 결과를 재현합니다.

setwd("F://STAT_DATA/SSK/")

rm(list = ls( ))   
   
library(tidyverse)
library(poliscidata)
library(stargazer)
library(interactions)


library(lavaan)
library(psych)

library(MASS)
detach("package:MASS", unload = TRUE)

# Load the readxl package
library(readxl)

# Read the Excel file
df <- read_excel("June2025_Identity.xlsx")

# Now 'df' contains your data from the Excel file
# You can view the first few rows using:
head(df)

# Or view the structure of the data:
str(df)

## sex #
df$Female <- ifelse(df$SQ1 == 2, 1, 0)


# 이번 대선에서 누구에게 투표하였는가## 
df$Q1_2 <- factor(df$Q1_2,
                  levels = c(1, 2, 3, 4),
                  labels = c("JM", "MS", "JS", "Others"))


df$JM <- ifelse(df$Q1_2 == 'JM', 1, 0)

# 변환된 Q1_2 변수의 요약 정보 확인
summary(df$Q1_2)

table(df$DQ1)
# 또는
table(df$Q1_2)

# 연령 SQ2_RE 변수를 팩터 형태로 변환 (영어 라벨 사용) ##
df$SQ2_2/10 -> df$Age.c
df$Age_group <- factor(df$SQ2_RE,
                    levels = c(1, 2, 3, 4, 5),
                    labels = c("20s", # 18세-29세
                               "30s",             # 30대
                               "40s",             # 40대
                               "50s",             # 50대
                               "60s_over"))   # 60대 이상

df$Age_group2 <- relevel(df$Age_group, ref = "50s")

freqC(df$Age_group2)

# 교육 #
df <- df %>%
  mutate(education = ifelse(DQ1 %in% c(1, 2, 3, 4), 0, 1))

df$DQ1 -> df$Education

#지역##
df$Region <- factor(df$SQ3_RE,
                 levels = c(1, 2, 3, 4, 5, 6, 7),
                 labels = c("Seoul",
                            "GI",
                            "CC", # 충청 추가
                            "TK", # 경북 추가
                            "PK", # 경남 추가
                            "Honam", # 전북/전남 추가
                            "KJ"))

print(summary(df$Region))

df <- df %>%
  mutate(GreaterSeoul = ifelse(SQ3_RE %in% c(1, 2), 1, 0))

## health ################
df$Health_Condition <- df$Q2

## 주거에 대한 부모님 지원##
df$Transfers <- 6 - df$Q76

freqC(df$Transfers)

## religion#
freqC(df$Q109)

df$religion <- case_when(
  df$Q109 == 1 ~ "No_religion",
  df$Q109 == 2 ~ "Buddhism",
  df$Q109 == 3 ~ "Christianity",
  df$Q109 == 4 ~ "Catholicism",
  df$Q109 == 5 ~ NA_character_,
  TRUE ~ NA_character_ # Handles any other values or NA in original Q109
)

freqC(df$religion)
df$religion2 <- factor(df$religion) 
df$Religion3 <- relevel(df$religion2, ref = "No_religion")

## 신뢰 ## 
df$Trust <- df$Q33
mean(df$Trust)


## 우리나라의 ‘자산’ 불평등은 심각하다#
df$Asset_Inequality <- 6 - df$Q87_1

## 우리나라의 ‘소득’ 불평등은 심각하다#
df$Income_Inequality <- 6 - df$Q87_2

df$Asset_Inequality + df$Income_Inequality -> df$Perceived_Inequality

#소득#
table(df$Q71)
df$Income <- df$Q71

#Asset#
table(df$Q72)
df$Asset <- df$Q72

# 선생님 가정의 현재 주거형태는 어떠합니까#
table(df$Q74)

df$Owner <- ifelse(df$Q73 == 1, 1, 0)
df$House_Owner <- ifelse(df$Q73 == 1 | df$Q73 == 2, 1, 0)

# 주관적계층인식 ##
table(df$Q81)
df$Class <- 6 - df$Q81
table(df$Q81_3)

## 이념 ##
table(df$Q99_1)
df$Id <- ifelse(df$Q99_1 == 11, NA, df$Q99_1 + 1)

## affordability ##
df$affordability <- ifelse(df$Q75 == 6, NA, df$Q75) 


# 복지선호도 ##
# 234 관련 큼
# q1: 정부는 실업자들에게 괜찮은 수준의 생계수준을 제공해야 한다.
# q2: 고소득층과 저소득층의 소득격차를 줄이는 일은 정부의 책임이다.
# q3: 고소득자가 내는 세금은 지금보다 더 높아야 한다.
# q4: 부의 사회적 양극화를 줄이기 위해서 정부가 적극적으로 나서야 한다
# q5: 복지 확대를 위해 증세를 해야 한다.
# q6: 복지 혜택은 자격과 조건에 상관없이 모든 국민에게 제공되어야 한다

df$unemployed <- 6 - df$Q87_3
df$govt_resp <- 6 - df$Q87_4
df$poor <- df$Q87_5
df$richtax <- 6 - df$Q87_6
df$govt <- 5 - df$Q43_3
df$raisetax <- 5 - df$Q43_4
df$universal <- 5 - df$Q43_5


# Young subsample 20-50###
df_2050 <- df %>%
  filter(Age_group %in% c("20s", "30s","40s","50s"))




# ============================================
# Perceived Inequality 두 항목 간 관계 분석
# ============================================

# 1. 기술통계
cat("=== 기술통계 ===\n")
psych::describe(df[, c("Asset_Inequality", "Income_Inequality", "Perceived_Inequality")])

# 2. 피어슨 상관관계
cat("\n=== 피어슨 상관관계 ===\n")
cor.test(df$Asset_Inequality, df$Income_Inequality, 
         method = "pearson", use = "complete.obs")

# 3. 교차표 (빈도 분포 확인)
cat("\n=== 교차표 ===\n")
table(df$Asset_Inequality, df$Income_Inequality)

# 4. Cronbach's alpha (내적 일관성)
cat("\n=== Cronbach's Alpha ===\n")
psych::alpha(df[, c("Asset_Inequality", "Income_Inequality")])

# 5. 산점도
plot(df$Asset_Inequality, df$Income_Inequality,
     xlab = "Asset Inequality", ylab = "Income Inequality",
     main = "Asset vs. Income Inequality Perception",
     pch = 19, col = rgb(0, 0, 1, 0.3))
abline(lm(Income_Inequality ~ Asset_Inequality, data = df), col = "red")

# ====================================================================
# 복지 지지도 구조방정식 모델 (Structural Equation Modeling)
# ====================================================================
library(semPlot)
library(lavaan)

library(tidyverse)

# ====================================================================
# 주 분석 모델: 2-매개 모델 (Perceived Inequality + Class)
# Trust는 매개변수가 아닌 통제변수로 포함 (R3 반영: 이론 집중)
# Transfer → (불평등 인식 완화 + 주관적 계급 상승) → 복지 지지 약화
# Trust는 모든 방정식에서 공변량으로 통제
# ====================================================================

sem_model <- '
  # ===================================
  # 1. 측정 모델 (Measurement Model)
  # ===================================
  welfare_attitude =~ unemployed + govt_resp + richtax
  
  # ===================================
  # 2. 구조 모델 (Structural Model)
  # ===================================
  
  # 2-1. 매개변수에 대한 회귀 경로 (Trust는 통제변수로 포함)
  Perceived_Inequality ~ a1*Transfers + c1*Female + c2*Id + c3*Education + 
                         c4*Income + c5*GreaterSeoul + c6*House_Owner + c7*Asset +
                         C8*Trust
  
  Class ~ a2*Transfers + c9*Female + c10*Id + c11*Education + 
          c12*Income + c13*GreaterSeoul + c14*House_Owner + c15*Asset +
          C16*Trust
  
  # 2-2. 종속변수(welfare_attitude)에 대한 회귀 경로 (Trust 통제)
  welfare_attitude ~ b1*Perceived_Inequality + b2*Class + d*Transfers +
                     c22*Female + c23*Id + c24*Education + c25*Income + 
                     c26*GreaterSeoul + c27*House_Owner + c28*Asset +
                     C29*Trust
  
  # ===================================
  # 3. 간접효과 정의 (Mediation Effects)
  # ===================================
  # Transfers → Perceived_Inequality → welfare_attitude
  indirect1 := a1 * b1
  
  # Transfers → Class → welfare_attitude
  indirect2 := a2 * b2
  
  # 총 간접효과
  total_indirect := indirect1 + indirect2
  
  # 직접효과
  direct := d
  
  # 총 효과
  total := direct + total_indirect
'

# ===================================
# 모델 추정
# ===================================
semfit <- sem(sem_model, data = df_2050, 
           missing = "fiml",        # 결측치 처리: Full Information Maximum Likelihood
           estimator = "MLR")       # 로버스트 추정: Maximum Likelihood Robust

# ===================================
# 결과 출력
# ===================================

# 1. 전체 모델 적합도
cat("\n========================================\n")
cat("모델 적합도 지수 (Model Fit Indices)\n")
cat("========================================\n")
fit_measures <- fitMeasures(semfit, c("chisq", "df", "pvalue", 
                                   "cfi", "tli", "rmsea", 
                                   "rmsea.ci.lower", "rmsea.ci.upper",
                                   "srmr"))
print(fit_measures)

# 적합도 해석 가이드
cat("\n[적합도 해석 기준]\n")
cat("CFI/TLI: ≥ 0.90 (acceptable), ≥ 0.95 (good)\n")
cat("RMSEA: ≤ 0.08 (acceptable), ≤ 0.05 (good)\n")
cat("SRMR: ≤ 0.08 (good)\n\n")

# 2. 모델 계수 요약 (표준화 계수 포함)
cat("\n========================================\n")
cat("모델 추정 결과 (Parameter Estimates)\n")
cat("========================================\n")
summary(semfit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)

# 3. 매개효과 분석 결과
cat("\n========================================\n")
cat("매개효과 분석 (Mediation Analysis)\n")
cat("========================================\n")
parameterEstimates(semfit, standardized = TRUE) %>%
  filter(label %in% c("indirect1", "indirect2", 
                      "total_indirect", "direct", "total")) %>%
  select(label, est, se, z, pvalue, ci.lower, ci.upper, std.all) %>%
  print()

# 4. R-squared 값
cat("\n========================================\n")
cat("설명력 (R-squared)\n")
cat("========================================\n")
inspect(semfit, "r2")

# ===================================
# 시각화
# ===================================

# 경로도 그리기 (표준화 계수)
cat("\n경로도를 생성합니다...\n")

semPaths(semfit, 
         what = "std",           # 표준화 계수 표시
         whatLabels = "std",     # 표준화 계수 라벨
         layout = "tree2",       # 레이아웃
         edge.label.cex = 0.8,   # 라벨 크기
         style = "lisrel",       # 스타일
         curve = 1,              # 곡선 정도
         rotation = 2,           # 회전
         sizeMan = 7,            # 관측변수 크기
         sizeLat = 10,           # 잠재변수 크기
         fade = FALSE,           # 유의하지 않은 경로 흐리게 하지 않음
         residuals = FALSE,      # 오차항 표시 안함
         intercepts = FALSE)     # 절편 표시 안함

# ===================================
# 추가 분석: 주요 경로 계수 정리
# ===================================

cat("\n========================================\n")
cat("주요 경로 계수 정리\n")
cat("========================================\n")

# 매개변수로의 경로 (a 경로)
cat("\n[독립변수 → 매개변수 경로]\n")
parameterEstimates(semfit, standardized = TRUE) %>%
  filter(label %in% c("a1", "a2")) %>%
  mutate(path = case_when(
    label == "a1" ~ "Transfers → Perceived_Inequality",
    label == "a2" ~ "Transfers → Class"
  )) %>%
  select(path, est, se, pvalue, std.all) %>%
  print()

# 매개변수에서 종속변수로의 경로 (b 경로)
cat("\n[매개변수 → 복지지지도 경로]\n")
parameterEstimates(semfit, standardized = TRUE) %>%
  filter(label %in% c("b1", "b2")) %>%
  mutate(path = case_when(
    label == "b1" ~ "Perceived_Inequality → welfare_attitude",
    label == "b2" ~ "Class → welfare_attitude"
  )) %>%
  select(path, est, se, pvalue, std.all) %>%
  print()

# 직접효과
cat("\n[직접효과]\n")
parameterEstimates(semfit, standardized = TRUE) %>%
  filter(label == "d") %>%
  mutate(path = "Transfers → welfare_attitude (direct)") %>%
  select(path, est, se, pvalue, std.all) %>%
  print()

cat("\n========================================\n")
cat("분석 완료!\n")
cat("========================================\n")






### 1. semPlot 패키지 로드 (이미 위에 로드되어 있지만, 다시 확인)
library(semPlot)

## 2. 기본 경로 다이어그램 시각화 (가장 일반적)
# 
semPaths(semfit, 
         what = "path",          # 경로만 표시 (what = "par"는 모든 모수 추정치 표시)
         whatLabels = "stand",   # 표준화된 계수 표시
         edge.label.cex = 0.8,   # 경로 라벨 폰트 크기
         layout = "tree",        # 레이아웃 스타일 (tree, spring, circle 등)
         intercepts = FALSE,     # 절편 표시 안 함
         residuals = FALSE,      # 잔차 표시 안 함
         rotation = 2,           # 다이어그램 회전 (0=시계방향 90도씩)
         style = "lisrel",       # 스타일 (lisrel, ram 등)
         mar = c(1, 1, 1, 1),    # 마진 설정
         title = TRUE,           # 제목 표시
         curve = 2)              # 곡선 경로 설정

## 3. 시각화 결과 저장 (선택 사항)
# pdf("sem_path_diagram.pdf", width = 10, height = 7)
# semPaths(semfit, 
#          what = "path", whatLabels = "stand", 
#          edge.label.cex = 0.8, layout = "tree", rotation = 2, 
#          intercepts = FALSE, residuals = FALSE, curve = 2)
# dev.off()


# ----------------------------------------------------------------------
# 1. Appendix A.1. Descriptive Statistics of Variables
# ----------------------------------------------------------------------



# ----------------------------------------------------------------------
# 1. 필요한 패키지 로드 및 변수 목록 정의 (기존 코드 유지)
# ----------------------------------------------------------------------
library(tidyverse)
library(psych)
library(stargazer)

# 분석에 사용된 모든 핵심 변수 정의 (기존 목록 유지)
analysis_vars <- c(
  # 주요 변수
  "Transfers",            # 부모 지원 (독립변수)
  "Perceived_Inequality", # 인지된 불평등 (매개변수)
  "Class",                # 주관적 계층 인식 (매개변수)
  # Trust는 주 모델에서 제거되었으나 기술통계/상관관계표에는 유지 (투명성)
  "Trust",                # 대인 신뢰 (참고용)
  # 복지 태도 측정 항목 (잠재 변수 구성)
  "unemployed",           # 실업자 생계 지원
  "govt_resp",            # 소득 격차 정부 책임
  "richtax",              # 고소득자 증세
  # 통제 변수 
  "Female",               # 성별 (1=여성)
  "Id",                   # 이념
  "Education",            # 교육 수준 (원래 DQ1 사용)
  "Income",               # 소득 수준
  "Asset",                # 자산 수준
  "GreaterSeoul",         # 거주 지역 (1=수도권)
  "House_Owner"           # 주거 형태 (1=자가, 전세 포함)
)

# 기술 통계량을 계산할 데이터프레임 (20-50세 샘플)
# 모든 변수가 숫자로 계산될 수 있도록 as.data.frame() 사용
data_for_desc <- df_2050 %>%
  select(all_of(analysis_vars)) %>%
  as.data.frame()

# ----------------------------------------------------------------------
# 2. 기술 통계량 계산 함수 정의 및 적용 (Robust Calculation)
# ----------------------------------------------------------------------
# 필요한 7가지 통계량을 계산하는 헬퍼 함수 정의
calculate_descriptives <- function(x) {
  x_num <- as.numeric(x)
  
  c(
    N = sum(!is.na(x_num)),
    Mean = mean(x_num, na.rm = TRUE),
    'Std. Dev.' = sd(x_num, na.rm = TRUE),
    Min = min(x_num, na.rm = TRUE),
    Max = max(x_num, na.rm = TRUE),
    Skewness = psych::skew(x_num, na.rm = TRUE),
    Kurtosis = psych::kurtosi(x_num, na.rm = TRUE)
  )
}

desc_results_list <- sapply(data_for_desc, calculate_descriptives)

# 결과를 데이터프레임으로 변환
desc_summary <- t(desc_results_list) %>%
  as.data.frame() %>%
  rownames_to_column(var = "Variable") # 변수명을 새로운 칼럼으로 만듦


# ----------------------------------------------------------------------
# 3. Tidyverse를 이용한 Mean 값 조건부 포맷팅 (오류 해결 핵심)
# ----------------------------------------------------------------------

binary_vars <- c("Transfers", "Female", "GreaterSeoul", "House_Owner")

desc_summary_formatted <- desc_summary %>%
  mutate(
    # 1. Mean 칼럼 포맷팅
    Mean = case_when(
      # 변수가 이분형 변수 목록에 있을 때: 포맷팅된 문자열로 변환
      Variable %in% binary_vars ~ sprintf("%.3f (%.1f%%)", Mean, Mean * 100),
      # 나머지 변수들: 소수점 셋째 자리까지 반올림
      TRUE ~ as.character(round(Mean, 3))
    ),
    # 2. 나머지 칼럼 반올림
    across(
      .cols = c('Std. Dev.', Min, Max, Skewness, Kurtosis),
      .fns = ~ round(., 3)
    )
  )

# ----------------------------------------------------------------------
# 4. 최종 정리 및 출력
# ----------------------------------------------------------------------

# 변수명을 더 읽기 쉬운 라벨로 변경
var_labels <- c(
  "Transfers" = "Parental Housing Support (1=Yes)",
  "Perceived_Inequality" = "Perceived Inequality (Composite)",
  "Class" = "Subjective Class Status (Scale 1–5)",
  "Trust" = "Interpersonal Trust (Scale 0–10)",
  "unemployed" = "Welfare: Unemployed Support (Scale 1–5)",
  "govt_resp" = "Welfare: Gov't Responsibility (Scale 1–5)",
  "richtax" = "Welfare: Tax the Rich (Scale 1–5)",
  "Female" = "Female (1=Yes)",
  "Id" = "Political Ideology (Scale 1–10)",
  "Education" = "Education (Scale 1–7)",
  "Income" = "Household Income (Scale 1–10)",
  "Asset" = "Household Asset (Scale 1–10)",
  "GreaterSeoul" = "Greater Seoul Area (1=Yes)",
  "House_Owner" = "Home Owner/Tenant (1=Yes)"
)

# Variable 칼럼을 논문 라벨로 변경
desc_summary_formatted$Variable <- var_labels[desc_summary_formatted$Variable]

# 'Variable' 칼럼을 인덱스(행 이름)로 지정하고 칼럼 삭제
desc_summary_final <- desc_summary_formatted %>%
  column_to_rownames(var = "Variable")


# 최종 결과 출력
cat("\n\n=======================================================\n")
cat("          Appendix A.1. Descriptive Statistics of Variables          \n")
cat("=======================================================\n")

print(desc_summary_final)




# ----------------------------------------------------------------------
##Appendix A.2. Overall Correlation Matrix
# ----------------------------------------------------------------------
library(tidyverse)
library(psych)
library(stargazer)

# 분석에 사용된 모든 핵심 변수 정의 (기존 목록 유지)
analysis_vars <- c(
  # 주요 변수
  "Transfers",            # 부모 지원 (독립변수)
  "Perceived_Inequality", # 인지된 불평등 (매개변수)
  "Class",                # 주관적 계층 인식 (매개변수)
  "Trust",                # 대인 신뢰 (매개변수)
  # 복지 태도 측정 항목 (잠재 변수 구성) - 복지 태도는 잠재변수이므로, 
  # 여기서는 잠재변수를 구성하는 항목 대신 잠재변수 자체의 지수화된 값이나 
  # 측정항목을 포함할 수 있습니다. 여기서는 잠재변수 대신 주요 측정항목 3개를 포함합니다.
  "unemployed",
  "govt_resp",
  "richtax",
  # 통제 변수 
  "Female",               # 성별 (1=여성)
  "Id",                   # 이념
  "Education",            # 교육 수준 (원래 DQ1 사용)
  "Income",               # 소득 수준
  "Asset",                # 자산 수준
  "GreaterSeoul",         # 거주 지역 (1=수도권)
  "House_Owner"           # 주거 형태 (1=자가, 전세 포함)
)

# 상관관계를 계산할 데이터셋 준비
# R은 기본적으로 숫자형 데이터에 대해서만 상관관계를 계산합니다.
data_for_cor <- df_2050 %>%
  select(all_of(analysis_vars)) %>%
  # 모든 변수를 숫자형으로 명시적 변환 (NA를 생성할 수 있는 팩터 주의)
  mutate(across(everything(), as.numeric)) %>%
  as.data.frame()


# ----------------------------------------------------------------------
# 2. 상관관계 행렬 계산
# ----------------------------------------------------------------------

# Pairwise complete observations (쌍별 완전 관측치)를 사용하여 상관관계 계산
# 결측치가 있는 행 전체를 제거하는 것보다 더 많은 정보를 사용함
cor_matrix <- cor(data_for_cor, use = "pairwise.complete.obs")

# ----------------------------------------------------------------------
# 3. 최종 표 형식으로 포맷팅 및 출력
# ----------------------------------------------------------------------

# 소수점 셋째 자리까지 반올림
cor_matrix_rounded <- round(cor_matrix, 3)

# 변수명을 라벨로 변경 (표의 가독성 향상)
var_labels <- c(
  "Transfers" = "H1. Support",
  "Perceived_Inequality" = "H2. Ineq.",
  "Class" = "H3. Class",
  "Trust" = "H4. Trust",
  "unemployed" = "W5. Unemp.",
  "govt_resp" = "W6. Gov't",
  "richtax" = "W7. Tax",
  "Female" = "C1. Female",
  "Id" = "C2. Ideology",
  "Education" = "C3. Education",
  "Income" = "C4. Income",
  "Asset" = "C5. Asset",
  "GreaterSeoul" = "C6. Seoul",
  "House_Owner" = "C7. Owner"
)

# 행 이름과 열 이름을 간결한 라벨로 변경
rownames(cor_matrix_rounded) <- var_labels[rownames(cor_matrix_rounded)]
colnames(cor_matrix_rounded) <- var_labels[colnames(cor_matrix_rounded)]


# 최종 결과 출력
cat("\n\n=======================================================\n")
cat("          Appendix A.2. Overall Correlation Matrix          \n")
cat("=======================================================\n")

# 데이터프레임으로 변환하여 출력 (깔끔한 테이블 형식)
print(as.data.frame(cor_matrix_rounded))

# ----------------------------------------------------------------------
# 💡 참고: 학술적 보고를 위한 추가 옵션 (선택 사항)
# ----------------------------------------------------------------------

# 1. p-value와 함께 출력 (더 상세한 부록에 유용)
cat("\n\n=======================================================\n")
cat("    Appendix A.2. Correlation Matrix with p-values (psych::corr.test)    \n")
cat("=======================================================\n")
# corr.test는 상관계수(r), p-value(p), 표본 크기(n)를 함께 제공합니다.
cor_test_results <- psych::corr.test(data_for_cor, use = "pairwise", method = "pearson", adjust = "none")

# 상관계수 행렬만 출력
cor_r <- round(cor_test_results$r, 3)
rownames(cor_r) <- var_labels[rownames(cor_r)]
colnames(cor_r) <- var_labels[colnames(cor_r)]
print(as.data.frame(cor_r))

# p-value 행렬 (유의성 확인용)
# print(round(cor_test_results$p, 3))




#######



# ----------------------------------------------------------------------
# 1. 필요한 패키지 로드 및 데이터 준비
# ----------------------------------------------------------------------
library(tidyverse)
library(psych)

# 분석에 사용된 변수 정의 (이전 단계에서 사용된 목록)
analysis_vars <- c(
  "Transfers", "Perceived_Inequality", "Class", "Trust", 
  "unemployed", "govt_resp", "richtax", 
  "Female", "Id", "Education", "Income", "Asset", "GreaterSeoul", "House_Owner"
)

# 상관관계를 계산할 데이터셋 준비 (숫자형으로 변환)
data_for_cor <- df_2050 %>%
  select(all_of(analysis_vars)) %>%
  mutate(across(everything(), as.numeric)) %>%
  as.data.frame()

# 변수 라벨 (가독성 향상을 위해 사용된 간결한 라벨)
var_labels <- c(
  "Transfers" = "H1. Support", "Perceived_Inequality" = "H2. Ineq.", 
  "Class" = "H3. Class", "Trust" = "H4. Trust",
  "unemployed" = "W5. Unemp.", "govt_resp" = "W6. Gov't", "richtax" = "W7. Tax",
  "Female" = "C1. Female", "Id" = "C2. Ideology", "Education" = "C3. Education",
  "Income" = "C4. Income", "Asset" = "C5. Asset", "GreaterSeoul" = "C6. Seoul",
  "House_Owner" = "C7. Owner"
)

# ----------------------------------------------------------------------
# 2. 상관관계 및 p-value 계산
# ----------------------------------------------------------------------

# pairwise.complete.obs 사용
cor_test_results <- psych::corr.test(data_for_cor, use = "pairwise", method = "pearson", adjust = "none")

cor_r <- cor_test_results$r
cor_p <- cor_test_results$p

# ----------------------------------------------------------------------
# 3. 유의 수준 별표 함수 및 행렬 포맷팅 (*** Base R ifelse를 이용한 수정 ***)
# ----------------------------------------------------------------------

# p-value에 따라 별표를 붙이는 함수 (Base R ifelse 사용)
format_p_stars <- function(p) {
  # NA를 최우선으로 처리하고, 그 다음 유의 수준을 체크합니다.
  stars <- ifelse(is.na(p), "", 
                  ifelse(p < 0.001, "***", 
                         ifelse(p < 0.01, "**", 
                                ifelse(p < 0.05, "*", ""))))
  return(stars)
}

# 1. 상관계수를 소수점 셋째 자리까지 문자열로 변환
# p-value가 NA인 경우에도 상관계수는 NA로 남아있으므로, NA를 " "로 변환하여 에러 방지
cor_r_char <- apply(cor_r, 2, function(x) ifelse(is.na(x), " ", sprintf("%.3f", x)))

# 2. p-value에 따라 별표 추가
# format_p_stars가 벡터화된 연산을 지원하므로 오류 없이 행렬에 적용 가능
cor_r_with_stars <- matrix(paste0(cor_r_char, format_p_stars(cor_p)), 
                           nrow = nrow(cor_r), ncol = ncol(cor_r), 
                           dimnames = dimnames(cor_r))

# 3. 하삼각 행렬 마스킹
# 대각선과 상삼각 행렬 부분은 공백으로 처리
cor_final_matrix <- cor_r_with_stars
cor_final_matrix[upper.tri(cor_final_matrix, diag = TRUE)] <- ""

# ----------------------------------------------------------------------
# 4. 최종 표 정리 및 출력
# ----------------------------------------------------------------------

# 행/열 이름을 간결한 라벨로 변경
rownames(cor_final_matrix) <- var_labels[rownames(cor_final_matrix)]
colnames(cor_final_matrix) <- var_labels[colnames(cor_final_matrix)]

# 최종 결과를 데이터프레임으로 변환
cor_final_df <- as.data.frame(cor_final_matrix)

# 최종 결과 출력
cat("\n\n=================================================================\n")
cat("          Appendix A.2. Correlation Matrix (Lower Triangle with Significance Stars)          \n")
cat("=================================================================\n")

print(cor_final_df)

cat("\n\n-----------------------------------------------------------------\n")
cat("Note on Significance:\n")
cat("*** p < 0.001, ** p < 0.01, * p < 0.05\n")
cat("-----------------------------------------------------------------\n")




# ----------------------------------------------------------------------
# 1. CFA 모델 정의 및 실행
# ----------------------------------------------------------------------

# 필요한 패키지 로드 (기존 코드에서 lavaan과 psych 로드됨)
library(lavaan)
library(psych)
library(tidyverse)
# library(stargazer) # stargazer는 CFA 결과 표에 적합하지 않을 수 있으므로 tidyverse를 주로 사용

# 분석에 사용할 데이터셋 (20-50세 샘플)
# SEM 모델에서 'fiml' 처리를 사용했으므로, 여기서는 결측치를 그대로 둡니다.
data_cfa <- df_2050

# 복지 태도(Welfare Attitude) 잠재 변수 측정 모델 정의
cfa_model <- '
    # 잠재 변수(welfare_attitude)는 세 개의 관측 변수에 의해 측정됨
    welfare_attitude =~ unemployed + govt_resp + richtax
'

# CFA 모델 추정
# SEM 모델과 동일하게 FIML과 MLR 추정법 사용
cfa_fit <- cfa(cfa_model, data = data_cfa, 
               missing = "fiml", 
               estimator = "MLR")

# ----------------------------------------------------------------------
# 2. CFA 모델 결과 정리
# ----------------------------------------------------------------------

# 2-1. 모델 적합도 지수 (Model Fit Indices)

cfa_fit_measures <- fitMeasures(cfa_fit, c("chisq", "df", "pvalue", 
                                           "cfi", "tli", "rmsea", 
                                           "rmsea.ci.lower", "rmsea.ci.upper",
                                           "srmr"))

fit_df <- data.frame(
  Index = names(cfa_fit_measures),
  Value = round(cfa_fit_measures, 3)
)

# 2-2. 요인 부하량 및 통계량 (Factor Loadings)

# standardized = TRUE로 표준화 계수를 포함한 전체 추정 결과를 가져옴
params <- parameterEstimates(cfa_fit, standardized = TRUE)

# 잠재 변수(Latent Variable)와 관측 변수(Observed Variable)의 관계(op == "=~")만 필터링
loadings_df <- params %>%
  filter(op == "=~") %>%
  select(lhs, op, rhs, est, se, z, pvalue, ci.lower, ci.upper, std.all) %>%
  mutate(across(c(est, se, z, pvalue, ci.lower, ci.upper, std.all), ~ round(., 3))) %>%
  rename(
    Latent_Variable = lhs,
    Indicator = rhs,
    Unstd_Est = est,
    Std_Est = std.all,
    P_Value = pvalue
  ) %>%
  select(Latent_Variable, Indicator, Unstd_Est, Std_Est, se, z, P_Value)


# ----------------------------------------------------------------------
# 3. 신뢰도 (Reliability) 및 타당도 (Validity) 계산
# ----------------------------------------------------------------------

# psych 패키지의 reliability 함수를 사용하여 CR과 AVE를 계산합니다.
# lavaan.irt (lavaan 기반) 대신 psych의 함수를 사용하는 것이 일반적입니다.

# 잠재 변수 이름
lv_name <- "welfare_attitude"

# 잠재 변수 구성 항목의 표준화된 요인 부하량 추출
std_loadings <- loadings_df$Std_Est[loadings_df$Latent_Variable == lv_name]

# 측정 오차 분산 (Error Variance)
# 1 - (표준화 요인 부하량)^2
error_variances <- 1 - std_loadings^2 

# 3-1. 합성 신뢰도 (Composite Reliability, CR) 계산
# CR = (Sum of std. Loadings)^2 / [(Sum of std. Loadings)^2 + Sum of Error Variances]
sum_loadings <- sum(std_loadings)
sum_error_vars <- sum(error_variances)
cr_value <- (sum_loadings^2) / ((sum_loadings^2) + sum_error_vars)

# 3-2. 평균 분산 추출 (Average Variance Extracted, AVE) 계산
# AVE = Sum of (std. Loadings)^2 / Number of Indicators
sum_sq_loadings <- sum(std_loadings^2)
num_indicators <- length(std_loadings)
ave_value <- sum_sq_loadings / num_indicators

reliability_df <- data.frame(
  Measure = c("Composite Reliability (CR)", "Average Variance Extracted (AVE)"),
  Value = round(c(cr_value, ave_value), 3),
  Threshold = c(">= 0.70", ">= 0.50"),
  Result = c(
    ifelse(cr_value >= 0.70, "Acceptable", "Needs Caution"),
    ifelse(ave_value >= 0.50, "Acceptable", "Needs Caution")
  )
)


# ----------------------------------------------------------------------
# 4. 최종 출력
# ----------------------------------------------------------------------

cat("\n\n=================================================================\n")
cat("          Appendix A.3. Confirmatory Factor Analysis (CFA) Details for Welfare Attitude          \n")
cat("=================================================================\n")

# A. 모델 적합도 출력
cat("\n[A. Model Fit Indices]\n")
print(fit_df)

# B. 요인 부하량 출력
cat("\n[B. Factor Loadings]\n")
print(loadings_df)

# C. 신뢰도 및 타당도 요약 출력
cat("\n[C. Reliability and Convergent Validity]\n")
print(reliability_df)

cat("\n\n-----------------------------------------------------------------\n")
cat("Interpretation Guidance:\n")
cat("1. Factor Loadings (Std_Est) should be > 0.5 (ideally > 0.7).\n")
cat("2. CR should be >= 0.70.\n")
cat("3. AVE should be >= 0.50.\n")
cat("-----------------------------------------------------------------\n")







############ 구조모형정리 #######



# ----------------------------------------------------------------------
# 1. 필요한 패키지 로드 및 데이터 준비
# ----------------------------------------------------------------------
library(lavaan)
library(tidyverse)

# 주의: 이 코드는 'sem_fit' 객체가 이미 메모리에 로드되어 있다고 가정합니다.
# 만약 세션이 초기화되었다면, 분석의 첫 번째 단계에서 실행했던
# SEM 모델 정의 및 추정 코드를 먼저 다시 실행해야 합니다.

# sem_model 정의 (예시: 실제 사용된 모델 코드를 참조하세요)
# sem_model <- '... (중략) ...'
# sem_fit <- sem(sem_model, data = df_2050, missing = "fiml", estimator = "MLR")
# ----------------------------------------------------------------------


# ----------------------------------------------------------------------
# 2. 구조 모델 결과 정리
# ----------------------------------------------------------------------

# 2-1. 모델 적합도 지수 (Model Fit Indices)

sem_fit_measures <- fitMeasures(sem_fit, c("chisq", "df", "pvalue", 
                                           "cfi", "tli", "rmsea", 
                                           "rmsea.ci.lower", "rmsea.ci.upper",
                                           "srmr"))

fit_df_sem <- data.frame(
  Index = names(sem_fit_measures),
  Value = round(sem_fit_measures, 3)
)

# 2-2. 경로 계수 요약 (Path Coefficients)

# standardized = TRUE로 표준화 계수를 포함한 전체 추정 결과를 가져옴
params_sem <- parameterEstimates(sem_fit, standardized = TRUE)

# 잠재 변수 간의 구조 관계(op == "~")와 관측 변수 간의 관계(op == "~")만 필터링
paths_df <- params_sem %>%
  filter(op == "~") %>% # 이 기호는 회귀/구조 경로를 의미합니다
  select(rhs, op, lhs, est, se, z, pvalue, std.all) %>%
  mutate(across(c(est, se, z, pvalue, std.all), ~ round(., 3))) %>%
  rename(
    Predictor = rhs,
    Outcome = lhs,
    Unstd_Est = est,
    Std_Est = std.all,
    P_Value = pvalue
  ) %>%
  select(Predictor, Outcome, Unstd_Est, Std_Est, se, z, P_Value)


# 2-3. 매개 효과 요약 (Indirect, Total, and Specific Indirect Effects)

# 모든 간접 효과 (Indirect Effect) 추정
mediation_results <- lavInspect(sem_fit, "implied.all")$std.all # 표준화된 모든 효과

# summary(sem_fit, fit.measures=TRUE, standardized=TRUE, rsquare=TRUE) 
# 대신, lavInspect 또는 parameterEstimates(sem_fit, standardized=TRUE, se=TRUE) 사용

# 매개효과 계산
mediation_summary <- parameterEstimates(sem_fit, standardized = TRUE) %>%
  filter(op %in% c(":", "ind", "total")) %>% # 특정 간접 효과, 총 간접 효과, 총 효과 필터링
  select(lhs, op, rhs, est, se, pvalue, std.all) %>%
  mutate(across(c(est, se, pvalue, std.all), ~ round(., 3))) %>%
  rename(
    Effect_Type = op,
    Estimate = est,
    Std_Estimate = std.all,
    P_Value = pvalue
  )

# 매개 효과의 가독성을 높이기 위해 'Effect_Type' 라벨 변경
mediation_summary$Effect_Type[mediation_summary$Effect_Type == ":"] <- "Specific Indirect Effect"
mediation_summary$Effect_Type[mediation_summary$Effect_Type == "ind"] <- "Total Indirect Effect"
mediation_summary$Effect_Type[mediation_summary$Effect_Type == "total"] <- "Total Effect"
mediation_summary$lhs[mediation_summary$lhs == ""] <- "Combined"


# ----------------------------------------------------------------------
# 3. 최종 출력
# ----------------------------------------------------------------------

cat("\n\n=================================================================\n")
cat("          Appendix A.4. Structural Equation Model (SEM) Details          \n")
cat("=================================================================\n")

# A. 모델 적합도 출력
cat("\n[A. Model Fit Indices]\n")
print(fit_df_sem)

# B. 구조 경로 계수 출력
cat("\n[B. Structural Path Coefficients]\n")
print(paths_df)

# C. 매개 효과 요약 출력
cat("\n[C. Mediation Effects Summary]\n")
print(mediation_summary)

cat("\n\n-----------------------------------------------------------------\n")
cat("Note: Std_Est represents the fully standardized path coefficients (Beta).\n")
cat("-----------------------------------------------------------------\n")








############ 측정 모델의 강건성 확인은 주 분석에서 사용한 잠재 변수(welfare_attitude)의 구조적 타당도가 추정 방법에 관계없이 안정적인지 입증하는 매우 중요한 단계입니다.주 분석에서 $\text{MLR}$ (Maximum Likelihood Robust)을 사용했는데, 이는 데이터가 정규 분포를 따르지 않을 때도 정확한 표준 오차와 $\chi^2$ 값을 제공합니다. 이제 표준 $\text{ML}$ (Maximum Likelihood) 추정법을 사용하여 $\text{MLR}$ 결과와 비교해야 합니다.📝 1. 측정 모델 강건성 확인 R 코드 (CFA $\text{MLR}$ vs. $\text{ML}$)이 코드는 복지 태도(welfare_attitude) 잠재 변수에 대해 표준 $\text{ML}$ 추정법으로 **확인적 요인 분석(CFA)**을 재실행하고, 이전 $\text{MLR}$ 결과와 **요인 부하량(Factor Loadings)**을 비교합니다.R# ----------------------------------------------------------------------
# 1. CFA 모델 정의 및 추정 (MLR vs. ML)
# ----------------------------------------------------------------------
library(lavaan)
library(tidyverse)

# 분석에 사용할 데이터셋 (df_2050 가정)
data_cfa <- df_2050

# 복지 태도(Welfare Attitude) 잠재 변수 측정 모델 정의
cfa_model <- '
    # 잠재 변수(welfare_attitude)는 세 개의 관측 변수에 의해 측정됨
    welfare_attitude =~ unemployed + govt_resp + richtax
'

# 1. 주 분석 모델 (MLR, 이미 실행되었을 수 있으나 강건성 확인을 위해 재실행)
cfa_fit_mlr <- cfa(cfa_model, data = data_cfa, 
                   missing = "fiml", 
                   estimator = "MLR") # Robust Estimator (MLR)

# 2. 강건성 검증 모델 (ML)
cfa_fit_ml <- cfa(cfa_model, data = data_cfa, 
                  missing = "fiml", 
                  estimator = "ML") # Standard Estimator (ML)


# ----------------------------------------------------------------------
# 2. 요인 부하량 비교 테이블 생성
# ----------------------------------------------------------------------

# 2-1. MLR 결과에서 요인 부하량 추출
loadings_mlr <- parameterEstimates(cfa_fit_mlr, standardized = TRUE) %>%
  filter(op == "=~") %>%
  select(rhs, std.all) %>%
  rename(MLR_Std_Est = std.all)

# 2-2. ML 결과에서 요인 부하량 추출
loadings_ml <- parameterEstimates(cfa_fit_ml, standardized = TRUE) %>%
  filter(op == "=~") %>%
  select(rhs, std.all) %>%
  rename(ML_Std_Est = std.all)

# 2-3. 두 결과를 결합하여 비교 테이블 생성
comparison_df <- loadings_mlr %>%
  left_join(loadings_ml, by = "rhs") %>%
  mutate(
    Difference = abs(MLR_Std_Est - ML_Std_Est),
    MLR_Std_Est = round(MLR_Std_Est, 3),
    ML_Std_Est = round(ML_Std_Est, 3),
    Difference = round(Difference, 3)
  ) %>%
  rename(Indicator = rhs)

# ----------------------------------------------------------------------
# 3. 결과 출력
# ----------------------------------------------------------------------
cat("\n\n=================================================================\n")
cat("          Robustness Check: Factor Loadings (MLR vs. ML)          \n")
cat("=================================================================\n")

print(comparison_df)

cat("\n\n-----------------------------------------------------------------\n")
cat("Interpretation Guidance:\n")
cat("If the Difference column shows negligible values (e.g., < 0.05),\n")
cat("the measurement model is robust to the estimation method.\n")
cat("-----------------------------------------------------------------\n")









######## Robustness Check: Structural Paths (MLR vs. ML) ###############################



# ----------------------------------------------------------------------
# 1. 필요한 패키지 로드 및 데이터 준비
# ----------------------------------------------------------------------
library(lavaan)
library(tidyverse)

# 분석에 사용할 데이터셋 (df_2050 가정)
data_sem <- df_2050

# 주 분석에 사용된 SEM 모델 구조 정의
sem_model <- '
    # Measurement Model for Latent Variable (Welfare Attitude)
    welfare_attitude =~ unemployed + govt_resp + richtax

    # Structural Paths (A-paths) - Trust 통제변수 포함
    Perceived_Inequality ~ (a1)*Transfers + (c1)*Female + (c2)*Id + (c3)*Education + (c4)*Income + (c5)*GreaterSeoul + (c6)*House_Owner + (c7)*Asset + (C8)*Trust
    Class ~ (a2)*Transfers + (c9)*Female + (c10)*Id + (c11)*Education + (c12)*Income + (c13)*GreaterSeoul + (c14)*House_Owner + (c15)*Asset + (C16)*Trust

    # Structural Paths (B-paths & Direct Path) - Trust 통제변수 포함
    welfare_attitude ~ (b1)*Perceived_Inequality + (b2)*Class + (d)*Transfers + 
                       (c22)*Female + (c23)*Id + (c24)*Education + (c25)*Income + (c26)*GreaterSeoul + (c27)*House_Owner + (c28)*Asset + (C29)*Trust

    # Defined Parameters for Mediation Effects (:=)
    indirect1 := a1 * b1
    indirect2 := a2 * b2
    total_indirect := indirect1 + indirect2
    direct := d
    total := indirect1 + indirect2 + d
'


# ----------------------------------------------------------------------
# 2. SEM 모델 추정: MLR (주 분석) 및 ML (강건성 검증)
# ----------------------------------------------------------------------

# 2-1. 주 분석 모델 (MLR)을 'sem_fit_mlr' 객체에 저장
sem_fit_mlr <- sem(sem_model, data = data_sem, 
                   missing = "fiml", 
                   estimator = "MLR") # MLR

mlr_result <- parameterEstimates(sem_fit_mlr, standardized = TRUE) 

# 2-2. 강건성 검증 모델 (ML) 실행
sem_fit_ml <- sem(sem_model, data = data_sem, 
                  missing = "fiml", 
                  estimator = "ML") # ML
ml_result <- parameterEstimates(sem_fit_ml, standardized = TRUE)

# ----------------------------------------------------------------------
# 3. 핵심 구조 경로 계수 비교 테이블 생성
# ----------------------------------------------------------------------

# 비교 대상 경로 필터링: 구조 경로 (~)와 정의된 매개 효과 (:=)
key_ops <- c("~", ":=") 

# MLR 결과 필터링
mlr_paths <- mlr_result %>%
  filter(op %in% key_ops) %>%
  select(op, lhs, rhs, label, std.all, pvalue) %>%
  rename(MLR_Std_Est = std.all, MLR_P_Value = pvalue)

# ML 결과 필터링
ml_paths <- ml_result %>%
  filter(op %in% key_ops) %>%
  select(op, lhs, rhs, label, std.all, pvalue) %>%
  rename(ML_Std_Est = std.all, ML_P_Value = pvalue)

# 두 결과를 결합하고 필터링
comparison_sem_df <- mlr_paths %>%
  full_join(ml_paths, by = c("op", "lhs", "rhs", "label")) %>%
  # 핵심 경로 (a1, a2, a3, b1, b2, b3) 및 매개/총 효과만 남김
  filter(
    # A, B, D 경로
    (op == "~" & label %in% c("a1", "a2", "b1", "b2", "d")) |
      # 정의된 효과 (매개, 총 효과)
      (op == ":=" & label %in% c("indirect1", "indirect2", "total_indirect", "total", "direct"))
  ) %>%
  mutate(
    # 소수점 반올림
    MLR_Std_Est = round(MLR_Std_Est, 3),
    ML_Std_Est = round(ML_Std_Est, 3),
    MLR_P_Value = round(MLR_P_Value, 3),
    ML_P_Value = round(ML_P_Value, 3),
    # 차이 계산
    Std_Diff = abs(MLR_Std_Est - ML_Std_Est)
  ) %>%
  # 결과 출력용으로 보기 좋게 정리
  select(
    LHS = lhs,
    OP = op,
    RHS = rhs,
    Label = label,
    MLR_Std_Est,
    ML_Std_Est,
    Std_Diff,
    MLR_P_Value,
    ML_P_Value
  ) %>%
  arrange(OP, LHS)


# ----------------------------------------------------------------------
# 4. 최종 출력
# ----------------------------------------------------------------------

cat("\n\n=================================================================\n")
cat("          Robustness Check: Structural Paths (MLR vs. ML)          \n")
cat("=================================================================\n")

print(comparison_sem_df)








# ====================================================================
# [추가 분석] 연령대별 다집단 구조방정식 (Multi-group SEM)
# R2 대응: 20-30대(상속 기대) vs 40-50대(상속 수령) 경로 차이 검증
# ====================================================================

# 1. 2개 그룹(2030 vs 4050)을 구분하는 이항 변수 생성
df_2050$Age_group_binary <- ifelse(df_2050$Age_group %in% c("20s", "30s"),
                                   "2030_Expectation", "4050_Receipt")

# 2. 다집단용 모델 정의 
# 핵심: 라벨을 벡터 c(그룹1, 그룹2) 형태로 부여하여 연령대별로 계수를 따로 추정
sem_model_mg <- '
  # ===================================
  # 1. 측정 모델 (Measurement Model)
  # ===================================
  welfare_attitude =~ unemployed + govt_resp + richtax
  
  # ===================================
  # 2. 구조 모델 (Structural Model)
  # ===================================
  # Transfers 경로에 그룹별 라벨 부여 (첫 번째: 2030, 두 번째: 4050)
  Perceived_Inequality ~ c(a1_2030, a1_4050)*Transfers + Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset + Trust
  
  Class ~ c(a2_2030, a2_4050)*Transfers + Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset + Trust
  
  # 종속변수 경로
  welfare_attitude ~ c(b1_2030, b1_4050)*Perceived_Inequality + c(b2_2030, b2_4050)*Class + c(d_2030, d_4050)*Transfers + Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset + Trust
  
  # ===================================
  # 3. 연령대별 간접효과 정의
  # ===================================
  indirect1_2030 := a1_2030 * b1_2030
  indirect1_4050 := a1_4050 * b1_4050
  
  indirect2_2030 := a2_2030 * b2_2030
  indirect2_4050 := a2_4050 * b2_4050
  
  total_indirect_2030 := indirect1_2030 + indirect2_2030
  total_indirect_4050 := indirect1_4050 + indirect2_4050
'

# 3. 모델 추정 (group = "Age_group_binary" 추가)
semfit_mg <- sem(sem_model_mg, data = df_2050, 
                 group = "Age_group_binary",
                 missing = "fiml",
                 estimator = "MLR")

# 4. 전체 결과 출력 (그룹별로 결과가 나뉘어 출력됨)
cat("\n\n=================================================================\n")
cat("  다집단 SEM 추정 결과 (20-30대 vs 40-50대)\n")
cat("=================================================================\n")
summary(semfit_mg, standardized = TRUE, rsquare = TRUE)

# 5. 핵심 경로(a1, a2) 및 간접효과만 추출하여 비교
cat("\n\n=================================================================\n")
cat("  [핵심 검증] 연령대별 Transfers가 매개변수에 미치는 영향 비교\n")
cat("=================================================================\n")
parameterEstimates(semfit_mg, standardized = TRUE) %>%
  filter(label %in% c("a1_2030", "a1_4050", "a2_2030", "a2_4050", 
                      "indirect1_2030", "indirect1_4050",
                      "indirect2_2030", "indirect2_4050")) %>%
  select(label, est, se, z, pvalue, std.all) %>%
  arrange(label) %>%
  print()




##################### 총효과도 보고 싶다면 ###


sem_model_mg <- '
  # ===================================
  # 1. 측정 모델 (Measurement Model)
  # ===================================
  welfare_attitude =~ unemployed + govt_resp + richtax
  
  # ===================================
  # 2. 구조 모델 (Structural Model)
  # ===================================
  Perceived_Inequality ~ c(a1_2030, a1_4050)*Transfers + Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset + Trust
  
  Class ~ c(a2_2030, a2_4050)*Transfers + Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset + Trust
  
  welfare_attitude ~ c(b1_2030, b1_4050)*Perceived_Inequality + c(b2_2030, b2_4050)*Class + c(d_2030, d_4050)*Transfers + Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset + Trust
  
  # ===================================
  # 3. 연령대별 간접효과 및 총효과 정의
  # ===================================
  indirect1_2030 := a1_2030 * b1_2030
  indirect1_4050 := a1_4050 * b1_4050
  
  indirect2_2030 := a2_2030 * b2_2030
  indirect2_4050 := a2_4050 * b2_4050
  
  total_indirect_2030 := indirect1_2030 + indirect2_2030
  total_indirect_4050 := indirect1_4050 + indirect2_4050
  
  total_2030 := d_2030 + indirect1_2030 + indirect2_2030
  total_4050 := d_4050 + indirect1_4050 + indirect2_4050
'

semfit_mg <- sem(sem_model_mg, data = df_2050, 
                 group = "Age_group_binary",
                 missing = "fiml",
                 estimator = "MLR")

# 총효과 포함 핵심 결과 출력
parameterEstimates(semfit_mg, standardized = TRUE) %>%
  filter(label %in% c("a1_2030", "a1_4050", "a2_2030", "a2_4050",
                      "indirect1_2030", "indirect1_4050",
                      "indirect2_2030", "indirect2_4050",
                      "total_indirect_2030", "total_indirect_4050",
                      "d_2030", "d_4050",
                      "total_2030", "total_4050")) %>%
  select(label, est, se, z, pvalue, std.all) %>%
  arrange(label) %>%
  print()


# ====================================================================
# 부트스트래핑을 통한 매개효과 검증
# 5,000회 반복 부트스트래핑으로 간접효과 신뢰구간 추정
# ====================================================================

library(lavaan)
library(tidyverse)
library(semPlot)

# ====================================================================
# 1. 모델 1: 신뢰를 매개변수로 포함 (3-매개변수 모델)
# ====================================================================

cat("\n========================================\n")
cat("부트스트래핑 모델: 2-매개 모델 (Trust 통제변수 포함)\n")
cat("========================================\n")

sem_model_1 <- '
  # 측정 모델
  welfare_attitude =~ unemployed + govt_resp + richtax
  
  # 구조 모델: 매개변수로의 경로 (Trust 통제변수)
  Perceived_Inequality ~ a1*Transfers + c1*Female + c2*Id + c3*Education + 
                         c4*Income + c5*GreaterSeoul + c6*House_Owner + c7*Asset +
                         C8*Trust
  
  Class ~ a2*Transfers + c9*Female + c10*Id + c11*Education + 
          c12*Income + c13*GreaterSeoul + c14*House_Owner + c15*Asset +
          C16*Trust
  
  # 구조 모델: 종속변수로의 경로 (Trust 통제변수)
  welfare_attitude ~ b1*Perceived_Inequality + b2*Class + d*Transfers +
                     c22*Female + c23*Id + c24*Education + c25*Income + 
                     c26*GreaterSeoul + c27*House_Owner + c28*Asset +
                     C29*Trust
  
  # 간접효과 정의
  indirect1 := a1 * b1
  indirect2 := a2 * b2
  total_indirect := indirect1 + indirect2
  direct := d
  total := direct + total_indirect
'

# 부트스트래핑 실행 (5,000회)
cat("\n부트스트래핑 실행 중... (5,000회 반복)\n")
cat("이 작업은 수 분이 소요될 수 있습니다.\n\n")

set.seed(123)  # 재현 가능성을 위한 시드 설정

fit_boot_1 <- sem(sem_model_1, 
                  data = df_2050, 
                  missing = "fiml",
                  se = "bootstrap",
                  bootstrap = 5000,
                  parallel = "multicore")  # 병렬 처리로 속도 향상

# 결과 출력
cat("\n========================================\n")
cat("모델 1 부트스트래핑 결과\n")
cat("========================================\n")

# 간접효과만 추출하여 보기 좋게 정리
boot_results_1 <- parameterEstimates(fit_boot_1, 
                                     boot.ci.type = "perc",
                                     level = 0.95,
                                     ci = TRUE,
                                     standardized = TRUE) %>%
  filter(label %in% c("indirect1", "indirect2", 
                      "total_indirect", "direct", "total"))

cat("\n[매개효과 부트스트래핑 결과 - 95% 신뢰구간]\n\n")
print(boot_results_1 %>%
        select(label, est, se, ci.lower, ci.upper, pvalue, std.all) %>%
        mutate(
          effect_type = case_when(
            label == "indirect1" ~ "Perceived_Inequality 매개",
            label == "indirect2" ~ "Class 매개",
            label == "total_indirect" ~ "총 간접효과",
            label == "direct" ~ "직접효과",
            label == "total" ~ "총 효과"
          ),
          significant = ifelse(ci.lower * ci.upper > 0, "유의미***", "비유의미")
        ) %>%
        select(effect_type, est, se, ci.lower, ci.upper, significant, std.all), 
      row.names = FALSE)

# 상세 해석
cat("\n[해석 가이드]\n")
cat("- 95% 신뢰구간에 0이 포함되지 않으면 유의미\n")
cat("- ci.lower와 ci.upper가 모두 양수 또는 모두 음수이면 유의미\n")
cat("- bootstrap SE는 일반 SE보다 더 로버스트한 추정치\n\n")


#####################검정 통제 변수 제외 모델 ############################################

# 분석에 사용할 데이터셋 (df_2050 가정)
data_sem <- df_2050

# ----------------------------------------------------------------------
# 1. 통제 변수 제외 모델 구조 정의
# ----------------------------------------------------------------------
# 통제 변수 (Female, Id, Education, Income, GreaterSeoul, House_Owner, Asset) 삭제

sem_model_no_controls <- '
    # Measurement Model for Latent Variable (Welfare Attitude)
    welfare_attitude =~ unemployed + govt_resp + richtax

    # Structural Paths (A-paths) - 통제 변수 전체 제외 (Trust 포함)
    Perceived_Inequality ~ (a1)*Transfers
    Class ~ (a2)*Transfers

    # Structural Paths (B-paths & Direct Path)
    welfare_attitude ~ (b1)*Perceived_Inequality + (b2)*Class + (d)*Transfers 

    # Defined Parameters for Mediation Effects (:=)
    indirect1 := a1 * b1
    indirect2 := a2 * b2
    total_indirect := indirect1 + indirect2
    direct := d
    total := indirect1 + indirect2 + d
'


# ----------------------------------------------------------------------
# 2. 통제 변수 제외 모델 추정 (MLR)
# ----------------------------------------------------------------------

# 'sem_fit_mlr' (주 분석 모델)과 'sem_fit_no_controls' (간소화 모델) 비교
sem_fit_no_controls <- sem(sem_model_no_controls, data = data_sem, 
                           missing = "fiml", 
                           estimator = "MLR") 

no_controls_result <- parameterEstimates(sem_fit_no_controls, standardized = TRUE) 
mlr_result <- parameterEstimates(sem_fit_mlr, standardized = TRUE) # 주 분석 결과 재사용

# ----------------------------------------------------------------------
# 3. 핵심 구조 경로 계수 비교 테이블 생성
# ----------------------------------------------------------------------

key_ops <- c("~", ":=") 

# 주 분석 (MLR) 결과 필터링 (다시 계산 필요 없음)
mlr_paths_clean <- mlr_result %>%
  filter(op %in% key_ops) %>%
  select(label, std.all, pvalue) %>%
  rename(MLR_Std_Est = std.all, MLR_P_Value = pvalue)

# 통제 변수 제외 (No Controls) 결과 필터링
no_controls_paths <- no_controls_result %>%
  filter(op %in% key_ops) %>%
  select(label, std.all, pvalue) %>%
  rename(NC_Std_Est = std.all, NC_P_Value = pvalue)

# 두 결과를 라벨을 기준으로 결합하고 핵심 경로만 선택
comparison_no_controls_df <- mlr_paths_clean %>%
  full_join(no_controls_paths, by = "label") %>%
  # 핵심 경로 (a1, a2, a3, b1, b2, b3, d) 및 매개/총 효과만 남김
  filter(label %in% c("a1", "a2", "b1", "b2", "d", 
                      "indirect1", "indirect2", "total_indirect", "total", "direct")) %>%
  mutate(
    # 소수점 반올림 및 차이 계산
    MLR_Std_Est = round(MLR_Std_Est, 3),
    NC_Std_Est = round(NC_Std_Est, 3),
    Std_Diff = abs(MLR_Std_Est - NC_Std_Est),
    MLR_P_Value = round(MLR_P_Value, 3),
    NC_P_Value = round(NC_P_Value, 3)
  ) %>%
  # 최종 출력용으로 정리
  select(
    Label = label,
    MLR_Std_Est,
    NC_Std_Est,
    Std_Diff,
    MLR_P_Value,
    NC_P_Value
  ) %>%
  arrange(Label)


# ----------------------------------------------------------------------
# 4. 최종 출력
# ----------------------------------------------------------------------

cat("\n\n=================================================================\n")
cat(" Robustness Check: Key Paths (Main Model vs. No Controls Model) \n")
cat("=================================================================\n")

print(comparison_no_controls_df)


# ====================================================================
# 연령대별 분리 분석 (Robustness Check for R2 Comment)
# R2 지적: 상속 기대(expectation) vs. 상속 수령(receipt) 분리 요청
# 설문에서 직접 분리 불가 → 연령대로 Proximate 분리:
#   20-30대 = 기대(expectation) 중심 코호트
#   40-50대 = 수령(receipt) 중심 코호트
# 두 집단 계수 비교로 간접적 검증
# ====================================================================

cat("\n\n=================================================================\n")
cat("  Robustness Check: Age-Stratified OLS Regression               \n")
cat("  R2 지적 대응: 상속 기대(20-39세) vs. 상속 수령(40-59세)       \n")
cat("  설문에서 직접 분리 불가 → 연령 코호트로 간접 검증              \n")
cat("=================================================================\n")

# ----------------------------------------------------------------------
# 1. 복지태도 평균 지수 생성
#    주 SEM 잠재변수의 관측 대리값: unemployed + govt_resp + richtax 평균
# ----------------------------------------------------------------------
df_2050$welfare_index <- rowMeans(
  df_2050[, c("unemployed", "govt_resp", "richtax")], na.rm = TRUE
)

# 표본 크기 확인
cat("\n[표본 크기 확인]\n")
df_2050 %>%
  mutate(age_cut10 = Age_group,
         age_cut20 = ifelse(Age_group %in% c("20s", "30s"),
                            "20-39 (Expectation)", "40-59 (Receipt)")) %>%
  count(age_cut10, age_cut20) %>%
  print()

# ----------------------------------------------------------------------
# 2-A. 20세 단위 분리: 20-39세 vs. 40-59세  [메인 robustness check]
#      논리: 20-39 = 기대(expectation) 중심 / 40-59 = 수령(receipt) 중심
# ----------------------------------------------------------------------

df_2039 <- df_2050 %>% filter(Age_group %in% c("20s", "30s"))
df_4059 <- df_2050 %>% filter(Age_group %in% c("40s", "50s"))

# ----------------------------------------------------------------------
# 회귀식 정의
# Model 1: 매개변수 제외 → Transfers의 총효과(total effect) 확인
#           이것이 R2 대응의 핵심: 상속이 복지태도에 영향을 주는가
# Model 2: 매개변수 포함 → 직접효과(direct effect), 주 SEM과 동일 구조
# ----------------------------------------------------------------------

# 통제변수만 (Trust 포함, 매개변수 제외)
formula_total  <- welfare_index ~ Transfers + Trust +
  Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset

# 통제변수 + 매개변수 (주 SEM과 동일 구조)
formula_direct <- welfare_index ~ Transfers + Perceived_Inequality + Class + Trust +
  Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset

# ----------------------------------------------------------------------
# 20세 단위: Model 1 (총효과) + Model 2 (직접효과)
# ----------------------------------------------------------------------

# 20-39세
ols_2039_m1 <- lm(formula_total,  data = df_2039)   # 총효과
ols_2039_m2 <- lm(formula_direct, data = df_2039)   # 직접효과

# 40-59세
ols_4059_m1 <- lm(formula_total,  data = df_4059)   # 총효과
ols_4059_m2 <- lm(formula_direct, data = df_4059)   # 직접효과

cat("\n\n--- [20-39세] Model 1: 총효과 (매개변수 제외) ---\n")
print(summary(ols_2039_m1))
cat("\n--- [20-39세] Model 2: 직접효과 (매개변수 포함) ---\n")
print(summary(ols_2039_m2))

cat("\n--- [40-59세] Model 1: 총효과 (매개변수 제외) ---\n")
print(summary(ols_4059_m1))
cat("\n--- [40-59세] Model 2: 직접효과 (매개변수 포함) ---\n")
print(summary(ols_4059_m2))

# ----------------------------------------------------------------------
# 핵심 비교 테이블: Transfers 계수만 추출해서 나란히 비교
# Model 1 (총효과) vs Model 2 (직접효과) × 두 코호트
# ----------------------------------------------------------------------

extract_transfers <- function(model, group_label, model_label) {
  coef_df <- as.data.frame(summary(model)$coefficients)
  coef_df$Variable <- rownames(coef_df)
  coef_df %>%
    filter(Variable == "Transfers") %>%
    mutate(
      Group  = group_label,
      Model  = model_label,
      Estimate = round(Estimate, 3),
      SE    = round(`Std. Error`, 3),
      t     = round(`t value`, 3),
      p     = round(`Pr(>|t|)`, 3),
      Sig   = case_when(
        `Pr(>|t|)` < 0.001 ~ "***",
        `Pr(>|t|)` < 0.01  ~ "**",
        `Pr(>|t|)` < 0.05  ~ "*",
        `Pr(>|t|)` < 0.10  ~ ".",
        TRUE               ~ ""
      )
    ) %>%
    select(Group, Model, Estimate, SE, t, p, Sig)
}

transfers_table <- bind_rows(
  extract_transfers(ols_2039_m1, "20-39 (Expectation)", "M1: Total Effect (no mediators)"),
  extract_transfers(ols_2039_m2, "20-39 (Expectation)", "M2: Direct Effect (with mediators)"),
  extract_transfers(ols_4059_m1, "40-59 (Receipt)",     "M1: Total Effect (no mediators)"),
  extract_transfers(ols_4059_m2, "40-59 (Receipt)",     "M2: Direct Effect (with mediators)")
)

cat("\n\n=================================================================\n")
cat("  [핵심] Transfers 계수 비교: 총효과 vs. 직접효과 × 연령 코호트  \n")
cat("  M1 = 매개변수 제외 (총효과), M2 = 매개변수 포함 (직접효과)     \n")
cat("  → M1 유의 + M2 비유의 = 매개를 통한 완전 매개 확인             \n")
cat("=================================================================\n")
print(transfers_table, row.names = FALSE)

# ----------------------------------------------------------------------
# 전체 핵심 변수 비교 테이블 (Model 2 기준, 두 코호트 나란히)
# ----------------------------------------------------------------------

extract_ols_coef <- function(model, group_label) {
  coef_df <- as.data.frame(summary(model)$coefficients)
  coef_df$Variable <- rownames(coef_df)
  coef_df$Group    <- group_label
  coef_df %>%
    filter(Variable %in% c("Transfers", "Perceived_Inequality",
                            "Class", "Trust")) %>%
    mutate(
      Estimate = round(Estimate, 3),
      `Std. Error` = round(`Std. Error`, 3),
      `t value`    = round(`t value`, 3),
      `Pr(>|t|)`   = round(`Pr(>|t|)`, 3),
      Sig = case_when(
        `Pr(>|t|)` < 0.001 ~ "***",
        `Pr(>|t|)` < 0.01  ~ "**",
        `Pr(>|t|)` < 0.05  ~ "*",
        `Pr(>|t|)` < 0.10  ~ ".",
        TRUE               ~ ""
      )
    ) %>%
    select(Group, Variable, Estimate, `Std. Error`, `t value`, `Pr(>|t|)`, Sig)
}

coef_2039 <- extract_ols_coef(ols_2039_m2, "20-39 (Expectation)")
coef_4059 <- extract_ols_coef(ols_4059_m2, "40-59 (Receipt)")

cat("\n\n=================================================================\n")
cat("  [20세 단위] 핵심 변수 계수 비교 - Model 2 (매개변수 포함)      \n")
cat("  (OLS, 종속변수: welfare_index)                                  \n")
cat("=================================================================\n")
print(bind_rows(coef_2039, coef_4059) %>% arrange(Variable, Group),
      row.names = FALSE)

# ----------------------------------------------------------------------
# 2-B. 10세 단위 분리: 20s / 30s / 40s / 50s  [보조 확인]
# ----------------------------------------------------------------------

df_20s <- df_2050 %>% filter(Age_group == "20s")
df_30s <- df_2050 %>% filter(Age_group == "30s")
df_40s <- df_2050 %>% filter(Age_group == "40s")
df_50s <- df_2050 %>% filter(Age_group == "50s")

# M1: 총효과 (매개변수 제외)
ols_20s_m1 <- lm(formula_total,  data = df_20s)
ols_30s_m1 <- lm(formula_total,  data = df_30s)
ols_40s_m1 <- lm(formula_total,  data = df_40s)
ols_50s_m1 <- lm(formula_total,  data = df_50s)

# M2: 직접효과 (매개변수 포함)
ols_20s_m2 <- lm(formula_direct, data = df_20s)
ols_30s_m2 <- lm(formula_direct, data = df_30s)
ols_40s_m2 <- lm(formula_direct, data = df_40s)
ols_50s_m2 <- lm(formula_direct, data = df_50s)

# Transfers 계수만 추출: M1 vs M2 × 4개 연령대
transfers_10yr <- bind_rows(
  extract_transfers(ols_20s_m1, "20s", "M1: Total"),
  extract_transfers(ols_20s_m2, "20s", "M2: Direct"),
  extract_transfers(ols_30s_m1, "30s", "M1: Total"),
  extract_transfers(ols_30s_m2, "30s", "M2: Direct"),
  extract_transfers(ols_40s_m1, "40s", "M1: Total"),
  extract_transfers(ols_40s_m2, "40s", "M2: Direct"),
  extract_transfers(ols_50s_m1, "50s", "M1: Total"),
  extract_transfers(ols_50s_m2, "50s", "M2: Direct")
)

cat("\n\n=================================================================\n")
cat("  [10세 단위] Transfers 총효과 vs. 직접효과                      \n")
cat("=================================================================\n")
print(transfers_10yr, row.names = FALSE)

# 핵심 변수 전체 비교 (M2 기준)
coef_20s <- extract_ols_coef(ols_20s_m2, "20s")
coef_30s <- extract_ols_coef(ols_30s_m2, "30s")
coef_40s <- extract_ols_coef(ols_40s_m2, "40s")
coef_50s <- extract_ols_coef(ols_50s_m2, "50s")

cat("\n\n=================================================================\n")
cat("  [10세 단위] 핵심 변수 계수 비교 - Model 2 (매개변수 포함)      \n")
cat("=================================================================\n")
print(bind_rows(coef_20s, coef_30s, coef_40s, coef_50s) %>%
        arrange(Variable, Group),
      row.names = FALSE)

# ----------------------------------------------------------------------
# 3. R-squared 요약 (M1 / M2 병기)
# ----------------------------------------------------------------------
cat("\n\n[설명력 요약 - M1: 총효과 모델 / M2: 직접효과 모델]\n")
rsq_summary <- data.frame(
  Group  = c("20-39","40-59","20s","30s","40s","50s"),
  N      = c(nrow(df_2039), nrow(df_4059),
             nrow(df_20s),  nrow(df_30s),  nrow(df_40s),  nrow(df_50s)),
  M1_R2  = round(c(summary(ols_2039_m1)$r.squared, summary(ols_4059_m1)$r.squared,
                   summary(ols_20s_m1)$r.squared,  summary(ols_30s_m1)$r.squared,
                   summary(ols_40s_m1)$r.squared,  summary(ols_50s_m1)$r.squared), 3),
  M2_R2  = round(c(summary(ols_2039_m2)$r.squared, summary(ols_4059_m2)$r.squared,
                   summary(ols_20s_m2)$r.squared,  summary(ols_30s_m2)$r.squared,
                   summary(ols_40s_m2)$r.squared,  summary(ols_50s_m2)$r.squared), 3)
)
print(rsq_summary, row.names = FALSE)

cat("\n[해석 가이드]\n")
cat("- M1(총효과): Transfers 유의 → 상속이 복지태도에 영향을 줌\n")
cat("- M2(직접효과): Transfers 비유의 → 매개변수를 통한 완전 매개\n")
cat("- M1 유의 + M2 비유의 패턴이 두 코호트에서 동일 → 기대와 수령의 효과가 질적으로 동일\n")
cat("- 이 결과를 Appendix Table로 수록, 답변서에서 R2 지적 대응에 활용\n")


# ====================================================================
# 추가 분석: Perceived Inequality를 종속변수로 한 연령대별 회귀
# ====================================================================
# 목적: 20-30대에서 Transfers → 복지태도 총효과가 비유의임에도 불구하고
#       PI 경로는 작동하고 있음을 보여줌
# 해석: familialism의 심리적 효과(불평등 인식 완화)는 실제 수령 이전,
#       기대 단계에서 이미 시작된다 → 생애주기적 메커니즘의 단계적 작동
# 논문 위치: Appendix 또는 본문 추가 분석 섹션
# ====================================================================

cat("\n\n=================================================================\n")
cat("  추가 분석: Transfers → Perceived Inequality (연령대별)         \n")
cat("  20-30대: 기대만으로도 불평등 인식이 낮아지는가                 \n")
cat("=================================================================\n")

# ----------------------------------------------------------------------
# 1. 공통 회귀식: PI를 종속변수로
#    통제변수 구성은 주 SEM a1 경로와 동일
# ----------------------------------------------------------------------

formula_pi <- Perceived_Inequality ~ Transfers + Trust +
  Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset

# ----------------------------------------------------------------------
# 2. 20세 단위 회귀
# ----------------------------------------------------------------------

pi_2039 <- lm(formula_pi, data = df_2039)
pi_4059 <- lm(formula_pi, data = df_4059)

cat("\n--- [20-39세] Transfers → Perceived Inequality ---\n")
print(summary(pi_2039))

cat("\n--- [40-59세] Transfers → Perceived Inequality ---\n")
print(summary(pi_4059))

# ----------------------------------------------------------------------
# 3. 10세 단위 회귀
# ----------------------------------------------------------------------

pi_20s <- lm(formula_pi, data = df_20s)
pi_30s <- lm(formula_pi, data = df_30s)
pi_40s <- lm(formula_pi, data = df_40s)
pi_50s <- lm(formula_pi, data = df_50s)

# ----------------------------------------------------------------------
# 4. Transfers 계수만 추출하여 연령대별 비교 테이블
# ----------------------------------------------------------------------

extract_pi_coef <- function(model, group_label) {
  coef_df <- as.data.frame(summary(model)$coefficients)
  coef_df$Variable <- rownames(coef_df)
  coef_df %>%
    filter(Variable == "Transfers") %>%
    mutate(
      Group    = group_label,
      Estimate = round(Estimate, 3),
      SE       = round(`Std. Error`, 3),
      t        = round(`t value`, 3),
      p        = round(`Pr(>|t|)`, 3),
      Sig      = case_when(
        `Pr(>|t|)` < 0.001 ~ "***",
        `Pr(>|t|)` < 0.01  ~ "**",
        `Pr(>|t|)` < 0.05  ~ "*",
        `Pr(>|t|)` < 0.10  ~ ".",
        TRUE               ~ ""
      ),
      R2       = round(summary(model)$r.squared, 3),
      N        = nobs(model)
    ) %>%
    select(Group, Estimate, SE, t, p, Sig, R2, N)
}

pi_coef_table <- bind_rows(
  extract_pi_coef(pi_2039, "20-39 (Expectation)"),
  extract_pi_coef(pi_4059, "40-59 (Receipt)"),
  extract_pi_coef(pi_20s,  "20s"),
  extract_pi_coef(pi_30s,  "30s"),
  extract_pi_coef(pi_40s,  "40s"),
  extract_pi_coef(pi_50s,  "50s")
)

cat("\n\n=================================================================\n")
cat("  Transfers → Perceived Inequality: 연령대별 계수 요약           \n")
cat("  (종속변수: Perceived_Inequality, 통제변수 포함)                \n")
cat("=================================================================\n")
print(pi_coef_table, row.names = FALSE)

# ----------------------------------------------------------------------
# 5. Asset_Inequality / Income_Inequality 각각 분리하여 확인
#    PI 복합 지수가 아닌 구성 요소별로 Transfers 효과 확인
# ----------------------------------------------------------------------

cat("\n\n=================================================================\n")
cat("  Transfers → PI 구성 요소별 분해 (연령대별)                     \n")
cat("  Asset_Inequality vs. Income_Inequality 분리 확인               \n")
cat("=================================================================\n")

formula_asset  <- Asset_Inequality  ~ Transfers + Trust +
  Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset

formula_income <- Income_Inequality ~ Transfers + Trust +
  Female + Id + Education + Income + GreaterSeoul + House_Owner + Asset

# 집단별 추정
extract_component <- function(data, group_label) {
  m_asset  <- lm(formula_asset,  data = data)
  m_income <- lm(formula_income, data = data)

  get_coef <- function(m, depvar) {
    as.data.frame(summary(m)$coefficients) %>%
      mutate(Variable = rownames(.)) %>%
      filter(Variable == "Transfers") %>%
      mutate(
        Group    = group_label,
        DV       = depvar,
        Estimate = round(Estimate, 3),
        SE       = round(`Std. Error`, 3),
        p        = round(`Pr(>|t|)`, 3),
        Sig      = case_when(
          `Pr(>|t|)` < 0.001 ~ "***",
          `Pr(>|t|)` < 0.01  ~ "**",
          `Pr(>|t|)` < 0.05  ~ "*",
          `Pr(>|t|)` < 0.10  ~ ".",
          TRUE               ~ ""
        )
      ) %>%
      select(Group, DV, Estimate, SE, p, Sig)
  }
  bind_rows(get_coef(m_asset, "Asset_Inequality"),
            get_coef(m_income, "Income_Inequality"))
}

component_table <- bind_rows(
  extract_component(df_2039, "20-39 (Expectation)"),
  extract_component(df_4059, "40-59 (Receipt)"),
  extract_component(df_20s,  "20s"),
  extract_component(df_30s,  "30s"),
  extract_component(df_40s,  "40s"),
  extract_component(df_50s,  "50s")
)

print(component_table %>% arrange(DV, Group), row.names = FALSE)

cat("\n[해석 가이드]\n")
cat("- Transfers → PI 효과가 20-30대에서도 유의미하면:\n")
cat("  '기대 단계에서 이미 불평등 인식이 완화된다' → 생애주기적 메커니즘 지지\n")
cat("- Asset vs Income 구분에서 차이가 있으면:\n")
cat("  '주거 자산 이전은 자산 불평등 인식에 더 직접적으로 영향을 준다' 논의 가능\n")
cat("- 이 결과를 본문 추가 분석 또는 Appendix로 수록\n")
cat("- 답변서: '20-30대에서도 PI 경로는 작동함을 확인,\n")
cat("   복지태도 총효과의 비유의는 기대-수령의 시간적 간극을 반영'\n")
