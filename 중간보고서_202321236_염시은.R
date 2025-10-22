---
  title: "중간보고서"
author: "202321236 염시은"
date: "2025-10-20"
output: html_document
---

# 0. 가설 설정
# H1: 범죄율이 높을수록 합계출산율은 낮다. 
# H2: 주택가격지수가 높을수록 합계출산율은 낮다.
# H3: 지역내총생산이 높을수록 합계출산율은 높다.
# H4: 실업률이 높을수록 합계출산율은 낮다.

  
# 1. 주제 선정 이유 및 기여: 코드의 간결성, 가독성을 위해 보고서에 기재
library(ggplot2) # 데이터 시각화 패키지
library(car) #다중회귀분석 - 다중공선성 검토에 필요한 패키지

dataset <- read.csv("C:/Users/sieun/Documents/dataset.csv") # 2022년 합계출산율, 범죄율, 실업률, 주택가격지수, 지역내총생산 데이터를 하나의 데이터셋으로 만든 것
str(dataset) # dataset의 구조 확인
summary(dataset) # dataset 요약
colSums(is.na(dataset)) # colSums와 is.na 코드를 통해 결측치가 있는지를 확인
#주택가격지수에 3개 있음을 확인

dataset$house[is.na(dataset$house)] <- mean(dataset$house, na.rm = TRUE)
colSums(is.na(dataset)) # colSums와 is.na 코드를 통해 결측치가 있는지 재확인

# 3. 각 독립변수들과 종속변수의 관계성 확인 - 단순회귀 (각각의 요인 -> 출산율)
# (1) 범죄율 vs 출산율
plot(dataset$crime, dataset$birth, col = 'red')
lm1 <- lm(birth ~ crime, data = dataset)
abline(lm1, col = 'blue')

# (2) 주택가격지수 vs 출산율
plot(dataset$crime, dataset$birth, col = 'purple')
lm2 <- lm(birth ~ house, data = dataset)
abline(lm1, col = 'green')

# (3) 지역내총생산 vs 출산율
plot(dataset$crime, dataset$birth, col = 'orange')
lm3 <- lm(birth ~ grdp, data = dataset)
abline(lm1, col = 'cyan')

# (4) 실업률 vs 출산율
plot(dataset$crime, dataset$birth, col = 'brown')
lm4 <- lm(birth ~ unemploy, data = dataset)
abline(lm1, col = 'pink')

#결과
summary(lm1)
summary(lm2)
summary(lm3)
summary(lm4)

# 다중회귀분석
lm5 <- lm(birth ~ crime + house + grdp + unemploy, data = dataset)
summary(lm5) # 다중회귀분석 모델 요약 결과, 변수들의 p-value가 높게 나왔습니다. 
vif(lm5) # 다중공선성 검토했으나 각각 5 미만으로 매우 좋음 상태였습니다.
cor(dataset[-1])
sqrt(deviance(lm5)/df.residual(lm5)) #
plot(lm5)

# 독립변수 - 종속변수 간 Non-linear Effects 분석도 진행
# (1) 범죄율 -> 출산율
par(mfrow = c(1,1))
plot(dataset$crime, dataset$birth, col = 'blue', main = "Crime and Birth")
abline(lm1, col = 'orange', lwd = 3)

lm1_d2 <- lm(birth ~ poly(crime, 2, raw = FALSE), data = dataset)
lines(sort(dataset$crime),                 # Draw polynomial regression curve
      fitted(lm1_d2)[order(dataset$crime)],
      col = "light blue",
      lwd = 3,
      type = "l")
lm1_d5 <- lm(birth ~ poly(crime, 5, raw = FALSE), data = dataset)
lines(sort(dataset$crime),                 # Draw polynomial regression curve
      fitted(lm1_d5)[order(dataset$crime)],
      col = "green",
      lwd = 3,
      type = "l")

#이새끼 왜이러는지 설명 필요.



