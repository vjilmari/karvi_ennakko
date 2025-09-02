---
title: "Ennakkotehtävä"
author: "Ville Ilmarinen"
date: "2025-09-02"
output: 
  html_document: 
    toc: true
    number_sections: true
    keep_md: true
---



# Paketit


```r
library(rio)
library(lmerTest)
library(r2mlm)
library(psych)
library(dplyr)
library(effectsize)
library(ggplot2)
library(multid)
library(vjihelpers)
library(mediation)
library(emmeans)
library(ggpubr)
```


# Aineiston haku


```r
d<-import("aineisto.csv")
```

```r
str(d)
```

```
## 'data.frame':	5412 obs. of  7 variables:
##  $ oppilasID        : int  1 2 3 4 5 6 7 8 9 10 ...
##  $ kouluID          : int  1 1 1 1 1 1 1 1 1 1 ...
##  $ opetuskieli      : chr  "suomi" "suomi" "suomi" "suomi" ...
##  $ kuntatyyppi      : chr  "maaseutu" "maaseutu" "maaseutu" "maaseutu" ...
##  $ sukupuoli        : chr  "poika" "poika" "poika" "poika" ...
##  $ asenne           : num  3.35 2.89 3.09 4.57 2.31 ...
##  $ osaamispistemaara: num  5.05 5.67 4.78 7.83 6.47 ...
```
# Aineiston kuvailu

## Oppilaat


```r
# tarkista duplikaatit
table(duplicated(d$oppilasID))
```

```
## 
## FALSE 
##  5412
```

## Koulut


```r
# kuinka monta koulua?
length(unique(d$kouluID))
```

```
## [1] 90
```

```r
# koulukohtaisten aineistojen koko
d %>% group_by(kouluID) %>% summarise(n=n()) %>% pull(n) %>% describe() 
```

```
##    vars  n  mean    sd median trimmed   mad min max range  skew kurtosis  se
## X1    1 90 60.13 22.79     63   59.94 28.91  26 100    74 -0.02    -1.39 2.4
```

## Opetuskieli


```r
# kielijakauma
table(d$opetuskieli,useNA="always")
```

```
## 
## ruotsi  suomi   <NA> 
##    549   4863      0
```

```r
# prosentteina
round(100*prop.table(table(d$opetuskieli,useNA="always")),1)
```

```
## 
## ruotsi  suomi   <NA> 
##   10.1   89.9    0.0
```

Varmista, että koulut ovat aina samalla opetuskielellä.


```r
table(d$kouluID,d$opetuskieli)
```

```
##     
##      ruotsi suomi
##   1       0    52
##   2      46     0
##   3       0    33
##   4       0    29
##   5       0    62
##   6      40     0
##   7       0    28
##   8       0    94
##   9       0    38
##   10      0    80
##   11      0    86
##   12      0    28
##   13      0    28
##   14      0    45
##   15      0    64
##   16      0    80
##   17      0    91
##   18      0    29
##   19      0    90
##   20      0    71
##   21      0    64
##   22      0    72
##   23      0    27
##   24      0    65
##   25      0    96
##   26      0    56
##   27      0    66
##   28      0    67
##   29      0    26
##   30      0    78
##   31      0    73
##   32      0    80
##   33      0    75
##   34      0    30
##   35      0    73
##   36      0    73
##   37      0    81
##   38      0    32
##   39      0    50
##   40     41     0
##   41      0    87
##   42      0    32
##   43      0    46
##   44      0    59
##   45      0    65
##   46      0    27
##   47      0    81
##   48      0    34
##   49      0    79
##   50     46     0
##   51      0    49
##   52      0    27
##   53      0    74
##   54      0    94
##   55      0    44
##   56      0    65
##   57      0    87
##   58      0    95
##   59     85     0
##   60      0    75
##   61      0    94
##   62     51     0
##   63      0   100
##   64      0    96
##   65     72     0
##   66      0    84
##   67      0    89
##   68     60     0
##   69      0    52
##   70      0    43
##   71      0    33
##   72      0    54
##   73      0    87
##   74      0    41
##   75      0    82
##   76      0    30
##   77      0    56
##   78      0    41
##   79      0    90
##   80      0    30
##   81      0    82
##   82      0    26
##   83      0    77
##   84      0    35
##   85      0    84
##   86      0    59
##   87     45     0
##   88      0    66
##   89     30     0
##   90     33     0
```

```r
# mikä on koulutason jakauma kielissä?
d %>%
  group_by(kouluID) %>%
  summarise(opetuskieli = first(opetuskieli)) %>% pull(opetuskieli) %>% table() 
```

```
## .
## ruotsi  suomi 
##     11     79
```


## Kuntatyyppi


```r
# jakauma
table(d$kuntatyyppi,useNA="always")
```

```
## 
## kaupunki maaseutu  taajama     <NA> 
##     2370     1322     1720        0
```

```r
# prosentteina
round(100*prop.table(table(d$kuntatyyppi,useNA="always")),1)
```

```
## 
## kaupunki maaseutu  taajama     <NA> 
##     43.8     24.4     31.8      0.0
```

Varmista, että koulut ovat aina samalla kuntatyypillä.


```r
d %>%
  group_by(kouluID) %>%
  summarise(kuntatyyppi = unique(kuntatyyppi))
```

```
## # A tibble: 90 × 2
##    kouluID kuntatyyppi
##      <int> <chr>      
##  1       1 maaseutu   
##  2       2 taajama    
##  3       3 maaseutu   
##  4       4 kaupunki   
##  5       5 maaseutu   
##  6       6 taajama    
##  7       7 kaupunki   
##  8       8 kaupunki   
##  9       9 kaupunki   
## 10      10 kaupunki   
## # ℹ 80 more rows
```

```r
# mikä on koulutason jakauma kuntatyypissä?
d %>%
  group_by(kouluID) %>%
  summarise(kuntatyyppi = unique(kuntatyyppi)) %>% pull(kuntatyyppi) %>% table() 
```

```
## .
## kaupunki maaseutu  taajama 
##       38       23       29
```

## Sukupuoli


```r
table(d$sukupuoli,useNA="always")
```

```
## 
## poika tyttö  <NA> 
##  2701  2711     0
```

```r
# prosentit
round(100*prop.table(table(d$sukupuoli,useNA="always")),1)
```

```
## 
## poika tyttö  <NA> 
##  49.9  50.1   0.0
```

Dummy- (1=tyttö,0=poika) ja efektikoodaa (0.5=tyttö, -0.5=poika) sukupuoli.


```r
d<-d %>%
  mutate(sp_dummy=case_when(sukupuoli=="tyttö"~1,
                            sukupuoli=="poika"~0),
         sp_eff=case_when(sukupuoli=="tyttö"~0.5,
                            sukupuoli=="poika"~-0.5))

table(d$sp_dummy,d$sp_eff)
```

```
##    
##     -0.5  0.5
##   0 2701    0
##   1    0 2711
```

### Onko koulujen sukupuolijakaumassa eroja?

Näin voisi esim. olla, jos vastaamisessa olisi sukupuolittuneisuutta koulukohtaisesti.


```r
# malli koulun satunnaisefektillä
sp_fit1<-glmer(sp_dummy~1+(1|kouluID),data=d,family=binomial(link="logit"))
summary(sp_fit1)
```

```
## Generalized linear mixed model fit by maximum likelihood (Laplace
##   Approximation) [glmerMod]
##  Family: binomial  ( logit )
## Formula: sp_dummy ~ 1 + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##   7505.2   7518.4  -3750.6   7501.2     5410 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -1.0517 -1.0001  0.9508  0.9946  1.0651 
## 
## Random effects:
##  Groups  Name        Variance Std.Dev.
##  kouluID (Intercept) 0.01234  0.1111  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##             Estimate Std. Error z value Pr(>|z|)
## (Intercept) 0.006287   0.029997    0.21    0.834
```

```r
# Malli ilman koulujen satunnaisefektiä
sp_fit0 <- glm(sp_dummy ~ 1,data=d,family=binomial(link="logit"))
summary(sp_fit0)
```

```
## 
## Call:
## glm(formula = sp_dummy ~ 1, family = binomial(link = "logit"), 
##     data = d)
## 
## Coefficients:
##             Estimate Std. Error z value Pr(>|z|)
## (Intercept) 0.003695   0.027186   0.136    0.892
## 
## (Dispersion parameter for binomial family taken to be 1)
## 
##     Null deviance: 7502.6  on 5411  degrees of freedom
## Residual deviance: 7502.6  on 5411  degrees of freedom
## AIC: 7504.6
## 
## Number of Fisher Scoring iterations: 3
```

```r
# Vertailu
anova(sp_fit1, sp_fit0, test = "LRT")
```

```
## Data: d
## Models:
## sp_fit0: sp_dummy ~ 1
## sp_fit1: sp_dummy ~ 1 + (1 | kouluID)
##         npar    AIC    BIC  logLik deviance  Chisq Df Pr(>Chisq)
## sp_fit0    1 7504.6 7511.2 -3751.3   7502.6                     
## sp_fit1    2 7505.2 7518.4 -3750.6   7501.2 1.4344  1      0.231
```

```r
# Satunnaisvaihtelun estimaatti koulutasolla
sp_var_koulu <- as.numeric(VarCorr(sp_fit1)$kouluID)

# Logistisen mallin jäännösvarianssi (latenttiskaalalla)
sp_var_resid <- (pi^2) / 3

# ICC
sp_ICC <- sp_var_koulu / (sp_var_koulu + sp_var_resid)
sp_ICC
```

```
## [1] 0.003736027
```

```r
# sama kontingenssitaulukoilla
tab <- table(d$kouluID, d$sp_dummy)
chisq.test(tab)
```

```
## 
## 	Pearson's Chi-squared test
## 
## data:  tab
## X-squared = 109.33, df = 89, p-value = 0.07077
```

```r
cramers_v(tab, bias.correct = TRUE, ci = 0.95)
```

```
## Cramer's V (adj.) |       95% CI
## --------------------------------
## 0.06              | [0.00, 1.00]
## 
## - One-sided CIs: upper bound fixed at [1.00].
```

## Asenne-muuttuja


```r
describe(d$asenne)
```

```
##    vars    n mean   sd median trimmed  mad min max range  skew kurtosis   se
## X1    1 5412  3.4 0.86   3.41    3.41 0.89   1   5     4 -0.16    -0.42 0.01
```

Onko vaihtelua koulujen välillä?


```r
asenne_fit1<-lmer(asenne~(1|kouluID),data=d,REML=F)
```

```
## boundary (singular) fit: see help('isSingular')
```

```r
summary(asenne_fit1)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: asenne ~ (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  13674.7  13694.5  -6834.4  13668.7     5409 
## 
## Scaled residuals: 
##      Min       1Q   Median       3Q      Max 
## -2.80675 -0.68842  0.01608  0.71427  1.86914 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.0000   0.0000  
##  Residual             0.7318   0.8555  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##              Estimate Std. Error        df t value Pr(>|t|)    
## (Intercept) 3.401e+00  1.163e-02 5.412e+03   292.5   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## optimizer (nloptwrap) convergence code: 0 (OK)
## boundary (singular) fit: see help('isSingular')
```

```r
asenne_fit0<-lm(asenne~1,data=d)
summary(asenne_fit0)
```

```
## 
## Call:
## lm(formula = asenne ~ 1, data = d)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -2.40104 -0.58891  0.01376  0.61102  1.59896 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  3.40104    0.01163   292.5   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.8555 on 5411 degrees of freedom
```

```r
# Vertailu
anova(asenne_fit1, asenne_fit0, test = "LRT")
```

```
## Data: d
## Models:
## asenne_fit0: asenne ~ 1
## asenne_fit1: asenne ~ (1 | kouluID)
##             npar   AIC   BIC  logLik deviance Chisq Df Pr(>Chisq)
## asenne_fit0    2 13673 13686 -6834.4    13669                    
## asenne_fit1    3 13675 13694 -6834.4    13669     0  1          1
```

## Osaamispistemäärä


```r
describe(d$osaamispistemaara)
```

```
##    vars    n mean   sd median trimmed  mad  min   max range skew kurtosis   se
## X1    1 5412 5.62 1.33   5.62    5.62 1.34 0.66 11.28 10.63    0     0.02 0.02
```

Onko vaihtelua koulujen välillä?


```r
osaamispistemaara_fit1<-lmer(osaamispistemaara~(1|kouluID),data=d,REML=F)
summary(osaamispistemaara_fit1)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17781.6  17801.3  -8887.8  17775.6     5409 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7458 -0.6713  0.0050  0.6767  3.8117 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2761   0.5255  
##  Residual             1.5013   1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##             Estimate Std. Error       df t value Pr(>|t|)    
## (Intercept)  5.64010    0.05824 89.97369   96.85   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
osaamispistemaara_fit0<-lm(osaamispistemaara~1,data=d)
summary(osaamispistemaara_fit0)
```

```
## 
## Call:
## lm(formula = osaamispistemaara ~ 1, data = d)
## 
## Residuals:
##     Min      1Q  Median      3Q     Max 
## -4.9614 -0.9038 -0.0037  0.8986  5.6645 
## 
## Coefficients:
##             Estimate Std. Error t value Pr(>|t|)    
## (Intercept)  5.61928    0.01812   310.1   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 1.333 on 5411 degrees of freedom
```

```r
# Vertailu
anova(osaamispistemaara_fit1, osaamispistemaara_fit0, test = "LRT")
```

```
## Data: d
## Models:
## osaamispistemaara_fit0: osaamispistemaara ~ 1
## osaamispistemaara_fit1: osaamispistemaara ~ (1 | kouluID)
##                        npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)
## osaamispistemaara_fit0    2 18473 18486 -9234.3    18469                     
## osaamispistemaara_fit1    3 17782 17801 -8887.8    17776 692.96  1  < 2.2e-16
##                           
## osaamispistemaara_fit0    
## osaamispistemaara_fit1 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(osaamispistemaara_fit1,bargraph = FALSE)
```

```
## $Decompositions
##                     total within between
## fixed, within   0.0000000      0      NA
## fixed, between  0.0000000     NA       0
## slope variation 0.0000000      0      NA
## mean variation  0.1553558     NA       1
## sigma2          0.8446442      1      NA
## 
## $R2s
##         total within between
## f1  0.0000000      0      NA
## f2  0.0000000     NA       0
## v   0.0000000      0      NA
## m   0.1553558     NA       1
## f   0.0000000     NA      NA
## fv  0.0000000      0      NA
## fvm 0.1553558     NA      NA
```


# Koulutason aineisto ja loput muuttujamuunnokset


```r
koulu_d<- d %>% group_by(kouluID) %>%
  summarise(n_per_koulu=n(),
            sp_dummy_koulu=mean(sp_dummy),
            sp_eff_koulu=mean(sp_eff),
            asenne_koulu=mean(asenne),
            osaamispistemaara_koulu=mean(osaamispistemaara),
            opetuskieli_koulu = first(opetuskieli),
            kuntatyyppi_koulu = first(kuntatyyppi))

koulu_d
```

```
## # A tibble: 90 × 8
##    kouluID n_per_koulu sp_dummy_koulu sp_eff_koulu asenne_koulu
##      <int>       <int>          <dbl>        <dbl>        <dbl>
##  1       1          52          0.442      -0.0577         3.37
##  2       2          46          0.565       0.0652         3.54
##  3       3          33          0.727       0.227          3.28
##  4       4          29          0.552       0.0517         3.34
##  5       5          62          0.629       0.129          3.47
##  6       6          40          0.55        0.05           3.40
##  7       7          28          0.464      -0.0357         3.43
##  8       8          94          0.5         0              3.37
##  9       9          38          0.474      -0.0263         3.52
## 10      10          80          0.488      -0.0125         3.35
## # ℹ 80 more rows
## # ℹ 3 more variables: osaamispistemaara_koulu <dbl>, opetuskieli_koulu <chr>,
## #   kuntatyyppi_koulu <chr>
```

```r
describe(koulu_d)
```

```
##                         vars  n  mean    sd median trimmed   mad   min    max
## kouluID                    1 90 45.50 26.12  45.50   45.50 33.36  1.00  90.00
## n_per_koulu                2 90 60.13 22.79  63.00   59.94 28.91 26.00 100.00
## sp_dummy_koulu             3 90  0.51  0.08   0.51    0.51  0.06  0.27   0.77
## sp_eff_koulu               4 90  0.01  0.08   0.01    0.01  0.06 -0.23   0.27
## asenne_koulu               5 90  3.40  0.12   3.40    3.41  0.11  3.00   3.71
## osaamispistemaara_koulu    6 90  5.64  0.56   5.69    5.64  0.56  4.06   7.46
## opetuskieli_koulu*         7 90  1.88  0.33   2.00    1.97  0.00  1.00   2.00
## kuntatyyppi_koulu*         8 90  1.90  0.86   2.00    1.88  1.48  1.00   3.00
##                         range  skew kurtosis   se
## kouluID                 89.00  0.00    -1.24 2.75
## n_per_koulu             74.00 -0.02    -1.39 2.40
## sp_dummy_koulu           0.50  0.16     1.50 0.01
## sp_eff_koulu             0.50  0.16     1.50 0.01
## asenne_koulu             0.71 -0.21     0.84 0.01
## osaamispistemaara_koulu  3.41  0.10     0.63 0.06
## opetuskieli_koulu*       1.00 -2.27     3.18 0.03
## kuntatyyppi_koulu*       2.00  0.19    -1.64 0.09
```

Linkitä koulutasonaineisto yksilötason aineistoon.


```r
d <- left_join(x=d,y=koulu_d,by="kouluID")
str(d)
```

```
## 'data.frame':	5412 obs. of  16 variables:
##  $ oppilasID              : int  1 2 3 4 5 6 7 8 9 10 ...
##  $ kouluID                : int  1 1 1 1 1 1 1 1 1 1 ...
##  $ opetuskieli            : chr  "suomi" "suomi" "suomi" "suomi" ...
##  $ kuntatyyppi            : chr  "maaseutu" "maaseutu" "maaseutu" "maaseutu" ...
##  $ sukupuoli              : chr  "poika" "poika" "poika" "poika" ...
##  $ asenne                 : num  3.35 2.89 3.09 4.57 2.31 ...
##  $ osaamispistemaara      : num  5.05 5.67 4.78 7.83 6.47 ...
##  $ sp_dummy               : num  0 0 0 0 0 1 0 1 0 1 ...
##  $ sp_eff                 : num  -0.5 -0.5 -0.5 -0.5 -0.5 0.5 -0.5 0.5 -0.5 0.5 ...
##  $ n_per_koulu            : int  52 52 52 52 52 52 52 52 52 52 ...
##  $ sp_dummy_koulu         : num  0.442 0.442 0.442 0.442 0.442 ...
##  $ sp_eff_koulu           : num  -0.0577 -0.0577 -0.0577 -0.0577 -0.0577 ...
##  $ asenne_koulu           : num  3.37 3.37 3.37 3.37 3.37 ...
##  $ osaamispistemaara_koulu: num  6 6 6 6 6 ...
##  $ opetuskieli_koulu      : chr  "suomi" "suomi" "suomi" "suomi" ...
##  $ kuntatyyppi_koulu      : chr  "maaseutu" "maaseutu" "maaseutu" "maaseutu" ...
```

Keskistä yksilötason muuttujat koulun sisään ja dummy-koodaa myös kieli ja kuntatyyppi


```r
d <- d %>%
  mutate(sp_dummy_kesk=sp_dummy-sp_dummy_koulu,
         sp_eff_kesk=sp_eff-sp_eff_koulu,
         asenne_kesk=asenne-asenne_koulu,
         osaamispistemaara_kesk=osaamispistemaara_koulu-osaamispistemaara_koulu,
         ruotsi=case_when(opetuskieli=="ruotsi"~1,
                          opetuskieli=="suomi"~0),
         suomi=case_when(opetuskieli=="ruotsi"~0,
                          opetuskieli=="suomi"~1),
         maaseutu=case_when(kuntatyyppi=="maaseutu"~1,
                          kuntatyyppi=="kaupunki"~0,
                          kuntatyyppi=="taajama"~0),
         taajama=case_when(kuntatyyppi=="maaseutu"~0,
                          kuntatyyppi=="kaupunki"~0,
                          kuntatyyppi=="taajama"~1),
         kaupunki=case_when(kuntatyyppi=="maaseutu"~0,
                          kuntatyyppi=="kaupunki"~1,
                          kuntatyyppi=="taajama"~0))

# keskistä koulutason dummyt
d$sp_dummy_koulu_kesk<-d$sp_dummy_koulu-mean(koulu_d$sp_dummy_koulu)
d$sp_eff_koulu_kesk<-d$sp_eff_koulu-mean(koulu_d$sp_eff_koulu)
```

# Analyysi

Mitä koulutuksellisesta tasa-arvosta voidaan sanoa tämän aineiston perusteella?

## Sukupuolierot osaamispistemäärässä

Koko aineisto välittämättä koulutason vaihtelusta


```r
d_osaaminen_total<-
  d_pooled_sd(data=d,group.var = "sukupuoli",
              group.values = c("tyttö","poika"),
              var=c("osaamispistemaara"),infer=T)
round(d_osaaminen_total,2)
```

```
##      n.tyttö n.poika m.tyttö m.poika sd.tyttö sd.poika pooled.sd diff   D
## [1,]    2711    2701    5.94     5.3     1.25     1.34      1.29 0.64 0.5
##      t_stat      df p
## [1,]  18.22 5383.71 0
```

Laske sama kullekin koululle. Tästä saadaan myös pooled keskihajonta.


```r
d_osaamispistemaara_list<-list()

for (i in unique(d$kouluID)){
  d_temp<-d %>% filter(kouluID==i)
  d_osaamispistemaara_list[[i]]<-
    cbind(kouluID=i,d_pooled_sd(data=d_temp,group.var = "sukupuoli",
              group.values = c("tyttö","poika"),
              var=c("osaamispistemaara"),infer=T))
}

d_osaamispistemaara_koulu<-data.frame(do.call(rbind,d_osaamispistemaara_list))
round(d_osaamispistemaara_koulu,2)
```

```
##    kouluID n.tyttö n.poika m.tyttö m.poika sd.tyttö sd.poika pooled.sd  diff
## 1        1      23      29    6.26    5.79     1.32     1.23      1.27  0.47
## 2        2      26      20    7.04    6.39     1.14     0.78      1.00  0.65
## 3        3      24       9    5.64    4.89     0.79     1.01      0.85  0.74
## 4        4      16      13    5.48    5.80     0.95     1.24      1.09 -0.32
## 5        5      39      23    5.54    4.44     1.05     1.47      1.22  1.10
## 6        6      22      18    6.66    5.77     0.98     1.23      1.10  0.89
## 7        7      13      15    6.95    5.77     1.17     1.32      1.25  1.19
## 8        8      47      47    6.52    5.90     1.12     1.14      1.13  0.63
## 9        9      18      20    6.30    5.68     1.39     1.38      1.38  0.62
## 10      10      39      41    5.69    4.87     1.41     1.09      1.26  0.82
## 11      11      46      40    6.10    5.52     1.17     1.31      1.24  0.58
## 12      12      14      14    6.03    5.20     1.52     1.19      1.37  0.83
## 13      13      15      13    5.94    5.37     1.23     1.71      1.47  0.57
## 14      14      22      23    5.68    5.16     1.05     1.36      1.22  0.52
## 15      15      30      34    6.33    5.29     1.06     1.12      1.09  1.04
## 16      16      30      50    5.39    4.83     0.98     1.09      1.05  0.56
## 17      17      48      43    6.64    5.95     1.31     1.24      1.28  0.69
## 18      18      17      12    6.78    6.08     0.91     0.91      0.91  0.70
## 19      19      40      50    6.42    5.77     1.35     1.23      1.28  0.65
## 20      20      36      35    6.15    5.27     1.46     1.14      1.31  0.87
## 21      21      39      25    5.68    4.31     1.28     0.90      1.15  1.37
## 22      22      23      49    6.53    6.03     1.26     1.05      1.12  0.50
## 23      23      13      14    5.63    4.99     0.67     1.25      1.01  0.64
## 24      24      30      35    6.57    5.90     1.25     1.44      1.36  0.67
## 25      25      44      52    5.47    4.70     1.10     0.97      1.03  0.77
## 26      26      30      26    5.66    4.89     1.11     1.15      1.13  0.78
## 27      27      31      35    5.22    4.80     1.36     1.33      1.34  0.42
## 28      28      35      32    7.65    7.26     1.23     1.42      1.33  0.39
## 29      29      20       6    5.34    4.64     0.97     1.46      1.09  0.69
## 30      30      39      39    5.61    4.89     1.08     1.15      1.12  0.73
## 31      31      33      40    6.26    6.05     1.12     1.14      1.13  0.20
## 32      32      39      41    5.15    3.78     1.05     1.37      1.22  1.37
## 33      33      45      30    6.47    5.45     1.07     1.17      1.11  1.02
## 34      34      16      14    6.03    5.86     0.89     1.17      1.03  0.17
## 35      35      29      44    5.95    5.56     0.90     1.10      1.02  0.40
## 36      36      46      27    5.48    4.77     1.13     1.65      1.34  0.71
## 37      37      39      42    6.29    5.42     1.19     1.23      1.21  0.87
## 38      38      16      16    6.32    5.43     0.99     1.33      1.17  0.89
## 39      39      29      21    5.79    4.95     1.34     1.02      1.22  0.83
## 40      40      16      25    6.55    5.23     1.16     1.21      1.19  1.32
## 41      41      48      39    5.38    4.95     1.11     1.32      1.21  0.43
## 42      42      18      14    4.06    4.06     1.42     0.92      1.22  0.00
## 43      43      30      16    5.64    5.61     1.06     1.49      1.22  0.03
## 44      44      30      29    5.25    4.64     1.05     1.31      1.18  0.61
## 45      45      34      31    6.44    5.58     1.26     1.14      1.20  0.87
## 46      46       9      18    6.10    4.80     1.06     1.32      1.25  1.29
## 47      47      41      40    5.40    4.64     1.12     1.29      1.21  0.76
## 48      48      14      20    6.51    5.54     1.26     1.06      1.15  0.97
## 49      49      35      44    5.46    4.92     1.12     1.08      1.10  0.54
## 50      50      21      25    6.16    5.91     1.22     1.18      1.20  0.25
## 51      51      24      25    6.20    5.49     1.08     1.06      1.07  0.71
## 52      52      15      12    6.96    6.45     1.26     1.22      1.24  0.52
## 53      53      32      42    5.85    5.43     1.16     1.11      1.13  0.42
## 54      54      37      57    6.28    5.74     1.26     1.22      1.24  0.54
## 55      55      23      21    6.65    6.66     0.97     1.22      1.09 -0.01
## 56      56      41      24    6.55    6.22     1.37     1.15      1.29  0.33
## 57      57      39      48    5.63    5.57     1.19     1.28      1.24  0.06
## 58      58      41      54    6.05    5.44     1.23     1.15      1.18  0.61
## 59      59      50      35    6.31    5.67     1.10     1.33      1.20  0.65
## 60      60      35      40    5.88    4.69     1.03     1.26      1.16  1.19
## 61      61      49      45    5.03    4.33     1.04     1.20      1.12  0.69
## 62      62      26      25    5.78    5.21     0.80     1.11      0.96  0.57
## 63      63      50      50    6.15    5.41     1.17     1.31      1.24  0.74
## 64      64      51      45    5.39    5.09     1.15     1.21      1.18  0.30
## 65      65      38      34    6.43    5.78     1.33     1.20      1.27  0.65
## 66      66      39      45    6.92    5.82     0.99     1.26      1.14  1.10
## 67      67      51      38    6.00    5.29     1.11     1.05      1.09  0.71
## 68      68      31      29    6.18    5.06     0.85     1.25      1.06  1.12
## 69      69      21      31    6.56    6.33     1.52     1.41      1.46  0.23
## 70      70      23      20    6.43    5.26     0.87     1.13      1.00  1.17
## 71      71      17      16    6.63    5.13     1.09     1.03      1.06  1.50
## 72      72      29      25    5.21    4.64     0.87     1.43      1.17  0.57
## 73      73      40      47    5.94    5.48     1.13     1.26      1.21  0.46
## 74      74      21      20    5.83    5.11     1.29     1.28      1.29  0.72
## 75      75      39      43    5.77    5.46     1.12     0.98      1.05  0.31
## 76      76      18      12    6.33    5.20     1.04     0.96      1.01  1.13
## 77      77      24      32    6.31    5.42     1.29     1.36      1.33  0.89
## 78      78      23      18    5.45    4.30     0.98     0.78      0.90  1.15
## 79      79      49      41    4.97    4.24     0.90     1.20      1.05  0.74
## 80      80       8      22    6.11    5.71     1.51     1.46      1.48  0.40
## 81      81      43      39    5.32    4.40     1.11     1.55      1.34  0.92
## 82      82      16      10    5.49    5.60     0.90     1.03      0.95 -0.11
## 83      83      42      35    5.76    5.23     0.91     1.25      1.07  0.54
## 84      84      17      18    5.12    4.19     1.05     1.08      1.07  0.93
## 85      85      37      47    5.68    4.96     1.03     1.11      1.07  0.72
## 86      86      33      26    5.28    4.83     1.00     1.30      1.14  0.45
## 87      87      19      26    6.24    5.83     1.07     1.22      1.16  0.41
## 88      88      29      37    5.68    5.10     1.36     1.17      1.26  0.58
## 89      89      16      14    5.91    5.58     0.60     1.19      0.92  0.33
## 90      90      18      15    5.65    4.72     1.27     1.01      1.16  0.93
##        D t_stat    df    p
## 1   0.37   1.33 45.62 0.19
## 2   0.65   2.30 43.53 0.03
## 3   0.87   2.00 11.91 0.07
## 4  -0.29  -0.77 22.21 0.45
## 5   0.90   3.14 35.26 0.00
## 6   0.81   2.49 32.16 0.02
## 7   0.95   2.52 25.98 0.02
## 8   0.56   2.70 91.98 0.01
## 9   0.45   1.37 35.54 0.18
## 10  0.65   2.89 71.75 0.01
## 11  0.47   2.16 78.99 0.03
## 12  0.61   1.61 24.53 0.12
## 13  0.38   0.99 21.50 0.33
## 14  0.43   1.45 41.24 0.16
## 15  0.95   3.80 61.69 0.00
## 16  0.53   2.37 66.15 0.02
## 17  0.54   2.58 88.73 0.01
## 18  0.76   2.03 23.83 0.05
## 19  0.50   2.34 79.71 0.02
## 20  0.66   2.81 65.91 0.01
## 21  1.19   5.00 61.41 0.00
## 22  0.45   1.66 36.96 0.11
## 23  0.63   1.67 20.28 0.11
## 24  0.49   1.99 62.99 0.05
## 25  0.75   3.60 86.72 0.00
## 26  0.69   2.56 52.18 0.01
## 27  0.31   1.27 62.57 0.21
## 28  0.30   1.20 61.60 0.23
## 29  0.64   1.09  6.37 0.31
## 30  0.65   2.87 75.76 0.01
## 31  0.18   0.76 68.83 0.45
## 32  1.12   5.05 74.62 0.00
## 33  0.92   3.84 58.18 0.00
## 34  0.17   0.44 24.06 0.66
## 35  0.39   1.68 67.73 0.10
## 36  0.53   1.99 40.52 0.05
## 37  0.72   3.26 78.85 0.00
## 38  0.76   2.15 27.67 0.04
## 39  0.69   2.50 47.83 0.02
## 40  1.11   3.50 33.29 0.00
## 41  0.36   1.64 74.33 0.11
## 42  0.00   0.00 29.19 1.00
## 43  0.03   0.08 23.29 0.94
## 44  0.52   1.97 53.63 0.05
## 45  0.72   2.93 62.99 0.00
## 46  1.04   2.74 19.65 0.01
## 47  0.63   2.83 76.97 0.01
## 48  0.84   2.34 24.87 0.03
## 49  0.49   2.16 71.67 0.03
## 50  0.21   0.70 42.09 0.49
## 51  0.67   2.34 46.83 0.02
## 52  0.42   1.08 24.09 0.29
## 53  0.37   1.55 65.50 0.13
## 54  0.44   2.06 74.93 0.04
## 55 -0.01  -0.04 38.10 0.97
## 56  0.25   1.04 55.17 0.30
## 57  0.05   0.22 83.48 0.82
## 58  0.51   2.45 82.80 0.02
## 59  0.54   2.37 64.40 0.02
## 60  1.03   4.49 72.69 0.00
## 61  0.62   2.97 87.61 0.00
## 62  0.60   2.12 43.77 0.04
## 63  0.60   3.00 96.76 0.00
## 64  0.26   1.26 91.13 0.21
## 65  0.51   2.17 69.99 0.03
## 66  0.96   4.48 81.36 0.00
## 67  0.65   3.07 82.21 0.00
## 68  1.06   4.05 48.97 0.00
## 69  0.16   0.55 40.95 0.58
## 70  1.17   3.76 35.38 0.00
## 71  1.41   4.05 31.00 0.00
## 72  0.49   1.73 38.47 0.09
## 73  0.38   1.79 84.74 0.08
## 74  0.56   1.79 38.91 0.08
## 75  0.30   1.34 75.94 0.18
## 76  1.12   3.05 25.00 0.01
## 77  0.67   2.50 51.00 0.02
## 78  1.29   4.21 38.99 0.00
## 79  0.70   3.23 72.71 0.00
## 80  0.27   0.65 12.10 0.53
## 81  0.69   3.07 68.20 0.00
## 82 -0.12  -0.28 17.33 0.78
## 83  0.50   2.12 60.91 0.04
## 84  0.87   2.58 32.97 0.01
## 85  0.67   3.06 79.59 0.00
## 86  0.39   1.44 45.82 0.16
## 87  0.35   1.20 41.56 0.24
## 88  0.46   1.83 55.41 0.07
## 89  0.36   0.95 18.68 0.36
## 90  0.80   2.35 30.95 0.03
```

Linkitä aineisto sekä yksilö, että koulutason dataan


```r
d<-left_join(x=d,y=d_osaamispistemaara_koulu,by="kouluID")
koulu_d<-left_join(x=koulu_d,y=d_osaamispistemaara_koulu,by="kouluID")
```

Laske karkea arvio yleiskeskihajonnasta laskemalla keskihajonnan keskiarvo sukupuoli-koulu-ryhmien yli.


```r
pooled_sd_tyttö<-mean(d_osaamispistemaara_koulu$sd.tyttö)
pooled_sd_poika<-mean(d_osaamispistemaara_koulu$sd.poika)
pooled_sd_total<-mean(c(pooled_sd_tyttö,pooled_sd_poika))

c(pooled_sd_tyttö,pooled_sd_poika,pooled_sd_total)
```

```
## [1] 1.124366 1.206322 1.165344
```

Laske koko aineiston keskihajonnnalla skaalattu osaaminen


```r
d$osaamispistemaara_std<-(d$osaamispistemaara-mean(d$osaamispistemaara))/pooled_sd_total
```

Laske keskivirheet ja luottamusvälit koulukohtaisille sukupuoli-keskiarvoille:


```r
d_osaamispistemaara_koulu$sem.tyttö<-
  d_osaamispistemaara_koulu$sd.tyttö/sqrt(d_osaamispistemaara_koulu$n.tyttö)

d_osaamispistemaara_koulu$sem.poika<-
  d_osaamispistemaara_koulu$sd.poika/sqrt(d_osaamispistemaara_koulu$n.poika)

d_osaamispistemaara_koulu$LL.tyttö<-
  d_osaamispistemaara_koulu$m.tyttö+qnorm(.025)*d_osaamispistemaara_koulu$sem.tyttö
d_osaamispistemaara_koulu$UL.tyttö<-
  d_osaamispistemaara_koulu$m.tyttö+qnorm(.975)*d_osaamispistemaara_koulu$sem.tyttö


d_osaamispistemaara_koulu$LL.poika<-
  d_osaamispistemaara_koulu$m.poika+qnorm(.025)*d_osaamispistemaara_koulu$sem.poika
d_osaamispistemaara_koulu$UL.poika<-
  d_osaamispistemaara_koulu$m.poika+qnorm(.975)*d_osaamispistemaara_koulu$sem.poika

round(d_osaamispistemaara_koulu,2)
```

```
##    kouluID n.tyttö n.poika m.tyttö m.poika sd.tyttö sd.poika pooled.sd  diff
## 1        1      23      29    6.26    5.79     1.32     1.23      1.27  0.47
## 2        2      26      20    7.04    6.39     1.14     0.78      1.00  0.65
## 3        3      24       9    5.64    4.89     0.79     1.01      0.85  0.74
## 4        4      16      13    5.48    5.80     0.95     1.24      1.09 -0.32
## 5        5      39      23    5.54    4.44     1.05     1.47      1.22  1.10
## 6        6      22      18    6.66    5.77     0.98     1.23      1.10  0.89
## 7        7      13      15    6.95    5.77     1.17     1.32      1.25  1.19
## 8        8      47      47    6.52    5.90     1.12     1.14      1.13  0.63
## 9        9      18      20    6.30    5.68     1.39     1.38      1.38  0.62
## 10      10      39      41    5.69    4.87     1.41     1.09      1.26  0.82
## 11      11      46      40    6.10    5.52     1.17     1.31      1.24  0.58
## 12      12      14      14    6.03    5.20     1.52     1.19      1.37  0.83
## 13      13      15      13    5.94    5.37     1.23     1.71      1.47  0.57
## 14      14      22      23    5.68    5.16     1.05     1.36      1.22  0.52
## 15      15      30      34    6.33    5.29     1.06     1.12      1.09  1.04
## 16      16      30      50    5.39    4.83     0.98     1.09      1.05  0.56
## 17      17      48      43    6.64    5.95     1.31     1.24      1.28  0.69
## 18      18      17      12    6.78    6.08     0.91     0.91      0.91  0.70
## 19      19      40      50    6.42    5.77     1.35     1.23      1.28  0.65
## 20      20      36      35    6.15    5.27     1.46     1.14      1.31  0.87
## 21      21      39      25    5.68    4.31     1.28     0.90      1.15  1.37
## 22      22      23      49    6.53    6.03     1.26     1.05      1.12  0.50
## 23      23      13      14    5.63    4.99     0.67     1.25      1.01  0.64
## 24      24      30      35    6.57    5.90     1.25     1.44      1.36  0.67
## 25      25      44      52    5.47    4.70     1.10     0.97      1.03  0.77
## 26      26      30      26    5.66    4.89     1.11     1.15      1.13  0.78
## 27      27      31      35    5.22    4.80     1.36     1.33      1.34  0.42
## 28      28      35      32    7.65    7.26     1.23     1.42      1.33  0.39
## 29      29      20       6    5.34    4.64     0.97     1.46      1.09  0.69
## 30      30      39      39    5.61    4.89     1.08     1.15      1.12  0.73
## 31      31      33      40    6.26    6.05     1.12     1.14      1.13  0.20
## 32      32      39      41    5.15    3.78     1.05     1.37      1.22  1.37
## 33      33      45      30    6.47    5.45     1.07     1.17      1.11  1.02
## 34      34      16      14    6.03    5.86     0.89     1.17      1.03  0.17
## 35      35      29      44    5.95    5.56     0.90     1.10      1.02  0.40
## 36      36      46      27    5.48    4.77     1.13     1.65      1.34  0.71
## 37      37      39      42    6.29    5.42     1.19     1.23      1.21  0.87
## 38      38      16      16    6.32    5.43     0.99     1.33      1.17  0.89
## 39      39      29      21    5.79    4.95     1.34     1.02      1.22  0.83
## 40      40      16      25    6.55    5.23     1.16     1.21      1.19  1.32
## 41      41      48      39    5.38    4.95     1.11     1.32      1.21  0.43
## 42      42      18      14    4.06    4.06     1.42     0.92      1.22  0.00
## 43      43      30      16    5.64    5.61     1.06     1.49      1.22  0.03
## 44      44      30      29    5.25    4.64     1.05     1.31      1.18  0.61
## 45      45      34      31    6.44    5.58     1.26     1.14      1.20  0.87
## 46      46       9      18    6.10    4.80     1.06     1.32      1.25  1.29
## 47      47      41      40    5.40    4.64     1.12     1.29      1.21  0.76
## 48      48      14      20    6.51    5.54     1.26     1.06      1.15  0.97
## 49      49      35      44    5.46    4.92     1.12     1.08      1.10  0.54
## 50      50      21      25    6.16    5.91     1.22     1.18      1.20  0.25
## 51      51      24      25    6.20    5.49     1.08     1.06      1.07  0.71
## 52      52      15      12    6.96    6.45     1.26     1.22      1.24  0.52
## 53      53      32      42    5.85    5.43     1.16     1.11      1.13  0.42
## 54      54      37      57    6.28    5.74     1.26     1.22      1.24  0.54
## 55      55      23      21    6.65    6.66     0.97     1.22      1.09 -0.01
## 56      56      41      24    6.55    6.22     1.37     1.15      1.29  0.33
## 57      57      39      48    5.63    5.57     1.19     1.28      1.24  0.06
## 58      58      41      54    6.05    5.44     1.23     1.15      1.18  0.61
## 59      59      50      35    6.31    5.67     1.10     1.33      1.20  0.65
## 60      60      35      40    5.88    4.69     1.03     1.26      1.16  1.19
## 61      61      49      45    5.03    4.33     1.04     1.20      1.12  0.69
## 62      62      26      25    5.78    5.21     0.80     1.11      0.96  0.57
## 63      63      50      50    6.15    5.41     1.17     1.31      1.24  0.74
## 64      64      51      45    5.39    5.09     1.15     1.21      1.18  0.30
## 65      65      38      34    6.43    5.78     1.33     1.20      1.27  0.65
## 66      66      39      45    6.92    5.82     0.99     1.26      1.14  1.10
## 67      67      51      38    6.00    5.29     1.11     1.05      1.09  0.71
## 68      68      31      29    6.18    5.06     0.85     1.25      1.06  1.12
## 69      69      21      31    6.56    6.33     1.52     1.41      1.46  0.23
## 70      70      23      20    6.43    5.26     0.87     1.13      1.00  1.17
## 71      71      17      16    6.63    5.13     1.09     1.03      1.06  1.50
## 72      72      29      25    5.21    4.64     0.87     1.43      1.17  0.57
## 73      73      40      47    5.94    5.48     1.13     1.26      1.21  0.46
## 74      74      21      20    5.83    5.11     1.29     1.28      1.29  0.72
## 75      75      39      43    5.77    5.46     1.12     0.98      1.05  0.31
## 76      76      18      12    6.33    5.20     1.04     0.96      1.01  1.13
## 77      77      24      32    6.31    5.42     1.29     1.36      1.33  0.89
## 78      78      23      18    5.45    4.30     0.98     0.78      0.90  1.15
## 79      79      49      41    4.97    4.24     0.90     1.20      1.05  0.74
## 80      80       8      22    6.11    5.71     1.51     1.46      1.48  0.40
## 81      81      43      39    5.32    4.40     1.11     1.55      1.34  0.92
## 82      82      16      10    5.49    5.60     0.90     1.03      0.95 -0.11
## 83      83      42      35    5.76    5.23     0.91     1.25      1.07  0.54
## 84      84      17      18    5.12    4.19     1.05     1.08      1.07  0.93
## 85      85      37      47    5.68    4.96     1.03     1.11      1.07  0.72
## 86      86      33      26    5.28    4.83     1.00     1.30      1.14  0.45
## 87      87      19      26    6.24    5.83     1.07     1.22      1.16  0.41
## 88      88      29      37    5.68    5.10     1.36     1.17      1.26  0.58
## 89      89      16      14    5.91    5.58     0.60     1.19      0.92  0.33
## 90      90      18      15    5.65    4.72     1.27     1.01      1.16  0.93
##        D t_stat    df    p sem.tyttö sem.poika LL.tyttö UL.tyttö LL.poika
## 1   0.37   1.33 45.62 0.19      0.28      0.23     5.72     6.80     5.34
## 2   0.65   2.30 43.53 0.03      0.22      0.17     6.60     7.48     6.05
## 3   0.87   2.00 11.91 0.07      0.16      0.34     5.32     5.95     4.23
## 4  -0.29  -0.77 22.21 0.45      0.24      0.34     5.01     5.94     5.12
## 5   0.90   3.14 35.26 0.00      0.17      0.31     5.21     5.87     3.84
## 6   0.81   2.49 32.16 0.02      0.21      0.29     6.25     7.07     5.21
## 7   0.95   2.52 25.98 0.02      0.32      0.34     6.32     7.59     5.10
## 8   0.56   2.70 91.98 0.01      0.16      0.17     6.20     6.84     5.57
## 9   0.45   1.37 35.54 0.18      0.33      0.31     5.66     6.94     5.08
## 10  0.65   2.89 71.75 0.01      0.23      0.17     5.24     6.13     4.53
## 11  0.47   2.16 78.99 0.03      0.17      0.21     5.76     6.44     5.11
## 12  0.61   1.61 24.53 0.12      0.41      0.32     5.23     6.83     4.58
## 13  0.38   0.99 21.50 0.33      0.32      0.48     5.32     6.56     4.44
## 14  0.43   1.45 41.24 0.16      0.22      0.28     5.24     6.12     4.61
## 15  0.95   3.80 61.69 0.00      0.19      0.19     5.95     6.71     4.92
## 16  0.53   2.37 66.15 0.02      0.18      0.15     5.04     5.74     4.53
## 17  0.54   2.58 88.73 0.01      0.19      0.19     6.26     7.01     5.58
## 18  0.76   2.03 23.83 0.05      0.22      0.26     6.34     7.21     5.56
## 19  0.50   2.34 79.71 0.02      0.21      0.17     6.00     6.83     5.43
## 20  0.66   2.81 65.91 0.01      0.24      0.19     5.67     6.62     4.90
## 21  1.19   5.00 61.41 0.00      0.21      0.18     5.28     6.08     3.96
## 22  0.45   1.66 36.96 0.11      0.26      0.15     6.01     7.04     5.73
## 23  0.63   1.67 20.28 0.11      0.19      0.33     5.26     5.99     4.34
## 24  0.49   1.99 62.99 0.05      0.23      0.24     6.12     7.02     5.43
## 25  0.75   3.60 86.72 0.00      0.17      0.13     5.15     5.80     4.44
## 26  0.69   2.56 52.18 0.01      0.20      0.23     5.27     6.06     4.44
## 27  0.31   1.27 62.57 0.21      0.25      0.22     4.74     5.70     4.36
## 28  0.30   1.20 61.60 0.23      0.21      0.25     7.24     8.06     6.77
## 29  0.64   1.09  6.37 0.31      0.22      0.60     4.91     5.76     3.47
## 30  0.65   2.87 75.76 0.01      0.17      0.18     5.27     5.95     4.53
## 31  0.18   0.76 68.83 0.45      0.20      0.18     5.87     6.64     5.70
## 32  1.12   5.05 74.62 0.00      0.17      0.21     4.82     5.48     3.36
## 33  0.92   3.84 58.18 0.00      0.16      0.21     6.16     6.78     5.03
## 34  0.17   0.44 24.06 0.66      0.22      0.31     5.59     6.46     5.24
## 35  0.39   1.68 67.73 0.10      0.17      0.17     5.62     6.28     5.23
## 36  0.53   1.99 40.52 0.05      0.17      0.32     5.16     5.81     4.15
## 37  0.72   3.26 78.85 0.00      0.19      0.19     5.92     6.67     5.05
## 38  0.76   2.15 27.67 0.04      0.25      0.33     5.83     6.80     4.78
## 39  0.69   2.50 47.83 0.02      0.25      0.22     5.30     6.27     4.52
## 40  1.11   3.50 33.29 0.00      0.29      0.24     5.98     7.12     4.75
## 41  0.36   1.64 74.33 0.11      0.16      0.21     5.07     5.70     4.53
## 42  0.00   0.00 29.19 1.00      0.33      0.25     3.40     4.71     3.58
## 43  0.03   0.08 23.29 0.94      0.19      0.37     5.27     6.02     4.88
## 44  0.52   1.97 53.63 0.05      0.19      0.24     4.87     5.62     4.16
## 45  0.72   2.93 62.99 0.00      0.22      0.20     6.02     6.87     5.18
## 46  1.04   2.74 19.65 0.01      0.35      0.31     5.40     6.79     4.19
## 47  0.63   2.83 76.97 0.01      0.18      0.20     5.06     5.74     4.24
## 48  0.84   2.34 24.87 0.03      0.34      0.24     5.85     7.17     5.08
## 49  0.49   2.16 71.67 0.03      0.19      0.16     5.09     5.83     4.60
## 50  0.21   0.70 42.09 0.49      0.27      0.24     5.64     6.69     5.45
## 51  0.67   2.34 46.83 0.02      0.22      0.21     5.77     6.63     5.07
## 52  0.42   1.08 24.09 0.29      0.33      0.35     6.32     7.60     5.76
## 53  0.37   1.55 65.50 0.13      0.20      0.17     5.45     6.25     5.09
## 54  0.44   2.06 74.93 0.04      0.21      0.16     5.87     6.68     5.42
## 55 -0.01  -0.04 38.10 0.97      0.20      0.27     6.25     7.04     6.14
## 56  0.25   1.04 55.17 0.30      0.21      0.23     6.13     6.97     5.76
## 57  0.05   0.22 83.48 0.82      0.19      0.18     5.26     6.01     5.21
## 58  0.51   2.45 82.80 0.02      0.19      0.16     5.67     6.42     5.13
## 59  0.54   2.37 64.40 0.02      0.16      0.22     6.01     6.62     5.23
## 60  1.03   4.49 72.69 0.00      0.17      0.20     5.54     6.23     4.30
## 61  0.62   2.97 87.61 0.00      0.15      0.18     4.73     5.32     3.99
## 62  0.60   2.12 43.77 0.04      0.16      0.22     5.47     6.09     4.78
## 63  0.60   3.00 96.76 0.00      0.16      0.18     5.83     6.47     5.05
## 64  0.26   1.26 91.13 0.21      0.16      0.18     5.08     5.71     4.74
## 65  0.51   2.17 69.99 0.03      0.22      0.21     6.01     6.85     5.38
## 66  0.96   4.48 81.36 0.00      0.16      0.19     6.61     7.23     5.45
## 67  0.65   3.07 82.21 0.00      0.16      0.17     5.70     6.31     4.96
## 68  1.06   4.05 48.97 0.00      0.15      0.23     5.88     6.48     4.60
## 69  0.16   0.55 40.95 0.58      0.33      0.25     5.91     7.21     5.83
## 70  1.17   3.76 35.38 0.00      0.18      0.25     6.08     6.78     4.77
## 71  1.41   4.05 31.00 0.00      0.27      0.26     6.11     7.15     4.63
## 72  0.49   1.73 38.47 0.09      0.16      0.29     4.89     5.53     4.08
## 73  0.38   1.79 84.74 0.08      0.18      0.18     5.59     6.29     5.12
## 74  0.56   1.79 38.91 0.08      0.28      0.29     5.28     6.38     4.55
## 75  0.30   1.34 75.94 0.18      0.18      0.15     5.42     6.12     5.17
## 76  1.12   3.05 25.00 0.01      0.25      0.28     5.85     6.81     4.65
## 77  0.67   2.50 51.00 0.02      0.26      0.24     5.79     6.82     4.95
## 78  1.29   4.21 38.99 0.00      0.20      0.18     5.05     5.85     3.94
## 79  0.70   3.23 72.71 0.00      0.13      0.19     4.72     5.23     3.87
## 80  0.27   0.65 12.10 0.53      0.54      0.31     5.06     7.16     5.10
## 81  0.69   3.07 68.20 0.00      0.17      0.25     4.99     5.66     3.92
## 82 -0.12  -0.28 17.33 0.78      0.22      0.32     5.05     5.93     4.96
## 83  0.50   2.12 60.91 0.04      0.14      0.21     5.49     6.04     4.82
## 84  0.87   2.58 32.97 0.01      0.25      0.25     4.62     5.62     3.69
## 85  0.67   3.06 79.59 0.00      0.17      0.16     5.35     6.01     4.65
## 86  0.39   1.44 45.82 0.16      0.17      0.26     4.94     5.62     4.33
## 87  0.35   1.20 41.56 0.24      0.25      0.24     5.76     6.72     5.36
## 88  0.46   1.83 55.41 0.07      0.25      0.19     5.19     6.18     4.72
## 89  0.36   0.95 18.68 0.36      0.15      0.32     5.62     6.21     4.96
## 90  0.80   2.35 30.95 0.03      0.30      0.26     5.07     6.24     4.21
##    UL.poika
## 1      6.23
## 2      6.73
## 3      5.55
## 4      6.47
## 5      5.04
## 6      6.34
## 7      6.43
## 8      6.22
## 9      6.29
## 10     5.20
## 11     5.93
## 12     5.82
## 13     6.31
## 14     5.71
## 15     5.67
## 16     5.13
## 17     6.32
## 18     6.59
## 19     6.11
## 20     5.65
## 21     4.67
## 22     6.32
## 23     5.64
## 24     6.38
## 25     4.97
## 26     5.33
## 27     5.24
## 28     7.75
## 29     5.81
## 30     5.25
## 31     6.41
## 32     4.20
## 33     5.87
## 34     6.47
## 35     5.88
## 36     5.39
## 37     5.79
## 38     6.08
## 39     5.39
## 40     5.71
## 41     5.36
## 42     4.54
## 43     6.34
## 44     5.11
## 45     5.98
## 46     5.41
## 47     5.04
## 48     6.01
## 49     5.24
## 50     6.38
## 51     5.90
## 52     7.13
## 53     5.77
## 54     6.05
## 55     7.18
## 56     6.68
## 57     5.94
## 58     5.75
## 59     6.11
## 60     5.09
## 61     4.68
## 62     5.64
## 63     5.77
## 64     5.44
## 65     6.18
## 66     6.18
## 67     5.63
## 68     5.51
## 69     6.82
## 70     5.76
## 71     5.64
## 72     5.20
## 73     5.84
## 74     5.68
## 75     5.75
## 76     5.74
## 77     5.89
## 78     4.66
## 79     4.61
## 80     6.32
## 81     4.89
## 82     6.24
## 83     5.64
## 84     4.69
## 85     5.28
## 86     5.34
## 87     6.30
## 88     5.48
## 89     6.21
## 90     5.23
```


Kuvaile koulutasolla sukupuolieroja


## Koulutason erot

### Random-intercept malli


```r
fit0<-lmer(osaamispistemaara~(1|kouluID),data=d,REML=F)
summary(fit0)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17781.6  17801.3  -8887.8  17775.6     5409 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7458 -0.6713  0.0050  0.6767  3.8117 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2761   0.5255  
##  Residual             1.5013   1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##             Estimate Std. Error       df t value Pr(>|t|)    
## (Intercept)  5.64010    0.05824 89.97369   96.85   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
getFE(fit0)
```

```
##             Est.   SE    df     t p   LL   UL
## (Intercept) 5.64 0.06 89.97 96.85 0 5.52 5.76
```

```r
getVC(fit0)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.53 0.28
## 2 Residual        <NA> <NA>  1.23 1.50
```

```r
r2mlm(fit0)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-26-1.png)<!-- -->

```
## $Decompositions
##                     total within between
## fixed, within   0.0000000      0      NA
## fixed, between  0.0000000     NA       0
## slope variation 0.0000000      0      NA
## mean variation  0.1553558     NA       1
## sigma2          0.8446442      1      NA
## 
## $R2s
##         total within between
## f1  0.0000000      0      NA
## f2  0.0000000     NA       0
## v   0.0000000      0      NA
## m   0.1553558     NA       1
## f   0.0000000     NA      NA
## fv  0.0000000      0      NA
## fvm 0.1553558     NA      NA
```

### Selittääkö koulukieli koulujen välisiä eroja?


```r
koulu_d$ruotsi_koulu<-case_when(
  koulu_d$opetuskieli_koulu=="ruotsi"~1,
  koulu_d$opetuskieli_koulu=="suomi"~0
)


d$ruotsi_kesk<-d$ruotsi-mean(koulu_d$ruotsi_koulu)

fit1<-lmer(osaamispistemaara~ruotsi_kesk+(1|kouluID),data=d,REML=F)
summary(fit1)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ ruotsi_kesk + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17780.3  17806.7  -8886.1  17772.3     5408 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7445 -0.6753  0.0030  0.6756  3.8143 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.265    0.5148  
##  Residual             1.501    1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##             Estimate Std. Error       df t value Pr(>|t|)    
## (Intercept)  5.64048    0.05717 89.83467  98.665   <2e-16 ***
## ruotsi_kesk  0.31979    0.17541 91.79863   1.823   0.0715 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr)
## ruotsi_kesk 0.004
```

```r
getFE(fit1)
```

```
##             Est.   SE    df     t     p    LL   UL
## (Intercept) 5.64 0.06 89.83 98.67 0.000  5.53 5.75
## ruotsi_kesk 0.32 0.18 91.80  1.82 0.072 -0.03 0.67
```

```r
getVC(fit1)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.51 0.27
## 2 Residual        <NA> <NA>  1.23 1.50
```

```r
r2mlm(fit1)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-27-1.png)<!-- -->

```
## $Decompositions
##                       total within    between
## fixed, within   0.000000000      0         NA
## fixed, between  0.005250894     NA 0.03398431
## slope variation 0.000000000      0         NA
## mean variation  0.149258459     NA 0.96601569
## sigma2          0.845490648      1         NA
## 
## $R2s
##           total within    between
## f1  0.000000000      0         NA
## f2  0.005250894     NA 0.03398431
## v   0.000000000      0         NA
## m   0.149258459     NA 0.96601569
## f   0.005250894     NA         NA
## fv  0.005250894      0         NA
## fvm 0.154509352     NA         NA
```

```r
r2mlm_comp(fit0,fit1)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-27-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-27-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-27-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-27-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-27-6.png)<!-- -->

```
## $`Model A R2s`
##         total within between
## f1  0.0000000      0      NA
## f2  0.0000000     NA       0
## v   0.0000000      0      NA
## m   0.1553558     NA       1
## f   0.0000000     NA      NA
## fv  0.0000000      0      NA
## fvm 0.1553558     NA      NA
## 
## $`Model B R2s`
##           total within    between
## f1  0.000000000      0         NA
## f2  0.005250894     NA 0.03398431
## v   0.000000000      0         NA
## m   0.149258459     NA 0.96601569
## f   0.005250894     NA         NA
## fv  0.005250894      0         NA
## fvm 0.154509352     NA         NA
## 
## $`R2 differences, Model B - Model A`
##             total within     between
## f1   0.0000000000      0          NA
## f2   0.0052508936     NA  0.03398431
## v    0.0000000000      0          NA
## m   -0.0060973612     NA -0.03398431
## f    0.0052508936     NA          NA
## fv   0.0052508936      0          NA
## fvm -0.0008464676     NA          NA
```

Kontrastit


```r
fit1_alt<-lmer(osaamispistemaara~opetuskieli+(1|kouluID),data=d,REML=F)
summary(fit1_alt)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ opetuskieli + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17780.3  17806.7  -8886.1  17772.3     5408 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7445 -0.6753  0.0030  0.6756  3.8143 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.265    0.5148  
##  Residual             1.501    1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                  Estimate Std. Error      df t value Pr(>|t|)    
## (Intercept)        5.9212     0.1645 92.1185  36.000   <2e-16 ***
## opetuskielisuomi  -0.3198     0.1754 91.7986  -1.823   0.0715 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr)
## opetuskilsm -0.938
```

```r
getFE(fit1_alt)
```

```
##                   Est.   SE    df     t     p    LL   UL
## (Intercept)       5.92 0.16 92.12 36.00 0.000  5.59 6.25
## opetuskielisuomi -0.32 0.18 91.80 -1.82 0.072 -0.67 0.03
```

```r
getVC(fit1_alt)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.51 0.27
## 2 Residual        <NA> <NA>  1.23 1.50
```

```r
emmeans(fit1_alt,specs="opetuskieli",pbkrtest.limit = 5412,infer=c(T,T))
```

```
##  opetuskieli emmean     SE   df lower.CL upper.CL t.ratio p.value
##  ruotsi        5.92 0.1663 94.1     5.59     6.25  35.603  <.0001
##  suomi         5.60 0.0617 91.6     5.48     5.72  90.845  <.0001
## 
## Degrees-of-freedom method: kenward-roger 
## Confidence level used: 0.95
```


### Selittääkö kuntatyyppi koulujen välisiä eroja?


```r
koulu_d$kaupunki_koulu<-case_when(
  koulu_d$kuntatyyppi_koulu=="kaupunki"~1,
  koulu_d$kuntatyyppi_koulu=="taajama"~0,
  koulu_d$kuntatyyppi_koulu=="maaseutu"~0
)

koulu_d$maaseutu_koulu<-case_when(
  koulu_d$kuntatyyppi_koulu=="kaupunki"~0,
  koulu_d$kuntatyyppi_koulu=="taajama"~0,
  koulu_d$kuntatyyppi_koulu=="maaseutu"~1
)

koulu_d$taajama_koulu<-case_when(
  koulu_d$kuntatyyppi_koulu=="kaupunki"~0,
  koulu_d$kuntatyyppi_koulu=="taajama"~1,
  koulu_d$kuntatyyppi_koulu=="maaseutu"~0
)


d$kaupunki_kesk<-d$kaupunki-mean(koulu_d$kaupunki_koulu)
d$maaseutu_kesk<-d$maaseutu-mean(koulu_d$maaseutu_koulu)
d$taajama_kesk<-d$taajama-mean(koulu_d$taajama_koulu)

fit2<-lmer(osaamispistemaara~kaupunki_kesk+maaseutu_kesk+(1|kouluID),data=d,REML=F)
summary(fit2)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ kaupunki_kesk + maaseutu_kesk + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17776.5  17809.5  -8883.3  17766.5     5407 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7570 -0.6751  0.0030  0.6754  3.8102 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2466   0.4966  
##  Residual             1.5013   1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##               Estimate Std. Error       df t value Pr(>|t|)    
## (Intercept)    5.63932    0.05535 89.66280 101.891  < 2e-16 ***
## kaupunki_kesk -0.06781    0.12936 89.37105  -0.524  0.60144    
## maaseutu_kesk -0.42453    0.14684 90.24509  -2.891  0.00481 ** 
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) kpnk_k
## kaupunk_ksk -0.001       
## maaseut_ksk  0.002  0.500
```

```r
getFE(fit2)
```

```
##                Est.   SE    df      t     p    LL    UL
## (Intercept)    5.64 0.06 89.66 101.89 0.000  5.53  5.75
## kaupunki_kesk -0.07 0.13 89.37  -0.52 0.601 -0.32  0.19
## maaseutu_kesk -0.42 0.15 90.25  -2.89 0.005 -0.72 -0.13
```

```r
getVC(fit2)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.50 0.25
## 2 Residual        <NA> <NA>  1.23 1.50
```

```r
anova(fit0,fit2)
```

```
## Data: d
## Models:
## fit0: osaamispistemaara ~ (1 | kouluID)
## fit2: osaamispistemaara ~ kaupunki_kesk + maaseutu_kesk + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)  
## fit0    3 17782 17801 -8887.8    17776                       
## fit2    5 17777 17810 -8883.3    17767 9.0093  2    0.01106 *
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit2)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-29-1.png)<!-- -->

```
## $Decompositions
##                      total within   between
## fixed, within   0.00000000      0        NA
## fixed, between  0.01590404     NA 0.1027679
## slope variation 0.00000000      0        NA
## mean variation  0.13885289     NA 0.8972321
## sigma2          0.84524307      1        NA
## 
## $R2s
##          total within   between
## f1  0.00000000      0        NA
## f2  0.01590404     NA 0.1027679
## v   0.00000000      0        NA
## m   0.13885289     NA 0.8972321
## f   0.01590404     NA        NA
## fv  0.01590404      0        NA
## fvm 0.15475693     NA        NA
```

```r
r2mlm_comp(fit0,fit2)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-29-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-29-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-29-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-29-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-29-6.png)<!-- -->

```
## $`Model A R2s`
##         total within between
## f1  0.0000000      0      NA
## f2  0.0000000     NA       0
## v   0.0000000      0      NA
## m   0.1553558     NA       1
## f   0.0000000     NA      NA
## fv  0.0000000      0      NA
## fvm 0.1553558     NA      NA
## 
## $`Model B R2s`
##          total within   between
## f1  0.00000000      0        NA
## f2  0.01590404     NA 0.1027679
## v   0.00000000      0        NA
## m   0.13885289     NA 0.8972321
## f   0.01590404     NA        NA
## fv  0.01590404      0        NA
## fvm 0.15475693     NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total within    between
## f1   0.0000000000      0         NA
## f2   0.0159040418     NA  0.1027679
## v    0.0000000000      0         NA
## m   -0.0165029342     NA -0.1027679
## f    0.0159040418     NA         NA
## fv   0.0159040418      0         NA
## fvm -0.0005988924     NA         NA
```

Parilliset vertailu kuntatyyppien välillä.


```r
fit2_alt<-lmer(osaamispistemaara~kuntatyyppi+(1|kouluID),data=d,REML=F)

summary(fit2_alt)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ kuntatyyppi + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17776.5  17809.5  -8883.3  17766.5     5407 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7570 -0.6751  0.0030  0.6754  3.8102 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2466   0.4966  
##  Residual             1.5013   1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                     Estimate Std. Error       df t value Pr(>|t|)    
## (Intercept)          5.70864    0.08503 89.04498  67.134   <2e-16 ***
## kuntatyyppimaaseutu -0.35672    0.13889 90.10025  -2.568   0.0119 *  
## kuntatyyppitaajama   0.06781    0.12936 89.37105   0.524   0.6014    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) knttyyppm
## knttyyppmst -0.612          
## knttyypptjm -0.657  0.402
```

```r
emmeans(fit2_alt,specs="kuntatyyppi",pbkrtest.limit = 5412,infer=c(T,T))
```

```
##  kuntatyyppi emmean     SE   df lower.CL upper.CL t.ratio p.value
##  kaupunki      5.71 0.0865 92.3     5.54     5.88  65.995  <.0001
##  maaseutu      5.35 0.1117 94.0     5.13     5.57  47.915  <.0001
##  taajama       5.78 0.0992 92.9     5.58     5.97  58.256  <.0001
## 
## Degrees-of-freedom method: kenward-roger 
## Confidence level used: 0.95
```

```r
pairs(emmeans(fit2_alt,specs="kuntatyyppi",pbkrtest.limit = 5412,infer=c(T,T)),adjust="none")
```

```
##  contrast            estimate    SE   df t.ratio p.value
##  kaupunki - maaseutu   0.3567 0.141 93.3   2.525  0.0133
##  kaupunki - taajama   -0.0678 0.132 92.7  -0.515  0.6076
##  maaseutu - taajama   -0.4245 0.149 93.5  -2.842  0.0055
## 
## Degrees-of-freedom method: kenward-roger
```

```r
0.3567/pooled_sd_total
```

```
## [1] 0.3060899
```

```r
-0.4245/pooled_sd_total
```

```
## [1] -0.3642701
```

```r
0.3567/1.33
```

```
## [1] 0.2681955
```

```r
-0.4245/1.33
```

```
## [1] -0.3191729
```

Kuvaaja


```r
p_kuntatyyppi<-ggplot(koulu_d, aes(x = kuntatyyppi_koulu,
                    y = osaamispistemaara_koulu,
                    fill = kuntatyyppi_koulu)) +
  geom_violin(trim = FALSE, alpha = 0.3) +
  geom_boxplot(width = 0.15, outlier.shape = NA, alpha = 0.5) +
  geom_jitter(width = 0.15, alpha = 0.7, size = 2) +
  #stat_compare_means(method = "anova") +   # p-arvo koko vertailulle
  stat_compare_means(comparisons = list(c("kaupunki","maaseutu"),
                                        c("kaupunki","taajama"),
                                        c("maaseutu","taajama")), 
                     method = "t.test") + 
  #theme_minimal()+
  xlab("Kuntatyyppi")+
  ylab("Osaamispistemäärä koulussa")+
  theme(legend.position = "none")
p_kuntatyyppi
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-31-1.png)<!-- -->

```r
ggsave("koulutaso_violin.png", p_kuntatyyppi,
       width = 20, height = 14, dpi = 600,units = "cm")
```



### Selittääkö koulun sukupuolijakauma koulujen välisiä eroja?


```r
fit3<-lmer(osaamispistemaara~sp_eff_koulu_kesk+(1|kouluID),data=d,REML=F)
summary(fit3)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ sp_eff_koulu_kesk + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17782.8  17809.2  -8887.4  17774.8     5408 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7414 -0.6729  0.0034  0.6771  3.8100 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2736   0.523   
##  Residual             1.5013   1.225   
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                   Estimate Std. Error      df t value Pr(>|t|)    
## (Intercept)         5.6397     0.0580 90.0084  97.244   <2e-16 ***
## sp_eff_koulu_kesk  -0.6553     0.7486 94.0679  -0.875    0.384    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr)
## sp_ff_kl_ks 0.008
```

```r
getFE(fit3)
```

```
##                    Est.   SE    df     t     p    LL   UL
## (Intercept)        5.64 0.06 90.01 97.24 0.000  5.52 5.75
## sp_eff_koulu_kesk -0.66 0.75 94.07 -0.88 0.384 -2.14 0.83
```

```r
getVC(fit3)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.52 0.27
## 2 Residual        <NA> <NA>  1.23 1.50
```

```r
anova(fit0,fit3)
```

```
## Data: d
## Models:
## fit0: osaamispistemaara ~ (1 | kouluID)
## fit3: osaamispistemaara ~ sp_eff_koulu_kesk + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)
## fit0    3 17782 17801 -8887.8    17776                     
## fit3    4 17783 17809 -8887.4    17775 0.7632  1     0.3823
```

```r
r2mlm(fit3)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-32-1.png)<!-- -->

```
## $Decompositions
##                      total within     between
## fixed, within   0.00000000      0          NA
## fixed, between  0.00122076     NA 0.007866983
## slope variation 0.00000000      0          NA
## mean variation  0.15395437     NA 0.992133017
## sigma2          0.84482487      1          NA
## 
## $R2s
##          total within     between
## f1  0.00000000      0          NA
## f2  0.00122076     NA 0.007866983
## v   0.00000000      0          NA
## m   0.15395437     NA 0.992133017
## f   0.00122076     NA          NA
## fv  0.00122076      0          NA
## fvm 0.15517513     NA          NA
```

```r
r2mlm_comp(fit0,fit3)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-32-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-32-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-32-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-32-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-32-6.png)<!-- -->

```
## $`Model A R2s`
##         total within between
## f1  0.0000000      0      NA
## f2  0.0000000     NA       0
## v   0.0000000      0      NA
## m   0.1553558     NA       1
## f   0.0000000     NA      NA
## fv  0.0000000      0      NA
## fvm 0.1553558     NA      NA
## 
## $`Model B R2s`
##          total within     between
## f1  0.00000000      0          NA
## f2  0.00122076     NA 0.007866983
## v   0.00000000      0          NA
## m   0.15395437     NA 0.992133017
## f   0.00122076     NA          NA
## fv  0.00122076      0          NA
## fvm 0.15517513     NA          NA
## 
## $`R2 differences, Model B - Model A`
##            total within      between
## f1   0.000000000      0           NA
## f2   0.001220760     NA  0.007866983
## v    0.000000000      0           NA
## m   -0.001401445     NA -0.007866983
## f    0.001220760     NA           NA
## fv   0.001220760      0           NA
## fvm -0.000180685     NA           NA
```

### Selittääkö koulutason keskimääräinen asenne koulujen välisiä eroja?


```r
fit4<-lmer(osaamispistemaara~asenne_koulu+(1|kouluID),data=d,REML=F)
summary(fit4)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ asenne_koulu + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17781.5  17807.9  -8886.8  17773.5     5408 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7496 -0.6709  0.0057  0.6763  3.8143 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2692   0.5188  
##  Residual             1.5013   1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##              Estimate Std. Error      df t value Pr(>|t|)  
## (Intercept)    3.3086     1.6272 93.9918   2.033   0.0448 *
## asenne_koulu   0.6848     0.4777 94.0276   1.434   0.1550  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr)
## asenne_koul -0.999
```

```r
getFE(fit4)
```

```
##              Est.   SE    df    t     p    LL   UL
## (Intercept)  3.31 1.63 93.99 2.03 0.045  0.08 6.54
## asenne_koulu 0.68 0.48 94.03 1.43 0.155 -0.26 1.63
```

```r
getVC(fit4)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.52 0.27
## 2 Residual        <NA> <NA>  1.23 1.50
```

```r
anova(fit0,fit4)
```

```
## Data: d
## Models:
## fit0: osaamispistemaara ~ (1 | kouluID)
## fit4: osaamispistemaara ~ asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)
## fit0    3 17782 17801 -8887.8    17776                     
## fit4    4 17782 17808 -8886.8    17774 2.0312  1     0.1541
```

```r
r2mlm(fit4)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-33-1.png)<!-- -->

```
## $Decompositions
##                       total within    between
## fixed, within   0.000000000      0         NA
## fixed, between  0.003166958     NA 0.02046862
## slope variation 0.000000000      0         NA
## mean variation  0.151555617     NA 0.97953138
## sigma2          0.845277425      1         NA
## 
## $R2s
##           total within    between
## f1  0.000000000      0         NA
## f2  0.003166958     NA 0.02046862
## v   0.000000000      0         NA
## m   0.151555617     NA 0.97953138
## f   0.003166958     NA         NA
## fv  0.003166958      0         NA
## fvm 0.154722575     NA         NA
```

```r
r2mlm_comp(fit0,fit4)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-33-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-33-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-33-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-33-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-33-6.png)<!-- -->

```
## $`Model A R2s`
##         total within between
## f1  0.0000000      0      NA
## f2  0.0000000     NA       0
## v   0.0000000      0      NA
## m   0.1553558     NA       1
## f   0.0000000     NA      NA
## fv  0.0000000      0      NA
## fvm 0.1553558     NA      NA
## 
## $`Model B R2s`
##           total within    between
## f1  0.000000000      0         NA
## f2  0.003166958     NA 0.02046862
## v   0.000000000      0         NA
## m   0.151555617     NA 0.97953138
## f   0.003166958     NA         NA
## fv  0.003166958      0         NA
## fvm 0.154722575     NA         NA
## 
## $`R2 differences, Model B - Model A`
##             total within     between
## f1   0.0000000000      0          NA
## f2   0.0031669579     NA  0.02046862
## v    0.0000000000      0          NA
## m   -0.0038002031     NA -0.02046862
## f    0.0031669579     NA          NA
## fv   0.0031669579      0          NA
## fvm -0.0006332452     NA          NA
```


### Kaikki koulutason muuttujat yhdessä


```r
fit5<-lmer(osaamispistemaara~ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+(1|kouluID),data=d,REML=F)
summary(fit5)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk +  
##     sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17777.2  17830.0  -8880.6  17761.2     5404 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.7518 -0.6688  0.0058  0.6713  3.8129 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2307   0.4803  
##  Residual             1.5013   1.2253  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                   Estimate Std. Error       df t value Pr(>|t|)  
## (Intercept)        2.62805    1.74525 94.46813   1.506   0.1354  
## ruotsi_kesk        0.20674    0.17205 91.48020   1.202   0.2326  
## kaupunki_kesk     -0.05602    0.12908 88.90455  -0.434   0.6653  
## maaseutu_kesk     -0.36075    0.14691 89.76189  -2.456   0.0160 *
## sp_eff_koulu_kesk -1.09305    0.79481 94.14201  -1.375   0.1723  
## asenne_koulu       0.88441    0.51234 94.45111   1.726   0.0876 .
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) rts_ks kpnk_k mst_ks sp_f__
## ruotsi_kesk  0.142                            
## kaupunk_ksk  0.102  0.216                     
## maaseut_ksk -0.035  0.218  0.511              
## sp_ff_kl_ks  0.471  0.040  0.082 -0.094       
## asenne_koul -1.000 -0.142 -0.102  0.035 -0.471
```

```r
getFE(fit5)
```

```
##                    Est.   SE    df     t     p    LL    UL
## (Intercept)        2.63 1.75 94.47  1.51 0.135 -0.84  6.09
## ruotsi_kesk        0.21 0.17 91.48  1.20 0.233 -0.13  0.55
## kaupunki_kesk     -0.06 0.13 88.90 -0.43 0.665 -0.31  0.20
## maaseutu_kesk     -0.36 0.15 89.76 -2.46 0.016 -0.65 -0.07
## sp_eff_koulu_kesk -1.09 0.79 94.14 -1.38 0.172 -2.67  0.49
## asenne_koulu       0.88 0.51 94.45  1.73 0.088 -0.13  1.90
```

```r
getVC(fit5)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.48 0.23
## 2 Residual        <NA> <NA>  1.23 1.50
```

```r
anova(fit0,fit5)
```

```
## Data: d
## Models:
## fit0: osaamispistemaara ~ (1 | kouluID)
## fit5: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)  
## fit0    3 17782 17801 -8887.8    17776                       
## fit5    8 17777 17830 -8880.6    17761 14.312  5    0.01375 *
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
anova(fit1,fit5)
```

```
## Data: d
## Models:
## fit1: osaamispistemaara ~ ruotsi_kesk + (1 | kouluID)
## fit5: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)  
## fit1    4 17780 17807 -8886.1    17772                       
## fit5    8 17777 17830 -8880.6    17761 11.051  4      0.026 *
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
anova(fit2,fit5)
```

```
## Data: d
## Models:
## fit2: osaamispistemaara ~ kaupunki_kesk + maaseutu_kesk + (1 | kouluID)
## fit5: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)
## fit2    5 17777 17810 -8883.3    17767                     
## fit5    8 17777 17830 -8880.6    17761 5.3025  3     0.1509
```

```r
anova(fit3,fit5)
```

```
## Data: d
## Models:
## fit3: osaamispistemaara ~ sp_eff_koulu_kesk + (1 | kouluID)
## fit5: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)   
## fit3    4 17783 17809 -8887.4    17775                        
## fit5    8 17777 17830 -8880.6    17761 13.549  4   0.008884 **
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
anova(fit4,fit5)
```

```
## Data: d
## Models:
## fit4: osaamispistemaara ~ asenne_koulu + (1 | kouluID)
## fit5: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)  
## fit4    4 17782 17808 -8886.8    17774                       
## fit5    8 17777 17830 -8880.6    17761 12.281  4    0.01538 *
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit5)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-34-1.png)<!-- -->

```
## $Decompositions
##                      total within   between
## fixed, within   0.00000000      0        NA
## fixed, between  0.02352599     NA 0.1531682
## slope variation 0.00000000      0        NA
## mean variation  0.13006981     NA 0.8468318
## sigma2          0.84640420      1        NA
## 
## $R2s
##          total within   between
## f1  0.00000000      0        NA
## f2  0.02352599     NA 0.1531682
## v   0.00000000      0        NA
## m   0.13006981     NA 0.8468318
## f   0.02352599     NA        NA
## fv  0.02352599      0        NA
## fvm 0.15359580     NA        NA
```

```r
r2mlm_comp(fit0,fit5)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-34-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-34-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-34-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-34-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-34-6.png)<!-- -->

```
## $`Model A R2s`
##         total within between
## f1  0.0000000      0      NA
## f2  0.0000000     NA       0
## v   0.0000000      0      NA
## m   0.1553558     NA       1
## f   0.0000000     NA      NA
## fv  0.0000000      0      NA
## fvm 0.1553558     NA      NA
## 
## $`Model B R2s`
##          total within   between
## f1  0.00000000      0        NA
## f2  0.02352599     NA 0.1531682
## v   0.00000000      0        NA
## m   0.13006981     NA 0.8468318
## f   0.02352599     NA        NA
## fv  0.02352599      0        NA
## fvm 0.15359580     NA        NA
## 
## $`R2 differences, Model B - Model A`
##            total within    between
## f1   0.000000000      0         NA
## f2   0.023525987     NA  0.1531682
## v    0.000000000      0         NA
## m   -0.025286008     NA -0.1531682
## f    0.023525987     NA         NA
## fv   0.023525987      0         NA
## fvm -0.001760021     NA         NA
```

### Kuinka suuri osa yksilöiden välisestä vaihtelusta on sukupuolten välillä?


```r
fit6<-lmer(osaamispistemaara~sp_eff_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+(1|kouluID),data=d,REML=F)
summary(fit6)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk +  
##     maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##    Data: d
## 
##      AIC      BIC   logLik deviance df.resid 
##  17369.7  17429.1  -8675.9  17351.7     5403 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.5395 -0.6872 -0.0063  0.6664  3.6467 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2329   0.4826  
##  Residual             1.3901   1.1790  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                     Estimate Std. Error         df t value Pr(>|t|)    
## (Intercept)          2.63089    1.74373   94.11885   1.509   0.1347    
## sp_eff_kesk          0.66812    0.03238 5321.93219  20.632   <2e-16 ***
## ruotsi_kesk          0.20653    0.17200   91.33285   1.201   0.2329    
## kaupunki_kesk       -0.05531    0.12911   88.96885  -0.428   0.6694    
## maaseutu_kesk       -0.36020    0.14692   89.76690  -2.452   0.0162 *  
## sp_eff_koulu_kesk   -1.09251    0.79416   93.82987  -1.376   0.1722    
## asenne_koulu         0.88363    0.51189   94.10291   1.726   0.0876 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) sp_ff_ rts_ks kpnk_k mst_ks sp_f__
## sp_eff_kesk  0.000                                   
## ruotsi_kesk  0.141  0.000                            
## kaupunk_ksk  0.101  0.000  0.216                     
## maaseut_ksk -0.035  0.000  0.218  0.511              
## sp_ff_kl_ks  0.471  0.000  0.040  0.082 -0.094       
## asenne_koul -1.000  0.000 -0.141 -0.102  0.035 -0.471
```

```r
getFE(fit6)
```

```
##                    Est.   SE      df     t     p    LL    UL
## (Intercept)        2.63 1.74   94.12  1.51 0.135 -0.83  6.09
## sp_eff_kesk        0.67 0.03 5321.93 20.63 0.000  0.60  0.73
## ruotsi_kesk        0.21 0.17   91.33  1.20 0.233 -0.14  0.55
## kaupunki_kesk     -0.06 0.13   88.97 -0.43 0.669 -0.31  0.20
## maaseutu_kesk     -0.36 0.15   89.77 -2.45 0.016 -0.65 -0.07
## sp_eff_koulu_kesk -1.09 0.79   93.83 -1.38 0.172 -2.67  0.48
## asenne_koulu       0.88 0.51   94.10  1.73 0.088 -0.13  1.90
```

```r
getVC(fit6)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.48 0.23
## 2 Residual        <NA> <NA>  1.18 1.39
```

```r
anova(fit5,fit6)
```

```
## Data: d
## Models:
## fit5: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
## fit6: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)    
## fit5    8 17777 17830 -8880.6    17761                         
## fit6    9 17370 17429 -8675.9    17352 409.52  1  < 2.2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
anova(fit6)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                   Sum Sq Mean Sq NumDF  DenDF  F value  Pr(>F)    
## sp_eff_kesk       591.76  591.76     1 5321.9 425.6882 < 2e-16 ***
## ruotsi_kesk         2.00    2.00     1   91.3   1.4419 0.23293    
## kaupunki_kesk       0.26    0.26     1   89.0   0.1835 0.66941    
## maaseutu_kesk       8.36    8.36     1   89.8   6.0112 0.01615 *  
## sp_eff_koulu_kesk   2.63    2.63     1   93.8   1.8925 0.17220    
## asenne_koulu        4.14    4.14     1   94.1   2.9798 0.08759 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit6)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-35-1.png)<!-- -->

```
## $Decompositions
##                      total     within   between
## fixed, within   0.06164630 0.07293318        NA
## fixed, between  0.02348709         NA 0.1517681
## slope variation 0.00000000 0.00000000        NA
## mean variation  0.13126929         NA 0.8482319
## sigma2          0.78359733 0.92706682        NA
## 
## $R2s
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126929         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
```

```r
r2mlm_comp(fit5,fit6)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-35-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-35-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-35-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-35-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-35-6.png)<!-- -->

```
## $`Model A R2s`
##          total within   between
## f1  0.00000000      0        NA
## f2  0.02352599     NA 0.1531682
## v   0.00000000      0        NA
## m   0.13006981     NA 0.8468318
## f   0.02352599     NA        NA
## fv  0.02352599      0        NA
## fvm 0.15359580     NA        NA
## 
## $`Model B R2s`
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126929         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total     within      between
## f1   6.164630e-02 0.07293318           NA
## f2  -3.889934e-05         NA -0.001400023
## v    0.000000e+00 0.00000000           NA
## m    1.199474e-03         NA  0.001400023
## f    6.160740e-02         NA           NA
## fv   6.160740e-02 0.07293318           NA
## fvm  6.280688e-02         NA           NA
```

Parilliset vertailut


```r
fit6_alt<-lmer(osaamispistemaara~sp_eff+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+(1|kouluID),data=d,REML=F)
emmeans(fit6_alt,specs="sp_eff",pbkrtest.limit = 5412,infer=c(T,T))
```

```
##  sp_eff emmean    SE  df lower.CL upper.CL t.ratio p.value
##    -0.5   5.29 0.106 102     5.08     5.50  49.909  <.0001
##     0.5   5.96 0.106 102     5.75     6.17  56.214  <.0001
## 
## Results are averaged over the levels of: ruotsi_kesk, kaupunki_kesk, maaseutu_kesk 
## Degrees-of-freedom method: kenward-roger 
## Confidence level used: 0.95
```

```r
pairs(emmeans(fit6_alt,specs="sp_eff",pbkrtest.limit = 5412,infer=c(T,T)))
```

```
##  contrast                 estimate     SE   df t.ratio p.value
##  (sp_eff-0.5) - sp_eff0.5   -0.668 0.0324 5323 -20.630  <.0001
## 
## Results are averaged over the levels of: ruotsi_kesk, kaupunki_kesk, maaseutu_kesk 
## Degrees-of-freedom method: kenward-roger
```

```r
-0.668/pooled_sd_total
```

```
## [1] -0.5732213
```

```r
-0.668/1.33
```

```
## [1] -0.5022556
```


### Mallinnetaan myös koulujen välinen vaihtelu sukupuolierossa


```r
fit7<-lmer(osaamispistemaara~sp_eff_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
             (sp_eff_kesk|kouluID),
           data=d,REML=F,
           control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
```

```
## boundary (singular) fit: see help('isSingular')
```

```r
summary(fit7)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk +  
##     maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (sp_eff_kesk |  
##     kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  17370.3  17442.8  -8674.1  17348.3     5401 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.5132 -0.6919 -0.0056  0.6655  3.6716 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev. Corr 
##  kouluID  (Intercept) 0.232759 0.48245       
##           sp_eff_kesk 0.004079 0.06387  -1.00
##  Residual             1.389130 1.17861       
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                    Estimate Std. Error        df t value Pr(>|t|)    
## (Intercept)         2.76035    1.71731  95.33762   1.607   0.1113    
## sp_eff_kesk         0.66521    0.03308 814.94242  20.108   <2e-16 ***
## ruotsi_kesk         0.22164    0.16911  92.19338   1.311   0.1932    
## kaupunki_kesk      -0.05138    0.12652  88.73309  -0.406   0.6856    
## maaseutu_kesk      -0.36133    0.14409  89.78324  -2.508   0.0140 *  
## sp_eff_koulu_kesk  -0.96416    0.78213  94.99253  -1.233   0.2207    
## asenne_koulu        0.84560    0.50413  95.31867   1.677   0.0968 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) sp_ff_ rts_ks kpnk_k mst_ks sp_f__
## sp_eff_kesk -0.004                                   
## ruotsi_kesk  0.143  0.012                            
## kaupunk_ksk  0.103 -0.003  0.215                     
## maaseut_ksk -0.035  0.003  0.217  0.510              
## sp_ff_kl_ks  0.471  0.011  0.039  0.083 -0.094       
## asenne_koul -1.000 -0.002 -0.143 -0.103  0.035 -0.471
## optimizer (bobyqa) convergence code: 0 (OK)
## boundary (singular) fit: see help('isSingular')
```

```r
getFE(fit7)
```

```
##                    Est.   SE     df     t     p    LL    UL
## (Intercept)        2.76 1.72  95.34  1.61 0.111 -0.65  6.17
## sp_eff_kesk        0.67 0.03 814.94 20.11 0.000  0.60  0.73
## ruotsi_kesk        0.22 0.17  92.19  1.31 0.193 -0.11  0.56
## kaupunki_kesk     -0.05 0.13  88.73 -0.41 0.686 -0.30  0.20
## maaseutu_kesk     -0.36 0.14  89.78 -2.51 0.014 -0.65 -0.08
## sp_eff_koulu_kesk -0.96 0.78  94.99 -1.23 0.221 -2.52  0.59
## asenne_koulu       0.85 0.50  95.32  1.68 0.097 -0.16  1.85
```

```r
getVC(fit7)
```

```
##        grp        var1        var2 sdcor  vcov
## 1  kouluID (Intercept)        <NA>  0.48  0.23
## 2  kouluID sp_eff_kesk        <NA>  0.06  0.00
## 3  kouluID (Intercept) sp_eff_kesk -1.00 -0.03
## 4 Residual        <NA>        <NA>  1.18  1.39
```

```r
anova(fit6,fit7)
```

```
## Data: d
## Models:
## fit6: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
## fit7: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (sp_eff_kesk | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)
## fit6    9 17370 17429 -8675.9    17352                     
## fit7   11 17370 17443 -8674.1    17348 3.4729  2     0.1761
```

```r
anova(fit7)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                   Sum Sq Mean Sq NumDF  DenDF  F value  Pr(>F)    
## sp_eff_kesk       561.70  561.70     1 814.94 404.3502 < 2e-16 ***
## ruotsi_kesk         2.39    2.39     1  92.19   1.7178 0.19323    
## kaupunki_kesk       0.23    0.23     1  88.73   0.1649 0.68565    
## maaseutu_kesk       8.74    8.74     1  89.78   6.2884 0.01395 *  
## sp_eff_koulu_kesk   2.11    2.11     1  94.99   1.5197 0.22071    
## asenne_koulu        3.91    3.91     1  95.32   2.8135 0.09675 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit7)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-37-1.png)<!-- -->

```
## $Decompositions
##                        total       within   between
## fixed, within   0.0611517445 0.0723440900        NA
## fixed, between  0.0234160339           NA 0.1513545
## slope variation 0.0005637324 0.0006669099        NA
## mean variation  0.1312938467           NA 0.8486455
## sigma2          0.7835746426 0.9269890001        NA
## 
## $R2s
##            total       within   between
## f1  0.0611517445 0.0723440900        NA
## f2  0.0234160339           NA 0.1513545
## v   0.0005637324 0.0006669099        NA
## m   0.1312938467           NA 0.8486455
## f   0.0845677784           NA        NA
## fv  0.0851315107 0.0730109999        NA
## fvm 0.2164253574           NA        NA
```

```r
r2mlm_comp(fit6,fit7)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-37-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-37-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-37-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-37-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-37-6.png)<!-- -->

```
## $`Model A R2s`
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126929         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
## 
## $`Model B R2s`
##            total       within   between
## f1  0.0611517445 0.0723440900        NA
## f2  0.0234160339           NA 0.1513545
## v   0.0005637324 0.0006669099        NA
## m   0.1312938467           NA 0.8486455
## f   0.0845677784           NA        NA
## fv  0.0851315107 0.0730109999        NA
## fvm 0.2164253574           NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total        within       between
## f1  -4.945575e-04 -5.890858e-04            NA
## f2  -7.105359e-05            NA -0.0004136616
## v    5.637324e-04  6.669099e-04            NA
## m    2.456125e-05            NA  0.0004136616
## f   -5.656111e-04            NA            NA
## fv  -1.878743e-06  7.782418e-05            NA
## fvm  2.268251e-05            NA            NA
```

### Poistetaan koulun osaamistason ja koulun osaamistason sukupuolieron välinen korrelaatio mallista


```r
fit8<-lmer(osaamispistemaara~sp_eff_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
             (sp_eff_kesk||kouluID),
           data=d,REML=F,
           control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
```

```
## boundary (singular) fit: see help('isSingular')
```

```r
summary(fit8)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk +  
##     maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (sp_eff_kesk ||  
##     kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  17371.7  17437.7  -8675.9  17351.7     5402 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.5395 -0.6872 -0.0063  0.6664  3.6467 
## 
## Random effects:
##  Groups    Name        Variance Std.Dev.
##  kouluID   (Intercept) 0.2329   0.4826  
##  kouluID.1 sp_eff_kesk 0.0000   0.0000  
##  Residual              1.3901   1.1790  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                     Estimate Std. Error         df t value Pr(>|t|)    
## (Intercept)          2.63089    1.74373   94.11888   1.509   0.1347    
## sp_eff_kesk          0.66812    0.03238 5321.93219  20.632   <2e-16 ***
## ruotsi_kesk          0.20653    0.17200   91.33286   1.201   0.2329    
## kaupunki_kesk       -0.05531    0.12911   88.96886  -0.428   0.6694    
## maaseutu_kesk       -0.36020    0.14692   89.76690  -2.452   0.0162 *  
## sp_eff_koulu_kesk   -1.09251    0.79416   93.82988  -1.376   0.1722    
## asenne_koulu         0.88363    0.51189   94.10294   1.726   0.0876 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) sp_ff_ rts_ks kpnk_k mst_ks sp_f__
## sp_eff_kesk  0.000                                   
## ruotsi_kesk  0.141  0.000                            
## kaupunk_ksk  0.101  0.000  0.216                     
## maaseut_ksk -0.035  0.000  0.218  0.511              
## sp_ff_kl_ks  0.471  0.000  0.040  0.082 -0.094       
## asenne_koul -1.000  0.000 -0.141 -0.102  0.035 -0.471
## optimizer (bobyqa) convergence code: 0 (OK)
## boundary (singular) fit: see help('isSingular')
```

```r
getFE(fit8)
```

```
##                    Est.   SE      df     t     p    LL    UL
## (Intercept)        2.63 1.74   94.12  1.51 0.135 -0.83  6.09
## sp_eff_kesk        0.67 0.03 5321.93 20.63 0.000  0.60  0.73
## ruotsi_kesk        0.21 0.17   91.33  1.20 0.233 -0.14  0.55
## kaupunki_kesk     -0.06 0.13   88.97 -0.43 0.669 -0.31  0.20
## maaseutu_kesk     -0.36 0.15   89.77 -2.45 0.016 -0.65 -0.07
## sp_eff_koulu_kesk -1.09 0.79   93.83 -1.38 0.172 -2.67  0.48
## asenne_koulu       0.88 0.51   94.10  1.73 0.088 -0.13  1.90
```

```r
getVC(fit8)
```

```
##         grp        var1 var2 sdcor vcov
## 1   kouluID (Intercept) <NA>  0.48 0.23
## 2 kouluID.1 sp_eff_kesk <NA>  0.00 0.00
## 3  Residual        <NA> <NA>  1.18 1.39
```

```r
anova(fit8,fit7)
```

```
## Data: d
## Models:
## fit8: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (sp_eff_kesk || kouluID)
## fit7: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (sp_eff_kesk | kouluID)
##      npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)  
## fit8   10 17372 17438 -8675.9    17352                       
## fit7   11 17370 17443 -8674.1    17348 3.4729  1    0.06238 .
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
anova(fit8)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                   Sum Sq Mean Sq NumDF  DenDF  F value  Pr(>F)    
## sp_eff_kesk       591.76  591.76     1 5321.9 425.6882 < 2e-16 ***
## ruotsi_kesk         2.00    2.00     1   91.3   1.4419 0.23293    
## kaupunki_kesk       0.26    0.26     1   89.0   0.1835 0.66941    
## maaseutu_kesk       8.36    8.36     1   89.8   6.0112 0.01615 *  
## sp_eff_koulu_kesk   2.63    2.63     1   93.8   1.8925 0.17220    
## asenne_koulu        4.14    4.14     1   94.1   2.9798 0.08759 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit8)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-38-1.png)<!-- -->

```
## $Decompositions
##                      total     within   between
## fixed, within   0.06164630 0.07293318        NA
## fixed, between  0.02348709         NA 0.1517681
## slope variation 0.00000000 0.00000000        NA
## mean variation  0.13126928         NA 0.8482319
## sigma2          0.78359733 0.92706682        NA
## 
## $R2s
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126928         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
```

```r
r2mlm_comp(fit6,fit8)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-38-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-6.png)<!-- -->

```
## $`Model A R2s`
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126929         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
## 
## $`Model B R2s`
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126928         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total        within       between
## f1   6.216600e-11 -8.668607e-12            NA
## f2   2.703640e-11            NA  1.109138e-09
## v    0.000000e+00  0.000000e+00            NA
## m   -9.798700e-10            NA -1.109138e-09
## f    8.920249e-11            NA            NA
## fv   8.920249e-11 -8.668607e-12            NA
## fvm -8.906680e-10            NA            NA
```

```r
r2mlm_comp(fit8,fit7)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-38-7.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-8.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-9.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-10.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-38-11.png)<!-- -->

```
## $`Model A R2s`
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126928         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
## 
## $`Model B R2s`
##            total       within   between
## f1  0.0611517445 0.0723440900        NA
## f2  0.0234160339           NA 0.1513545
## v   0.0005637324 0.0006669099        NA
## m   0.1312938467           NA 0.8486455
## f   0.0845677784           NA        NA
## fv  0.0851315107 0.0730109999        NA
## fvm 0.2164253574           NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total        within       between
## f1  -4.945576e-04 -5.890857e-04            NA
## f2  -7.105362e-05            NA -0.0004136627
## v    5.637324e-04  6.669099e-04            NA
## m    2.456223e-05            NA  0.0004136627
## f   -5.656112e-04            NA            NA
## fv  -1.878832e-06  7.782419e-05            NA
## fvm  2.268340e-05            NA            NA
```

Kuvaaja


```r
d_sukupuoliero_plot<-d %>%
  group_by(kouluID,sukupuoli) %>%
  summarise(mean_osaamispistemaara=mean(osaamispistemaara),
            sd_osaamispistemaara=sd(osaamispistemaara),
            n=n()) %>%
  mutate(SEM_osaamispistemaara=sd_osaamispistemaara/sqrt(n)) %>%
  mutate(LL=mean_osaamispistemaara+qnorm(.025)*SEM_osaamispistemaara,
         UL=mean_osaamispistemaara+qnorm(.025)*SEM_osaamispistemaara)
```

```
## `summarise()` has grouped output by 'kouluID'. You can override using the
## `.groups` argument.
```

```r
# lisää keskiarvoerot

d_sukupuoliero_plot<-left_join(x=d_sukupuoliero_plot,y=d_osaamispistemaara_koulu,by="kouluID")

# kuvaaja

p_koulu_sperot<-
  ggplot(d_sukupuoliero_plot,
       aes(x = reorder(kouluID, diff),
           y = mean_osaamispistemaara,
           group = kouluID,
           color=sukupuoli)) +
  geom_line(color = "grey50") +   # viiva aina harmaa
  geom_point(aes(color = sukupuoli), size = 2) +  # pisteet värin mukaan
  scale_color_manual(values = c("tyttö" = "#B8860B",   # tumma keltainen
                                "poika" = "#301934"), # tumma violetti
                     labels=c("Pojat","Tytöt")) + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))+
  ylab("Lukemisosaamisen keskiarvo")+
  xlab("Koulu (järjestetty sukupuolieron suuruuden mukaan)")

p_koulu_sperot
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-39-1.png)<!-- -->

```r
ggsave("p_koulu_sperot.png", p_koulu_sperot,
       width = 20, height = 14, dpi = 600,units = "cm")
```


### Selittääkö asenne osaamiseroja tyttöjen ja poikien välillä?


```r
fit9_alt<-lmer(osaamispistemaara~asenne_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
             (1|kouluID),
           data=d,REML=F,
           control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
summary(fit9_alt)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ asenne_kesk + ruotsi_kesk + kaupunki_kesk +  
##     maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  15759.5  15818.9  -7870.8  15741.5     5403 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.3816 -0.6923  0.0033  0.6650  3.9506 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.240    0.4899  
##  Residual             1.027    1.0135  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                     Estimate Std. Error         df t value Pr(>|t|)    
## (Intercept)          2.64028    1.73887   92.99626   1.518   0.1323    
## asenne_kesk          0.80480    0.01624 5321.85702  49.562   <2e-16 ***
## ruotsi_kesk          0.20585    0.17186   90.89127   1.198   0.2341    
## kaupunki_kesk       -0.05293    0.12922   89.19619  -0.410   0.6831    
## maaseutu_kesk       -0.35839    0.14696   89.79589  -2.439   0.0167 *  
## sp_eff_koulu_kesk   -1.09081    0.79210   92.81468  -1.377   0.1718    
## asenne_koulu         0.88109    0.51048   92.98406   1.726   0.0877 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) asnn_ks rts_ks kpnk_k mst_ks sp_f__
## asenne_kesk  0.000                                    
## ruotsi_kesk  0.140  0.000                             
## kaupunk_ksk  0.100  0.000   0.218                     
## maaseut_ksk -0.035  0.000   0.220  0.512              
## sp_ff_kl_ks  0.472  0.000   0.040  0.081 -0.093       
## asenne_koul -1.000  0.000  -0.140 -0.100  0.035 -0.472
```

```r
getFE(fit9_alt)
```

```
##                    Est.   SE      df     t     p    LL    UL
## (Intercept)        2.64 1.74   93.00  1.52 0.132 -0.81  6.09
## asenne_kesk        0.80 0.02 5321.86 49.56 0.000  0.77  0.84
## ruotsi_kesk        0.21 0.17   90.89  1.20 0.234 -0.14  0.55
## kaupunki_kesk     -0.05 0.13   89.20 -0.41 0.683 -0.31  0.20
## maaseutu_kesk     -0.36 0.15   89.80 -2.44 0.017 -0.65 -0.07
## sp_eff_koulu_kesk -1.09 0.79   92.81 -1.38 0.172 -2.66  0.48
## asenne_koulu       0.88 0.51   92.98  1.73 0.088 -0.13  1.89
```

```r
getVC(fit9_alt)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.49 0.24
## 2 Residual        <NA> <NA>  1.01 1.03
```

```r
anova(fit5,fit9_alt)
```

```
## Data: d
## Models:
## fit5: osaamispistemaara ~ ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
## fit9_alt: osaamispistemaara ~ asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##          npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)    
## fit5        8 17777 17830 -8880.6    17761                         
## fit9_alt    9 15760 15819 -7870.8    15742 2019.7  1  < 2.2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
anova(fit9_alt)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                    Sum Sq Mean Sq NumDF  DenDF   F value  Pr(>F)    
## asenne_kesk       2523.22 2523.22     1 5321.9 2456.4332 < 2e-16 ***
## ruotsi_kesk          1.47    1.47     1   90.9    1.4348 0.23410    
## kaupunki_kesk        0.17    0.17     1   89.2    0.1678 0.68306    
## maaseutu_kesk        6.11    6.11     1   89.8    5.9473 0.01671 *  
## sp_eff_koulu_kesk    1.95    1.95     1   92.8    1.8964 0.17179    
## asenne_koulu         3.06    3.06     1   93.0    2.9791 0.08767 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit9_alt)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-40-1.png)<!-- -->

```
## $Decompositions
##                      total   within   between
## fixed, within   0.26271404 0.312228        NA
## fixed, between  0.02335935       NA 0.1473007
## slope variation 0.00000000 0.000000        NA
## mean variation  0.13522344       NA 0.8526993
## sigma2          0.57870317 0.687772        NA
## 
## $R2s
##          total   within   between
## f1  0.26271404 0.312228        NA
## f2  0.02335935       NA 0.1473007
## v   0.00000000 0.000000        NA
## m   0.13522344       NA 0.8526993
## f   0.28607339       NA        NA
## fv  0.28607339 0.312228        NA
## fvm 0.42129683       NA        NA
```

```r
r2mlm_comp(fit5,fit9_alt)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-40-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-40-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-40-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-40-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-40-6.png)<!-- -->

```
## $`Model A R2s`
##          total within   between
## f1  0.00000000      0        NA
## f2  0.02352599     NA 0.1531682
## v   0.00000000      0        NA
## m   0.13006981     NA 0.8468318
## f   0.02352599     NA        NA
## fv  0.02352599      0        NA
## fvm 0.15359580     NA        NA
## 
## $`Model B R2s`
##          total   within   between
## f1  0.26271404 0.312228        NA
## f2  0.02335935       NA 0.1473007
## v   0.00000000 0.000000        NA
## m   0.13522344       NA 0.8526993
## f   0.28607339       NA        NA
## fv  0.28607339 0.312228        NA
## fvm 0.42129683       NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total   within      between
## f1   0.2627140375 0.312228           NA
## f2  -0.0001666382       NA -0.005867516
## v    0.0000000000 0.000000           NA
## m    0.0051536327       NA  0.005867516
## f    0.2625473992       NA           NA
## fv   0.2625473992 0.312228           NA
## fvm  0.2677010320       NA           NA
```

Samaan malliin sukupuolen kanssa.


```r
fit9<-lmer(osaamispistemaara~sp_eff_kesk+asenne_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
             (1|kouluID),
           data=d,REML=F,
           control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
summary(fit9)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + ruotsi_kesk +  
##     kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu +  
##     (1 | kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  15760.8  15826.7  -7870.4  15740.8     5402 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.3627 -0.6957  0.0035  0.6657  3.9642 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.240    0.4899  
##  Residual             1.027    1.0134  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                     Estimate Std. Error         df t value Pr(>|t|)    
## (Intercept)          2.64028    1.73887   92.99586   1.518   0.1323    
## sp_eff_kesk          0.02735    0.03151 5321.85700   0.868   0.3854    
## asenne_kesk          0.79732    0.01838 5321.85700  43.375   <2e-16 ***
## ruotsi_kesk          0.20585    0.17186   90.89110   1.198   0.2341    
## kaupunki_kesk       -0.05293    0.12922   89.19629  -0.410   0.6831    
## maaseutu_kesk       -0.35839    0.14696   89.79590  -2.439   0.0167 *  
## sp_eff_koulu_kesk   -1.09081    0.79210   92.81428  -1.377   0.1718    
## asenne_koulu         0.88109    0.51047   92.98367   1.726   0.0877 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) sp_ff_ asnn_ks rts_ks kpnk_k mst_ks sp_f__
## sp_eff_kesk  0.000                                           
## asenne_kesk  0.000 -0.469                                    
## ruotsi_kesk  0.140  0.000  0.000                             
## kaupunk_ksk  0.100  0.000  0.000   0.218                     
## maaseut_ksk -0.035  0.000  0.000   0.220  0.512              
## sp_ff_kl_ks  0.472  0.000  0.000   0.040  0.081 -0.093       
## asenne_koul -1.000  0.000  0.000  -0.140 -0.100  0.035 -0.472
```

```r
getFE(fit9)
```

```
##                    Est.   SE      df     t     p    LL    UL
## (Intercept)        2.64 1.74   93.00  1.52 0.132 -0.81  6.09
## sp_eff_kesk        0.03 0.03 5321.86  0.87 0.385 -0.03  0.09
## asenne_kesk        0.80 0.02 5321.86 43.37 0.000  0.76  0.83
## ruotsi_kesk        0.21 0.17   90.89  1.20 0.234 -0.14  0.55
## kaupunki_kesk     -0.05 0.13   89.20 -0.41 0.683 -0.31  0.20
## maaseutu_kesk     -0.36 0.15   89.80 -2.44 0.017 -0.65 -0.07
## sp_eff_koulu_kesk -1.09 0.79   92.81 -1.38 0.172 -2.66  0.48
## asenne_koulu       0.88 0.51   92.98  1.73 0.088 -0.13  1.89
```

```r
getVC(fit9)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.49 0.24
## 2 Residual        <NA> <NA>  1.01 1.03
```

```r
anova(fit6,fit9)
```

```
## Data: d
## Models:
## fit6: osaamispistemaara ~ sp_eff_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
## fit9: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##      npar   AIC   BIC  logLik deviance Chisq Df Pr(>Chisq)    
## fit6    9 17370 17429 -8675.9    17352                        
## fit9   10 15761 15827 -7870.4    15741  1611  1  < 2.2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
anova(fit9)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                    Sum Sq Mean Sq NumDF  DenDF   F value  Pr(>F)    
## sp_eff_kesk          0.77    0.77     1 5321.9    0.7535 0.38542    
## asenne_kesk       1932.24 1932.24     1 5321.9 1881.3597 < 2e-16 ***
## ruotsi_kesk          1.47    1.47     1   90.9    1.4348 0.23410    
## kaupunki_kesk        0.17    0.17     1   89.2    0.1678 0.68307    
## maaseutu_kesk        6.11    6.11     1   89.8    5.9473 0.01671 *  
## sp_eff_koulu_kesk    1.95    1.95     1   92.8    1.8964 0.17179    
## asenne_koulu         3.06    3.06     1   93.0    2.9791 0.08767 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit9)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-41-1.png)<!-- -->

```
## $Decompositions
##                     total    within   between
## fixed, within   0.2627945 0.3123243        NA
## fixed, between  0.0233593        NA 0.1472989
## slope variation 0.0000000 0.0000000        NA
## mean variation  0.1352250        NA 0.8527011
## sigma2          0.5786211 0.6876757        NA
## 
## $R2s
##         total    within   between
## f1  0.2627945 0.3123243        NA
## f2  0.0233593        NA 0.1472989
## v   0.0000000 0.0000000        NA
## m   0.1352250        NA 0.8527011
## f   0.2861538        NA        NA
## fv  0.2861538 0.3123243        NA
## fvm 0.4213789        NA        NA
```

```r
r2mlm_comp(fit6,fit9)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-41-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-41-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-41-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-41-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-41-6.png)<!-- -->

```
## $`Model A R2s`
##          total     within   between
## f1  0.06164630 0.07293318        NA
## f2  0.02348709         NA 0.1517681
## v   0.00000000 0.00000000        NA
## m   0.13126929         NA 0.8482319
## f   0.08513339         NA        NA
## fv  0.08513339 0.07293318        NA
## fvm 0.21640267         NA        NA
## 
## $`Model B R2s`
##         total    within   between
## f1  0.2627945 0.3123243        NA
## f2  0.0233593        NA 0.1472989
## v   0.0000000 0.0000000        NA
## m   0.1352250        NA 0.8527011
## f   0.2861538        NA        NA
## fv  0.2861538 0.3123243        NA
## fvm 0.4213789        NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total    within      between
## f1   0.2011482458 0.2393911           NA
## f2  -0.0001277904        NA -0.004469255
## v    0.0000000000 0.0000000           NA
## m    0.0039557574        NA  0.004469255
## f    0.2010204554        NA           NA
## fv   0.2010204554 0.2393911           NA
## fvm  0.2049762128        NA           NA
```

### Vaihteleeko asenteiden yhteys osaamiseen koulujen välillä?



```r
fit10_alt<-lmer(osaamispistemaara~asenne_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
             (asenne_kesk|kouluID),
           data=d,REML=F,
           control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
```

```
## boundary (singular) fit: see help('isSingular')
```

```r
summary(fit10_alt)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ asenne_kesk + ruotsi_kesk + kaupunki_kesk +  
##     maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (asenne_kesk |  
##     kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  15763.5  15836.1  -7870.8  15741.5     5401 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.3817 -0.6924  0.0033  0.6650  3.9506 
## 
## Random effects:
##  Groups   Name        Variance  Std.Dev.  Corr 
##  kouluID  (Intercept) 2.400e-01 4.899e-01      
##           asenne_kesk 6.514e-09 8.071e-05 -1.00
##  Residual             1.027e+00 1.014e+00      
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                     Estimate Std. Error         df t value Pr(>|t|)    
## (Intercept)          2.63983    1.73888   92.99364   1.518   0.1324    
## asenne_kesk          0.80480    0.01624 5321.69270  49.562   <2e-16 ***
## ruotsi_kesk          0.20589    0.17186   90.89017   1.198   0.2340    
## kaupunki_kesk       -0.05297    0.12922   89.19524  -0.410   0.6828    
## maaseutu_kesk       -0.35841    0.14696   89.79493  -2.439   0.0167 *  
## sp_eff_koulu_kesk   -1.09067    0.79210   92.81329  -1.377   0.1718    
## asenne_koulu         0.88122    0.51048   92.98145   1.726   0.0876 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) asnn_ks rts_ks kpnk_k mst_ks sp_f__
## asenne_kesk  0.000                                    
## ruotsi_kesk  0.140  0.000                             
## kaupunk_ksk  0.100  0.000   0.218                     
## maaseut_ksk -0.035  0.000   0.220  0.512              
## sp_ff_kl_ks  0.472  0.000   0.040  0.081 -0.093       
## asenne_koul -1.000  0.000  -0.140 -0.100  0.035 -0.472
## optimizer (bobyqa) convergence code: 0 (OK)
## boundary (singular) fit: see help('isSingular')
```

```r
getFE(fit10_alt)
```

```
##                    Est.   SE      df     t     p    LL    UL
## (Intercept)        2.64 1.74   92.99  1.52 0.132 -0.81  6.09
## asenne_kesk        0.80 0.02 5321.69 49.56 0.000  0.77  0.84
## ruotsi_kesk        0.21 0.17   90.89  1.20 0.234 -0.14  0.55
## kaupunki_kesk     -0.05 0.13   89.20 -0.41 0.683 -0.31  0.20
## maaseutu_kesk     -0.36 0.15   89.79 -2.44 0.017 -0.65 -0.07
## sp_eff_koulu_kesk -1.09 0.79   92.81 -1.38 0.172 -2.66  0.48
## asenne_koulu       0.88 0.51   92.98  1.73 0.088 -0.13  1.89
```

```r
getVC(fit10_alt)
```

```
##        grp        var1        var2 sdcor vcov
## 1  kouluID (Intercept)        <NA>  0.49 0.24
## 2  kouluID asenne_kesk        <NA>  0.00 0.00
## 3  kouluID (Intercept) asenne_kesk -1.00 0.00
## 4 Residual        <NA>        <NA>  1.01 1.03
```

```r
anova(fit9_alt,fit10_alt)
```

```
## Data: d
## Models:
## fit9_alt: osaamispistemaara ~ asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
## fit10_alt: osaamispistemaara ~ asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (asenne_kesk | kouluID)
##           npar   AIC   BIC  logLik deviance Chisq Df Pr(>Chisq)
## fit9_alt     9 15760 15819 -7870.8    15742                    
## fit10_alt   11 15764 15836 -7870.8    15742     0  2          1
```

```r
anova(fit10_alt)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                    Sum Sq Mean Sq NumDF  DenDF   F value  Pr(>F)    
## asenne_kesk       2523.19 2523.19     1 5321.7 2456.4024 < 2e-16 ***
## ruotsi_kesk          1.47    1.47     1   90.9    1.4352 0.23403    
## kaupunki_kesk        0.17    0.17     1   89.2    0.1681 0.68283    
## maaseutu_kesk        6.11    6.11     1   89.8    5.9483 0.01670 *  
## sp_eff_koulu_kesk    1.95    1.95     1   92.8    1.8960 0.17184    
## asenne_koulu         3.06    3.06     1   93.0    2.9800 0.08762 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit10_alt)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-42-1.png)<!-- -->

```
## $Decompositions
##                        total       within  between
## fixed, within   2.627109e-01 3.122254e-01       NA
## fixed, between  2.336209e-02           NA 0.147315
## slope variation 2.642253e-09 3.140252e-09       NA
## mean variation  1.352238e-01           NA 0.852685
## sigma2          5.787032e-01 6.877746e-01       NA
## 
## $R2s
##            total       within  between
## f1  2.627109e-01 3.122254e-01       NA
## f2  2.336209e-02           NA 0.147315
## v   2.642253e-09 3.140252e-09       NA
## m   1.352238e-01           NA 0.852685
## f   2.860729e-01           NA       NA
## fv  2.860729e-01 3.122254e-01       NA
## fvm 4.212968e-01           NA       NA
```

```r
r2mlm_comp(fit9_alt,fit10_alt)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-42-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-42-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-42-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-42-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-42-6.png)<!-- -->

```
## $`Model A R2s`
##          total   within   between
## f1  0.26271404 0.312228        NA
## f2  0.02335935       NA 0.1473007
## v   0.00000000 0.000000        NA
## m   0.13522344       NA 0.8526993
## f   0.28607339       NA        NA
## fv  0.28607339 0.312228        NA
## fvm 0.42129683       NA        NA
## 
## $`Model B R2s`
##            total       within  between
## f1  2.627109e-01 3.122254e-01       NA
## f2  2.336209e-02           NA 0.147315
## v   2.642253e-09 3.140252e-09       NA
## m   1.352238e-01           NA 0.852685
## f   2.860729e-01           NA       NA
## fv  2.860729e-01 3.122254e-01       NA
## fvm 4.212968e-01           NA       NA
## 
## $`R2 differences, Model B - Model A`
##             total        within       between
## f1  -3.182426e-06 -2.629824e-06            NA
## f2   2.738614e-06            NA  1.438437e-05
## v    2.642253e-09  3.140252e-09            NA
## m    3.669842e-07            NA -1.438437e-05
## f   -4.438120e-07            NA            NA
## fv  -4.411697e-07 -2.626684e-06            NA
## fvm -7.418549e-08            NA            NA
```


```r
fit10<-lmer(osaamispistemaara~sp_eff_kesk+asenne_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
             (asenne_kesk|kouluID),
           data=d,REML=F,
           control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
```

```
## boundary (singular) fit: see help('isSingular')
```

```r
summary(fit10)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + ruotsi_kesk +  
##     kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu +  
##     (asenne_kesk | kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  15764.8  15843.9  -7870.4  15740.8     5400 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.3626 -0.6957  0.0034  0.6657  3.9642 
## 
## Random effects:
##  Groups   Name        Variance  Std.Dev. Corr
##  kouluID  (Intercept) 2.400e-01 0.489919     
##           asenne_kesk 1.876e-08 0.000137 1.00
##  Residual             1.027e+00 1.013431     
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                     Estimate Std. Error         df t value Pr(>|t|)    
## (Intercept)          2.64101    1.73887   92.99417   1.519   0.1322    
## sp_eff_kesk          0.02736    0.03151 5321.85543   0.868   0.3854    
## asenne_kesk          0.79733    0.01838 5321.46274  43.375   <2e-16 ***
## ruotsi_kesk          0.20580    0.17186   90.88892   1.198   0.2342    
## kaupunki_kesk       -0.05286    0.12922   89.19390  -0.409   0.6835    
## maaseutu_kesk       -0.35833    0.14696   89.79353  -2.438   0.0167 *  
## sp_eff_koulu_kesk   -1.09103    0.79210   92.81220  -1.377   0.1717    
## asenne_koulu         0.88087    0.51047   92.98198   1.726   0.0877 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) sp_ff_ asnn_ks rts_ks kpnk_k mst_ks sp_f__
## sp_eff_kesk  0.000                                           
## asenne_kesk  0.000 -0.469                                    
## ruotsi_kesk  0.140  0.000  0.000                             
## kaupunk_ksk  0.100  0.000  0.000   0.218                     
## maaseut_ksk -0.035  0.000  0.000   0.220  0.512              
## sp_ff_kl_ks  0.472  0.000  0.000   0.040  0.081 -0.093       
## asenne_koul -1.000  0.000  0.000  -0.140 -0.100  0.035 -0.472
## optimizer (bobyqa) convergence code: 0 (OK)
## boundary (singular) fit: see help('isSingular')
```

```r
getFE(fit10)
```

```
##                    Est.   SE      df     t     p    LL    UL
## (Intercept)        2.64 1.74   92.99  1.52 0.132 -0.81  6.09
## sp_eff_kesk        0.03 0.03 5321.86  0.87 0.385 -0.03  0.09
## asenne_kesk        0.80 0.02 5321.46 43.38 0.000  0.76  0.83
## ruotsi_kesk        0.21 0.17   90.89  1.20 0.234 -0.14  0.55
## kaupunki_kesk     -0.05 0.13   89.19 -0.41 0.683 -0.31  0.20
## maaseutu_kesk     -0.36 0.15   89.79 -2.44 0.017 -0.65 -0.07
## sp_eff_koulu_kesk -1.09 0.79   92.81 -1.38 0.172 -2.66  0.48
## asenne_koulu       0.88 0.51   92.98  1.73 0.088 -0.13  1.89
```

```r
getVC(fit10)
```

```
##        grp        var1        var2 sdcor vcov
## 1  kouluID (Intercept)        <NA>  0.49 0.24
## 2  kouluID asenne_kesk        <NA>  0.00 0.00
## 3  kouluID (Intercept) asenne_kesk  1.00 0.00
## 4 Residual        <NA>        <NA>  1.01 1.03
```

```r
anova(fit9,fit10)
```

```
## Data: d
## Models:
## fit9: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
## fit10: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (asenne_kesk | kouluID)
##       npar   AIC   BIC  logLik deviance Chisq Df Pr(>Chisq)
## fit9    10 15761 15827 -7870.4    15741                    
## fit10   12 15765 15844 -7870.4    15741 1e-04  2          1
```

```r
anova(fit10)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                    Sum Sq Mean Sq NumDF  DenDF   F value  Pr(>F)    
## sp_eff_kesk          0.77    0.77     1 5321.9    0.7537 0.38535    
## asenne_kesk       1932.27 1932.27     1 5321.5 1881.3931 < 2e-16 ***
## ruotsi_kesk          1.47    1.47     1   90.9    1.4340 0.23422    
## kaupunki_kesk        0.17    0.17     1   89.2    0.1673 0.68347    
## maaseutu_kesk        6.11    6.11     1   89.8    5.9456 0.01672 *  
## sp_eff_koulu_kesk    1.95    1.95     1   92.8    1.8972 0.17170    
## asenne_koulu         3.06    3.06     1   93.0    2.9777 0.08774 .  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit10)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-43-1.png)<!-- -->

```
## $Decompositions
##                        total       within   between
## fixed, within   2.628000e-01 3.123288e-01        NA
## fixed, between  2.335466e-02           NA 0.1472747
## slope variation 7.607448e-09 9.041189e-09        NA
## mean variation  1.352242e-01           NA 0.8527253
## sigma2          5.786211e-01 6.876712e-01        NA
## 
## $R2s
##            total       within   between
## f1  2.628000e-01 3.123288e-01        NA
## f2  2.335466e-02           NA 0.1472747
## v   7.607448e-09 9.041189e-09        NA
## m   1.352242e-01           NA 0.8527253
## f   2.861547e-01           NA        NA
## fv  2.861547e-01 3.123288e-01        NA
## fvm 4.213789e-01           NA        NA
```

```r
r2mlm_comp(fit9,fit10)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-43-2.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-43-3.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-43-4.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-43-5.png)<!-- -->![](ennakkotehtava_files/figure-html/unnamed-chunk-43-6.png)<!-- -->

```
## $`Model A R2s`
##         total    within   between
## f1  0.2627945 0.3123243        NA
## f2  0.0233593        NA 0.1472989
## v   0.0000000 0.0000000        NA
## m   0.1352250        NA 0.8527011
## f   0.2861538        NA        NA
## fv  0.2861538 0.3123243        NA
## fvm 0.4213789        NA        NA
## 
## $`Model B R2s`
##            total       within   between
## f1  2.628000e-01 3.123288e-01        NA
## f2  2.335466e-02           NA 0.1472747
## v   7.607448e-09 9.041189e-09        NA
## m   1.352242e-01           NA 0.8527253
## f   2.861547e-01           NA        NA
## fv  2.861547e-01 3.123288e-01        NA
## fvm 4.213789e-01           NA        NA
## 
## $`R2 differences, Model B - Model A`
##             total       within       between
## f1   5.473510e-06 4.474368e-06            NA
## f2  -4.637226e-06           NA -2.416068e-05
## v    7.607448e-09 9.041189e-09            NA
## m   -8.336351e-07           NA  2.416068e-05
## f    8.362845e-07           NA            NA
## fv   8.438920e-07 4.483409e-06            NA
## fvm  1.025684e-08           NA            NA
```

### Onko asenteiden yhteys osaamiseen erilainen eri sukupuolilla?


```r
fit11<-lmer(osaamispistemaara~sp_eff_kesk+asenne_kesk+sp_eff_kesk:asenne_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
             (1|kouluID),
           data=d,REML=F,
           control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
summary(fit11)
```

```
## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
##   method [lmerModLmerTest]
## Formula: 
## osaamispistemaara ~ sp_eff_kesk + asenne_kesk + sp_eff_kesk:asenne_kesk +  
##     ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk +  
##     asenne_koulu + (1 | kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  15761.3  15833.9  -7869.7  15739.3     5401 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.3911 -0.6929  0.0028  0.6624  3.9589 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.2396   0.4895  
##  Residual             1.0268   1.0133  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                           Estimate Std. Error         df t value Pr(>|t|)    
## (Intercept)                2.64546    1.73759   92.99204   1.522   0.1313    
## sp_eff_kesk                0.02789    0.03151 5321.85084   0.885   0.3761    
## asenne_kesk                0.79632    0.01840 5321.87169  43.281   <2e-16 ***
## ruotsi_kesk                0.20620    0.17173   90.88434   1.201   0.2330    
## kaupunki_kesk             -0.05330    0.12912   89.18779  -0.413   0.6807    
## maaseutu_kesk             -0.35804    0.14685   89.78795  -2.438   0.0167 *  
## sp_eff_koulu_kesk         -1.08934    0.79151   92.80962  -1.376   0.1720    
## asenne_koulu               0.88213    0.51010   92.97920   1.729   0.0871 .  
## sp_eff_kesk:asenne_kesk   -0.04455    0.03677 5332.88886  -1.212   0.2257    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Correlation of Fixed Effects:
##             (Intr) sp_ff_ asnn_ks rts_ks kpnk_k mst_ks sp_f__ asnn_kl
## sp_eff_kesk  0.000                                                   
## asenne_kesk  0.000 -0.469                                            
## ruotsi_kesk  0.140  0.000  0.000                                     
## kaupunk_ksk  0.100  0.000  0.000   0.218                             
## maaseut_ksk -0.035  0.000  0.000   0.220  0.512                      
## sp_ff_kl_ks  0.472  0.000  0.000   0.040  0.081 -0.093               
## asenne_koul -1.000  0.000  0.000  -0.140 -0.100  0.035 -0.472        
## sp_ff_ksk:_ -0.002 -0.014  0.045  -0.002  0.002 -0.002 -0.002 -0.002
```

```r
getFE(fit11)
```

```
##                          Est.   SE      df     t     p    LL    UL
## (Intercept)              2.65 1.74   92.99  1.52 0.131 -0.81  6.10
## sp_eff_kesk              0.03 0.03 5321.85  0.89 0.376 -0.03  0.09
## asenne_kesk              0.80 0.02 5321.87 43.28 0.000  0.76  0.83
## ruotsi_kesk              0.21 0.17   90.88  1.20 0.233 -0.13  0.55
## kaupunki_kesk           -0.05 0.13   89.19 -0.41 0.681 -0.31  0.20
## maaseutu_kesk           -0.36 0.15   89.79 -2.44 0.017 -0.65 -0.07
## sp_eff_koulu_kesk       -1.09 0.79   92.81 -1.38 0.172 -2.66  0.48
## asenne_koulu             0.88 0.51   92.98  1.73 0.087 -0.13  1.90
## sp_eff_kesk:asenne_kesk -0.04 0.04 5332.89 -1.21 0.226 -0.12  0.03
```

```r
getVC(fit11)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.49 0.24
## 2 Residual        <NA> <NA>  1.01 1.03
```

```r
anova(fit9,fit11)
```

```
## Data: d
## Models:
## fit9: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
## fit11: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + sp_eff_kesk:asenne_kesk + ruotsi_kesk + kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu + (1 | kouluID)
##       npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)
## fit9    10 15761 15827 -7870.4    15741                     
## fit11   11 15761 15834 -7869.7    15739 1.4678  1     0.2257
```

```r
anova(fit11)
```

```
## Type III Analysis of Variance Table with Satterthwaite's method
##                          Sum Sq Mean Sq NumDF  DenDF   F value  Pr(>F)    
## sp_eff_kesk                0.80    0.80     1 5321.9    0.7836 0.37607    
## asenne_kesk             1923.45 1923.45     1 5321.9 1873.2716 < 2e-16 ***
## ruotsi_kesk                1.48    1.48     1   90.9    1.4418 0.23298    
## kaupunki_kesk              0.17    0.17     1   89.2    0.1704 0.68075    
## maaseutu_kesk              6.10    6.10     1   89.8    5.9447 0.01673 *  
## sp_eff_koulu_kesk          1.94    1.94     1   92.8    1.8941 0.17205    
## asenne_koulu               3.07    3.07     1   93.0    2.9906 0.08707 .  
## sp_eff_kesk:asenne_kesk    1.51    1.51     1 5332.9    1.4681 0.22570    
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

```r
r2mlm(fit11)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-44-1.png)<!-- -->

```
## $Decompositions
##                     total
## fixed           0.2863813
## slope variation 0.0000000
## mean variation  0.1350339
## sigma2          0.5785847
## 
## $R2s
##         total
## f   0.2863813
## v   0.0000000
## m   0.1350339
## fv  0.2863813
## fvm 0.4214153
```

### malli sukupuolen ja asenteiden välillä (mediaattorimalli)

Pitää laittaa lme4-paketin kautta, ei lmerTest.


```r
fit12 <- lme4::lmer(asenne_kesk ~ sp_eff_kesk+ (1|kouluID), data = d)
```

```
## boundary (singular) fit: see help('isSingular')
```

```r
summary(fit12)
```

```
## Linear mixed model fit by REML ['lmerMod']
## Formula: asenne_kesk ~ sp_eff_kesk + (1 | kouluID)
##    Data: d
## 
## REML criterion at convergence: 12249.4
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.4161 -0.6794  0.0181  0.6930  2.7609 
## 
## Random effects:
##  Groups   Name        Variance  Std.Dev. 
##  kouluID  (Intercept) 1.119e-32 1.058e-16
##  Residual             5.618e-01 7.495e-01
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##              Estimate Std. Error t value
## (Intercept) 2.551e-17  1.019e-02    0.00
## sp_eff_kesk 8.036e-01  2.059e-02   39.04
## 
## Correlation of Fixed Effects:
##             (Intr)
## sp_eff_kesk 0.000 
## optimizer (nloptwrap) convergence code: 0 (OK)
## boundary (singular) fit: see help('isSingular')
```

```r
#getFE(fit12)
getVC(fit12)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.00 0.00
## 2 Residual        <NA> <NA>  0.75 0.56
```

```r
r2mlm(fit12)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-45-1.png)<!-- -->

```
## $Decompositions
##                        total    within between
## fixed, within   2.197494e-01 0.2197494      NA
## fixed, between  0.000000e+00        NA       0
## slope variation 0.000000e+00 0.0000000      NA
## mean variation  1.553758e-32        NA       1
## sigma2          7.802506e-01 0.7802506      NA
## 
## $R2s
##            total    within between
## f1  2.197494e-01 0.2197494      NA
## f2  0.000000e+00        NA       0
## v   0.000000e+00 0.0000000      NA
## m   1.553758e-32        NA       1
## f   2.197494e-01        NA      NA
## fv  2.197494e-01 0.2197494      NA
## fvm 2.197494e-01        NA      NA
```

### Uudestaan lopullinen osaamismalli (lme4-komennolla)


```r
fit13<-lme4::lmer(osaamispistemaara~sp_eff_kesk+asenne_kesk+ruotsi_kesk+kaupunki_kesk+maaseutu_kesk+sp_eff_koulu_kesk+asenne_koulu+
              (1|kouluID),
            data=d,REML=F,
            control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e7)))
summary(fit13)
```

```
## Linear mixed model fit by maximum likelihood  ['lmerMod']
## Formula: osaamispistemaara ~ sp_eff_kesk + asenne_kesk + ruotsi_kesk +  
##     kaupunki_kesk + maaseutu_kesk + sp_eff_koulu_kesk + asenne_koulu +  
##     (1 | kouluID)
##    Data: d
## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+07))
## 
##      AIC      BIC   logLik deviance df.resid 
##  15760.8  15826.7  -7870.4  15740.8     5402 
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -3.3627 -0.6957  0.0035  0.6657  3.9642 
## 
## Random effects:
##  Groups   Name        Variance Std.Dev.
##  kouluID  (Intercept) 0.240    0.4899  
##  Residual             1.027    1.0134  
## Number of obs: 5412, groups:  kouluID, 90
## 
## Fixed effects:
##                   Estimate Std. Error t value
## (Intercept)        2.64028    1.73887   1.518
## sp_eff_kesk        0.02735    0.03151   0.868
## asenne_kesk        0.79732    0.01838  43.375
## ruotsi_kesk        0.20585    0.17186   1.198
## kaupunki_kesk     -0.05293    0.12922  -0.410
## maaseutu_kesk     -0.35839    0.14696  -2.439
## sp_eff_koulu_kesk -1.09081    0.79210  -1.377
## asenne_koulu       0.88109    0.51047   1.726
## 
## Correlation of Fixed Effects:
##             (Intr) sp_ff_ asnn_ks rts_ks kpnk_k mst_ks sp_f__
## sp_eff_kesk  0.000                                           
## asenne_kesk  0.000 -0.469                                    
## ruotsi_kesk  0.140  0.000  0.000                             
## kaupunk_ksk  0.100  0.000  0.000   0.218                     
## maaseut_ksk -0.035  0.000  0.000   0.220  0.512              
## sp_ff_kl_ks  0.472  0.000  0.000   0.040  0.081 -0.093       
## asenne_koul -1.000  0.000  0.000  -0.140 -0.100  0.035 -0.472
```

```r
#getFE(fit13)
getVC(fit13)
```

```
##        grp        var1 var2 sdcor vcov
## 1  kouluID (Intercept) <NA>  0.49 0.24
## 2 Residual        <NA> <NA>  1.01 1.03
```

```r
r2mlm(fit13)
```

![](ennakkotehtava_files/figure-html/unnamed-chunk-46-1.png)<!-- -->

```
## $Decompositions
##                     total    within   between
## fixed, within   0.2627945 0.3123243        NA
## fixed, between  0.0233593        NA 0.1472989
## slope variation 0.0000000 0.0000000        NA
## mean variation  0.1352250        NA 0.8527011
## sigma2          0.5786211 0.6876757        NA
## 
## $R2s
##         total    within   between
## f1  0.2627945 0.3123243        NA
## f2  0.0233593        NA 0.1472989
## v   0.0000000 0.0000000        NA
## m   0.1352250        NA 0.8527011
## f   0.2861538        NA        NA
## fv  0.2861538 0.3123243        NA
## fvm 0.4213789        NA        NA
```

### Selittääkö asenne-erot sukupuolten välillä osaamiseroja?


```r
med.out <- mediate(model.m=fit12,
                   model.y= fit13,
                   treat = "sp_eff_kesk", mediator = "asenne_kesk", boot = F)

summary(med.out)
```

```
## 
## Causal Mediation Analysis 
## 
## Quasi-Bayesian Confidence Intervals
## 
## Mediator Groups: kouluID 
## 
## Outcome Groups: kouluID 
## 
## Output Based on Overall Averages Across Groups 
## 
##                           Estimate 95% CI Lower 95% CI Upper p-value    
## ACME (control)            0.639722     0.597709     0.682461  <2e-16 ***
## ACME (treated)            0.639722     0.597709     0.682461  <2e-16 ***
## ADE (control)             0.028127    -0.033498     0.089643   0.398    
## ADE (treated)             0.028127    -0.033498     0.089643   0.398    
## Total Effect              0.667849     0.604364     0.728624  <2e-16 ***
## Prop. Mediated (control)  0.957574     0.874666     1.054159  <2e-16 ***
## Prop. Mediated (treated)  0.957574     0.874666     1.054159  <2e-16 ***
## ACME (average)            0.639722     0.597709     0.682461  <2e-16 ***
## ADE (average)             0.028127    -0.033498     0.089643   0.398    
## Prop. Mediated (average)  0.957574     0.874666     1.054159  <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Sample Size Used: 5412 
## 
## 
## Simulations: 1000
```

