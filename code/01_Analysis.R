################## For the Birds ##########

## for the new reader for do the whole thing at one code run 

packages <- c("tidyverse",
              "bbmle",
              "mgcv",
              "DHARMa",
              "lme4",
              "here",
              "mgcViz")


installed <- packages %in% rownames(installed.packages())



if (any(!installed)) {
  install.packages(packages[!installed])
}


library(tidyverse)
library(bbmle)
library(mgcv)
library(DHARMa)
library(lme4)
library(here)
library(mgcViz)


## get the data

Birds <- read.csv(here::here("data/Birds.csv"))

str(Birds)

sum(is.na(Birds$HV_Length))

sum(is.na(Birds$distribution.score))


## no missing for data

hist(Birds$HV_Length)


## better transforming to the log

hist(Birds$distribution.score)


unique(Birds$NCS.2021)


## should remove the data defficeints
## rephrase for the threatend_non_threatened

# log transform the bod length
## create threatened status
# remove the DD
names(Birds)

Birds |> 
  rename("NCS" = "NCS.2021") |> 
  mutate(HV_Length = log1p(HV_Length)) |> 
  mutate(NCS = case_when(
    NCS %in% c("CR", "EN", "VU") ~ "1",
    NCS %in% c("LC", "NT") ~ "0",
    TRUE ~ NCS
  )) |> 
  filter(NCS != "DD") |> 
  mutate(NCS = as.numeric(NCS))-> Birds_an

nrow(Birds_an)
cor(Birds_an$HV_Length, Birds_an$distribution.score, 
    method = "spearman")


## no corelation between the CLimate adaptabil;ity and the body length

## now try the models

## first determine the best random structure

Rand_mod_1 <- lme4::glmer(NCS ~ HV_Length*distribution.score + (HV_Length|Family),
                          family = binomial,
                          data = Birds_an)


Rand_mod_2 <- lme4::glmer(NCS ~ HV_Length*distribution.score + (1|Family),
                          family = binomial,
                          data = Birds_an)

Rand_mod_3 <- glm(NCS ~ HV_Length*distribution.score,
                  family = binomial,
                  data = Birds_an)


## get the AICtab

bbmle::AICctab(Rand_mod_1,
               Rand_mod_2,
               Rand_mod_3)

MuMIn::AICc(Rand_mod_1,
            Rand_mod_2,
            Rand_mod_3)

## so the random intercept would do the job here
## select the random intercept and check for the models

an_model_full <- lme4::glmer(NCS ~ HV_Length*distribution.score + (1|Family),
                             family = binomial,
                             data = Birds_an)


an_model_add <- lme4::glmer(NCS ~ HV_Length + distribution.score + (1|Family),
                            family = binomial,
                            data = Birds_an)

an_model_length <- lme4::glmer(NCS ~ HV_Length + (1|Family),
                               family = binomial,
                               data = Birds_an)

an_model_dist <- lme4::glmer(NCS ~ distribution.score + (1|Family),
                             family = binomial,
                             data = Birds_an)


an_model_null <- lme4::glmer(NCS ~ 1 + (1|Family),
                             family = binomial,
                             data = Birds_an)

summary(an_model_dist)

summary(an_model_dist)$coefficient




MuMIn::AICc(an_model_full,
            an_model_add,
            an_model_length,
            an_model_dist,
            an_model_null)


bbmle::AICctab(an_model_full,
               an_model_add,
               an_model_length,
               an_model_dist,
               an_model_null)

write.csv(as.data.frame(summary(an_model_full)$coefficients), 
          here::here("sup/bird_full.csv"))

write.csv(as.data.frame(summary(an_model_add)$coefficients), 
          here::here("sup/bird_add.csv"))


write.csv(as.data.frame(summary(an_model_dist)$coefficients),
          here::here("sup/bird_dist.csv"))

## vallidate the models


bird_dharm_res <- simulateResiduals(an_model_dist)

plot(bird_dharm_res)

summary(an_model_dist)

## seems fine

################### Fo the MAmmals ######


mammals <- read.csv(here::here("data/Mammals.csv"))


## we will use the body size for the all mammals and do it

str(mammals)


hist(mammals$body.size)

## better log transferring the data

hist(mammals$no.of.zone)

## fine

## log_transform the length
# change the NCS
# remove DD

mammals |> 
  mutate(lg_body_length = log1p(body.size)) |> 
  mutate(NCS = case_when(
    NCS.2012 %in% c("CR", "EN", "VU") ~ "1",
    NCS.2012 %in% c("LC", "NT") ~ "0",
    TRUE ~ NCS.2012
  )) |> 
  mutate(NCS = as.numeric(NCS)) |> 
  filter(NCS != ("DD")) |> 
  rename("distribution.score" = "no.of.zone") |> 
  select(Family,
         Scientific.Name,
         lg_body_length,
         NCS,
         distribution.score)-> mammals_an

sum(is.na(mammals_an$NCS))
nrow(mammals_an)

sum(is.na(mammals_an$distribution.score))

cor(mammals_an$lg_body_length, mammals_an$distribution.score,
    method = "spearman")

## that's fine . But run first to with VIF to see it inflate this

mod_cor <- glm(NCS ~ lg_body_length + distribution.score,
               family = binomial, data = mammals_an)

car::vif(mod_cor)

## that's fine. 

## so go for the random structure

Rand_mod_1_mam <- lme4::glmer(NCS ~ lg_body_length*distribution.score + (lg_body_length|Family),
                              family = binomial,
                              data = mammals_an)


Rand_mod_2_mam <- lme4::glmer(NCS ~ lg_body_length*distribution.score + (1|Family),
                              family = binomial,
                              data = mammals_an)

Rand_mod_3_mam <- glm(NCS ~ lg_body_length*distribution.score,
                      family = binomial,
                      data = mammals_an)

AICctab(Rand_mod_1_mam,
        Rand_mod_2_mam,
        Rand_mod_3_mam)

MuMIn::AICc(Rand_mod_1_mam,
            Rand_mod_2_mam,
            Rand_mod_3_mam)

## it seems the family as the random structure wouldn't explain much of the variance

## without the random structure would be better to run


an_model_full_mam <- glm(NCS ~ lg_body_length*distribution.score,
                         family = binomial,
                         data = mammals_an)


an_model_add_mam <- glm(NCS ~ lg_body_length + distribution.score,
                        family = binomial,
                        data = mammals_an)

an_model_length_mam <- glm(NCS ~ lg_body_length ,
                           family = binomial,
                           data = mammals_an)

an_model_dist_mam <- glm(NCS ~ distribution.score,
                         family = binomial,
                         data = mammals_an)


an_model_null_mam <- glm(NCS ~ 1,
                         family = binomial,
                         data = mammals_an)


MuMIn::AICc(an_model_full_mam,
            an_model_add_mam,
            an_model_length_mam,
            an_model_dist_mam,
            an_model_null_mam)


AICctab(an_model_full_mam,
        an_model_add_mam,
        an_model_length_mam,
        an_model_dist_mam,
        an_model_null_mam)

#### let's see the summary


summary(an_model_dist_mam)


write.csv(as.data.frame(summary(an_model_dist_mam)$coefficients),
          file = here::here("sup/mam_dist.csv"))


write.csv(as.data.frame(summary(an_model_add_mam)$coefficients),
          file = here::here("sup/mam_add.csv"))


## vallidate the models

mam_dharm_res <- simulateResiduals(an_model_dist_mam)

plot(mam_dharm_res)

## looks okay

summary(an_model_dist_mam)

## let's do the similar thing for the wingspan of the non-volant mammals


mammals |> 
  filter(!is.na(wingspan)) |> 
  mutate(lg_wing_span = log1p(wingspan)) |> 
  mutate(NCS = case_when(
    NCS.2012 %in% c("CR", "EN", "VU") ~ "1",
    NCS.2012 %in% c("LC", "NT") ~ "0",
    TRUE ~ NCS.2012
  )) |> 
  mutate(NCS = as.numeric(NCS)) |> 
  filter(NCS != ("DD")) |> 
  rename("distribution.score" = "no.of.zone") |> 
  select(Family,
         Scientific.Name,
         lg_wing_span,
         NCS,
         distribution.score) -> bats_an




Rand_mod_1_bat <- lme4::glmer(NCS ~ lg_wing_span*distribution.score + (lg_wing_span|Family),
                              family = binomial,
                              data = bats_an)


Rand_mod_2_bat <- lme4::glmer(NCS ~ lg_wing_span*distribution.score + (1|Family),
                              family = binomial,
                              data = bats_an)

Rand_mod_3_bat <- glm(NCS ~ lg_wing_span*distribution.score,
                      family = binomial,
                      data = bats_an)

AICctab(Rand_mod_1_bat,
        Rand_mod_2_bat,
        Rand_mod_3_bat)


MuMIn::AICc(Rand_mod_1_bat,
            Rand_mod_2_bat,
            Rand_mod_3_bat)

## it seems the family as the random structure wouldn't explain much of the variance

## without the random structure would be better to run


an_model_full_bat <- glm(NCS ~ lg_wing_span*distribution.score,
                         family = binomial,
                         data = bats_an)


an_model_add_bat <- glm(NCS ~ lg_wing_span + distribution.score,
                        family = binomial,
                        data = bats_an)

an_model_length_bat <- glm(NCS ~ lg_wing_span ,
                           family = binomial,
                           data = bats_an)

an_model_dist_bat <- glm(NCS ~ distribution.score,
                         family = binomial,
                         data = bats_an)


an_model_null_bat <- glm(NCS ~ 1,
                         family = binomial,
                         data = bats_an)


AICctab(an_model_full_bat,
        an_model_add_bat,
        an_model_length_bat,
        an_model_dist_bat,
        an_model_null_bat)

MuMIn::AICc(an_model_full_bat,
            an_model_add_bat,
            an_model_length_bat,
            an_model_dist_bat,
            an_model_null_bat)


summary(an_model_null_bat)

write.csv(as.data.frame(summary(an_model_null_bat)$coefficient),
          here::here("sup/bat_null.csv"))


summary(an_model_full_bat)

write.csv(as.data.frame(summary(an_model_full_bat)$coefficient),
          here::here("sup/bat_full.csv"))



summary(an_model_dist_bat)

write.csv(as.data.frame(summary(an_model_dist_bat)$coefficient),
          here::here("sup/bat_dist.csv"))

# the null model is doing better, so wI wouldn't use this to explain the 
# models

## in case

summary(an_model_full_bat)
# but not correct to mention this here.


#### let's see the summary



###### do for the reptiles

Agamids <- read.csv(here::here("data/Reptiles.csv"))

Snakes <- read.csv(here::here("data/Snakes.csv"))

names(Agamids)
names(Snakes)

Agamids |> 
  bind_rows(Snakes |> 
              rename("Body.Size" = "Body.size") |> 
              rename("Zone.Score" = "no.of.zone")) |> 
  filter(!NCS.2012 %in% c("DD", "NE")) |> 
  na.omit() |> 
  mutate(Threatened = case_when(
    NCS.2012 %in% c("CR", "EN", "VU") ~ "1",
    TRUE ~ "0"
  )) |> 
  mutate(Threatened = as.numeric(Threatened))-> Reptiles_fin


## see the distirubution

hist(Reptiles_fin$Body.Size)

## neeed to transform

Reptiles_fin |> 
  mutate(log_Body = log1p(Body.Size)) -> Reptiles_fin

nrow(Reptiles_fin)
## see whether the body size and the number of zones corelated

cor(Reptiles_fin$Body.Size, Reptiles_fin$Zone.Score,
    method = "spearman")

## its fine , to make sure that the model wouldn't inflate

names(Reptiles_fin)


Rep_cor <- glm(Threatened ~ log_Body + Zone.Score, data = Reptiles_fin,
               family = binomial)

car::vif(Rep_cor)

## looks good

# test for the family structure


Rand_mod_1_Rep <- lme4::glmer(Threatened ~ log_Body*Zone.Score + (log_Body|Family),
                              data = Reptiles_fin,
                              family = binomial)



Rand_mod_2_Rep <- lme4::glmer(Threatened ~ log_Body*Zone.Score + (1|Family),
                              data = Reptiles_fin,
                              family = binomial)


Rand_mod_3_Rep <- glm(Threatened ~ log_Body*Zone.Score,
                      data = Reptiles_fin,
                      family = binomial)

AICctab(Rand_mod_1_Rep,
        Rand_mod_2_Rep,
        Rand_mod_3_Rep)

MuMIn::AICc(Rand_mod_1_Rep,
             Rand_mod_2_Rep,
             Rand_mod_3_Rep)

## model_3 ended up as the best


## try the models


Rep_mod_1 <- glm(Threatened ~ log_Body*Zone.Score,
                 data = Reptiles_fin,
                 family = binomial)

Rep_mod_2 <- glm(Threatened ~ log_Body + Zone.Score,
                 data = Reptiles_fin,
                 family = binomial)


Rep_mod_3 <- glm(Threatened ~  Zone.Score,
                 data = Reptiles_fin,
                 family = binomial)

Rep_mod_4 <- glm(Threatened ~ log_Body,
                 data = Reptiles_fin,
                 family = binomial)


Rep_mod_5 <- glm(Threatened ~ 1,
                 data = Reptiles_fin,
                 family = binomial)



bbmle::AICctab(Rep_mod_1,
               Rep_mod_2,
               Rep_mod_3,
               Rep_mod_4,
               Rep_mod_5)

MuMIn::AICc(Rep_mod_1,
            Rep_mod_2,
            Rep_mod_3,
            Rep_mod_4,
            Rep_mod_5)


write.csv(as.data.frame(summary(Rep_mod_1)$coefficients), 
          here::here("sup/Rep_full.csv"))



write.csv(as.data.frame(summary(Rep_mod_2)$coefficients), 
          here::here("sup/Rep_add.csv"))

## rep model 2 and three doing better with delta AICc less than the two and will keep the
## mod 2 for this


rep_residuals <- DHARMa::simulateResiduals(Rep_mod_2)


plot(rep_residuals)

## this is fine 


## now its fine.. let's see the summary

summary(Rep_mod_2)


## this is good for the reptiles now go with the amphibians and see


amph <- read.csv(here::here("data/Frog.csv"))

hist(amph$Body.Size)

## log transform the data

## filter the data defficient 


amph |> 
  mutate(log_body_size = log1p(amph$Body.Size)) |> 
  filter(NCS.2012 != "DD") |> 
  mutate(NCS = case_when(
    NCS.2012 %in% c("CR", "EN", "VU") ~ "1",
    TRUE ~ "0"
  )) |> 
  mutate(NCS = as.numeric(NCS)) |> 
  select(Family,
         Scientific.Name,
         log_body_size,
         No.of.zones,
         NCS) -> amph_an

cor(amph_an$log_body_size, amph_an$No.of.zones,
    method = "spearman")

nrow(amph_an)

## no fine 

# to be on the safe side test the VIF

amph_cor <- glm(NCS ~ log_body_size + No.of.zones, family = binomial,
                data = amph_an)


car::vif(amph_cor)

# fine too

## check for the family structure

amph_rand_1 <- lme4::glmer(NCS ~ log_body_size*No.of.zones + (1|Family),
                           data = amph_an,
                           family = binomial)


amph_rand_2 <- lme4::glmer(NCS ~ log_body_size*No.of.zones + (log_body_size*No.of.zones|Family),
                           data = amph_an,
                           family = binomial)


amph_rand_3 <- lme4::glmer(NCS ~ log_body_size*No.of.zones + (log_body_size|Family),
                           data = amph_an,
                           family = binomial)

amph_rand_4 <- lme4::glmer(NCS ~ log_body_size*No.of.zones + (No.of.zones|Family),
                           data = amph_an,
                           family = binomial)


amph_rand_5 <- lme4::glmer(NCS ~ log_body_size*No.of.zones + (log_body_size + No.of.zones|Family),
                           data = amph_an,
                           family = binomial)


amph_rand_6 <- glm(NCS ~ log_body_size*No.of.zones,
                   data = amph_an,
                   family = binomial)



AICctab(amph_rand_1,
        amph_rand_2,
        amph_rand_3,
        amph_rand_4,
        amph_rand_5,
        amph_rand_6)



MuMIn::AICc(amph_rand_1,
            amph_rand_2,
            amph_rand_3,
            amph_rand_4,
            amph_rand_5,
            amph_rand_6)

## model four will be our random structure and will use as our random structure in the models



## run the models

amph_mod_1 <- lme4::glmer(NCS ~ log_body_size*No.of.zones +
                            (No.of.zones|Family),
                          data = amph_an,
                          family = binomial)
# for this random structure it has a singular fit so select the next best model for the 
## random structure# it seems the next best is the generilized linear model


amph_mod_1 <- glm(NCS ~ log_body_size*No.of.zones,
                  data = amph_an,
                  family = binomial)

amph_mod_2 <- glm(NCS ~ log_body_size + No.of.zones,
                  data = amph_an,
                  family = binomial)

amph_mod_3 <- glm(NCS ~ log_body_size,
                  data = amph_an,
                  family = binomial)


amph_mod_4 <- glm(NCS ~  No.of.zones,
                  data = amph_an,
                  family = binomial)

amph_mod_5 <- glm(NCS ~  1,
                  data = amph_an,
                  family = binomial)

AICctab(amph_mod_1,
        amph_mod_2,
        amph_mod_3,
        amph_mod_4,
        amph_mod_5)

MuMIn::AICc(amph_mod_1,
            amph_mod_2,
            amph_mod_3,
            amph_mod_4,
            amph_mod_5)

write.csv(as.data.frame(summary(amph_mod_2)$coefficients),
          here::here("sup/amph_add.csv"))

write.csv(as.data.frame(summary(amph_mod_4)$coefficients),
          here::here("sup/amph_dist.csv"))

## mosel 4 doing the best job here so use this to use in the analysis

str(amph_an)

res_amph <- DHARMa::simulateResiduals(amph_mod_4)

plot(res_amph)


## good 

summary(amph_mod_4)



## go for the fish 


fish <- read.csv(here::here("data/Fish.csv"))

## remove the DDs

hist(fish$body.size)

## need to transform for the log

fish |> 
  mutate(log_body_size = log1p(body.size)) |> 
  dplyr::filter(NCS.2020 != "DD") |> 
  dplyr::mutate(NCS = case_when(
    NCS.2020 %in% c("CR", "EN", "VU") ~ "1",
    TRUE ~ "0")
  ) |> 
  dplyr::mutate(NCS = as.numeric(NCS)) |> 
  na.omit() -> fish_an


# get the random structure tested first

# test of the corelations

cor(fish_an$log_body_size, fish_an$no.of.zones,
    method = "spearman")

nrow(fish_an)
## that's fine

fish_rand_1 <- lme4::glmer(NCS ~ log_body_size*no.of.zones + 
                             (log_body_size*no.of.zones|Family),
                           family = binomial,
                           data = fish_an)

# there is a convergence issue, but let's see

fish_rand_2 <- lme4::glmer(NCS ~ log_body_size*no.of.zones + 
                             (log_body_size + no.of.zones|Family),
                           family = binomial(link = "logit"),
                           data = fish_an)

fish_rand_2 <- glmmTMB::glmmTMB(NCS ~ log_body_size*no.of.zones + 
                                  (log_body_size + no.of.zones|Family),
                                family = binomial(link = "logit"),
                                data = fish_an)

## worked but still converged


fish_rand_3 <- lme4::glmer(NCS ~ log_body_size*no.of.zones + 
                             (no.of.zones|Family),
                           family = binomial,
                           data = fish_an)

fish_rand_4 <- lme4::glmer(NCS ~ log_body_size*no.of.zones + 
                             (log_body_size|Family),
                           family = binomial,
                           data = fish_an)

fish_rand_5 <- lme4::glmer(NCS ~ log_body_size*no.of.zones + 
                             (1|Family),
                           family = binomial,
                           data = fish_an)

fish_rand_6 <- glm(NCS ~ log_body_size*no.of.zones,
                   family = binomial,
                   data = fish_an)


### compare the models

MuMIn::AICc(fish_rand_2,
                 fish_rand_3,
                 fish_rand_4,
                 fish_rand_5,
                 fish_rand_6)


## model 6 is doing better than anyother so use that for the finalized models


#fish_rand_6 as the model

fish_mod_1 <- glm(NCS ~ log_body_size*no.of.zones,
                  family = binomial,
                  data = fish_an)

fish_mod_2 <- glm(NCS ~ log_body_size + no.of.zones,
                  family = binomial,
                  data = fish_an)


fish_mod_3 <- glm(NCS ~  no.of.zones,
                  family = binomial,
                  data = fish_an)


fish_mod_4 <- glm(NCS ~  log_body_size,
                  family = binomial,
                  data = fish_an)

fish_mod_5 <- glm(NCS ~  1,
                  family = binomial,
                  data = fish_an)



bbmle::AICctab(fish_mod_1,
               fish_mod_2,
               fish_mod_3,
               fish_mod_4,
               fish_mod_5)

MuMIn::AICc(fish_mod_1,
            fish_mod_2,
            fish_mod_3,
            fish_mod_4,
            fish_mod_5)




## model two showed as the best one so use it to vallidate

res_fish <- DHARMa::simulateResiduals(fish_mod_2)

plot(res_fish)

## surely non-linear relationship let's plot the residuals and see

plot(fish_an$log_body_size,res_fish$scaledResiduals)
lines(lowess(fish_an$log_body_size, res_fish$scaledResiduals))

## seems to have a more localized smoothings, so better to go for the 
# gam, but first use the quadratic term in the linear regression


fish_quad <- glm(NCS ~ (log_body_size + I(log_body_size^2)) + no.of.zones,
                 family = binomial,
                 data = fish_an)


AICctab(fish_quad, fish_mod_2)


MuMIn::AICc(fish_quad)

# still model 2 is doing better check the residuals

res_fish_quad <- DHARMa::simulateResiduals(fish_quad)


plot(res_fish_quad)

# no change, so need to go for the additive models

fish_add_1 <- mgcv::gam(NCS ~ s(log_body_size) + no.of.zones,
                        family = binomial,
                        method = "ML",
                        data = fish_an)

AICctab(fish_add_1,
        fish_mod_2)

MuMIn::AICc(fish_add_1,
                 fish_mod_2)

# similar so check the residuals

res_fish_add <- DHARMa::simulateResiduals(fish_add_1)

plot(res_fish_add)

boxplot(res_fish_add$scaledResiduals ~ factor(fish_an$no.of.zones))

## zones have a curvature not the body size
#3 let's see

fish_quad_2<- glm(NCS ~ log_body_size + (no.of.zones + I(no.of.zones^2)),
                  family = binomial,
                  data = fish_an)

AICctab(fish_quad_2,
        fish_mod_2)


MuMIn::AICc(fish_quad_2,
            fish_mod_2)

## nope

## go for the smoothing

k <- 3:10

model_list <- list()

for(i in k){
  
  model_list[[as.character(i)]] <- tryCatch({
    
    mgcv::gam(
      NCS ~ log_body_size + s(no.of.zones, k = i),
      family = binomial,
      method = "REML",
      data = fish_an
    )
    
  }, error = function(e){
    
    message("Error at k = ", i, ": ")
    return(NULL)
    
  })
  
}


print(map(model_list_fish_gam, MuMIn::AICc))

## both arr the same

summary(model_list_fish_gam$`3`)


fish_add_2 <- mgcv::gam(NCS ~ log_body_size + s(no.of.zones, k= 4),
                        family = binomial,
                        method = "REML",
                        data = fish_an)



res_fish_add <- DHARMa::simulateResiduals(fish_add_2)

plot(res_fish_add)


## it is not doing better either... 
## it seems like more phylogenetic relationship explain this variation 
## and I would keep the normal selected model here, the fish_model_2


summary(fish_mod_1)


write.csv(as.data.frame(summary(fish_mod_1)$coefficients),
          here::here("sup/fish_full.csv"))

summary(fish_mod_2)

write.csv(as.data.frame(summary(fish_mod_2)$coefficients),
          here::here("sup/fish_add.csv"))

summary(fish_quad)

write.csv(as.data.frame(summary(fish_quad)$coefficients),
          here::here("sup/fish_quad.csv"))


summary(fish_quad_2)

write.csv(as.data.frame(summary(fish_quad_2)$coefficients),
          here::here("sup/fish_quad_dist.csv"))



summary(model_list_fish_gam$`3`)

summary(model_list_fish_gam$`4`)


## both showed a significant effect on the NCS


########################### Figures ###############################
####################################################################


fig_theme <- theme(panel.background = element_rect(fill = "white"),
                   axis.line = element_line(colour = "black"),
                   axis.title = element_text(size = 26),
                   axis.text = element_text(size = 19))

############### Birds #####################


summary(an_model_dist)

### numbner of zones is the main predictor


## create new data
unique(Birds_an$Family)

## averaged across the families

new_birds <- expand.grid(distribution.score = seq(from = 1, to= 5, length =nrow(Birds_an)),
                         Family = unique(Birds_an$Family))



predict_bird <- predict(an_model_dist, new_birds, se.fit = T, type = "link")


new_birds$fitted <- plogis(predict_bird$fit)
new_birds$lower <- plogis(predict_bird$fit - 1.96*predict_bird$se.fit)
new_birds$upper <- plogis(predict_bird$fit + 1.96*predict_bird$se.fit)

new_birds |> 
  group_by(distribution.score) |> 
  summarise(
    fitted = mean(fitted),
    lower = mean(lower),
    upper = mean(upper)
  ) -> new_birds

ggplot()+
  geom_blank(data = Birds_an, aes(x = distribution.score, y = NCS))+
  geom_line(data = new_birds, aes(x = distribution.score, y = fitted), 
            col = "darkblue"
            ,linewidth = 1.2)+
  geom_ribbon(data = new_birds, aes(x = distribution.score, y = fitted, 
                                    ymin = lower, ymax = upper), alpha = 0.3)+
  xlab("Number of Zones")+
  ylab("Probability of being threatened")+
  fig_theme -> plot_bird_zone



### go for the mammals


summary(an_model_dist_mam)

##same applies for the mammals and can use the same principal to plot


new_mam <- data.frame(distribution.score = seq(from = 1, to= 5, length = nrow(mammals_an)))

predict_mam <- predict(an_model_dist_mam, new_mam, se.fit = T, type = "link",
                       re.form = NA)


new_mam$fitted <- plogis(predict_mam$fit)
new_mam$lower <- plogis(predict_mam$fit - 1.96*predict_mam$se.fit)
new_mam$upper <- plogis(predict_mam$fit + 1.96*predict_mam$se.fit)

ggplot()+
  geom_blank(data = mammals_an, aes(x = distribution.score, y = NCS))+
  geom_line(data = new_mam, aes(x = distribution.score, y = fitted), 
            col = "darkblue"
            ,linewidth = 1.2)+
  geom_ribbon(data = new_mam, aes(x = distribution.score, y = fitted, 
                                  ymin = lower, ymax = upper), alpha = 0.3)+
  xlab("Number of Zones")+
  ylab("Probability of being threatened")+
  fig_theme -> plot_mammal_zone


### for the Reptiles


summary(Rep_mod_2)

new_rep <- data.frame(
  Zone.Score = seq(from = 1, to = 5, length = nrow(Reptiles_fin)),
  log_Body = mean(Reptiles_fin$log_Body)
)


pred_rep <- predict(Rep_mod_2, new_rep, type = "link",
                    se.fit = T)




new_rep$fitted <- plogis(pred_rep$fit)

new_rep$lower <- plogis(pred_rep$fit - 1.96*pred_rep$se.fit)
new_rep$upper <- plogis(pred_rep$fit + 1.96*pred_rep$se.fit)

pred_summary <- new_rep |> 
  group_by(Zone.Score) |> 
  summarise(
    fitted = mean(fitted),
    lower = mean(lower),
    upper = mean(upper)
  )

ggplot()+
  geom_blank(data = Reptiles_fin, aes(x = Zone.Score, y = Threatened))+
  geom_line(data = pred_summary, aes(x = Zone.Score, y = fitted), 
            col = "darkblue"
            ,linewidth = 1.2)+
  geom_ribbon(data = pred_summary, aes(x = Zone.Score, y = fitted, 
                                       ymin = lower, ymax = upper), alpha = 0.3)+
  xlab("Number of Zones")+
  ylab("Probability of being threatened")+
  fig_theme -> plot_reptiles_zone


## for the body size

new_rep_body <- data.frame(
  log_Body = seq(from = min(Reptiles_fin$log_Body), to = max(Reptiles_fin$log_Body),
                 length = nrow(Reptiles_fin)),
  Zone.Score = median(Reptiles_fin$Zone.Score)
)

pred_rep_body <- predict(Rep_mod_2, new_rep_body, se.fit = T, type = "link",
)

new_rep_body$fitted <- plogis(pred_rep_body$fit)

new_rep_body$lower <- plogis(pred_rep_body$fit - 1.96*pred_rep_body$se.fit)

new_rep_body$upper <- plogis(pred_rep_body$fit + 1.96*pred_rep_body$se.fit)


pred_summary_body <- new_rep_body |> 
  group_by(log_Body) |> 
  summarise(
    fitted = mean(fitted),
    lower = mean(lower),
    upper = mean(upper)
  )


ggplot()+
  geom_blank(data = Reptiles_fin, aes(x = log_Body, y = Threatened))+
  geom_line(data = pred_summary_body, aes(x = log_Body, y = fitted), 
            col = "darkblue"
            ,linewidth = 1.2)+
  geom_ribbon(data = pred_summary_body, aes(x = log_Body, y = fitted, 
                                            ymin = lower, ymax = upper), alpha = 0.3)+
  xlab("log (Body Length)")+
  ylab("Probability of being threatened")+
  fig_theme -> plot_reptiles_body


# fine 


## go for the  amphis

summary(amph_mod_4)

### just number of Zones

new_amph <- data.frame(No.of.zones = seq(from = 1, to = 5, length = nrow(amph_an)))


pred_amph <- predict(amph_mod_4, new_amph, se.fit = T, type = "link")


new_amph$fitted <- plogis(pred_amph$fit)  

new_amph$lower <- plogis(pred_amph$fit - 1.96*pred_amph$se.fit)
new_amph$upper <- plogis(pred_amph$fit + 1.96*pred_amph$se.fit)


ggplot()+
  geom_blank(data = amph_an, aes(x = No.of.zones, y = NCS))+
  geom_line(data = new_amph, aes(x = No.of.zones, y = fitted), 
            col = "darkblue"
            ,linewidth = 1.2)+
  geom_ribbon(data = new_amph, aes(x = No.of.zones, y = fitted, 
                                   ymin = lower, ymax = upper), alpha = 0.3)+
  xlab("Number of Zones")+
  ylab("Probability of being threatened")+
  fig_theme -> plot_amphibians_zone


#### fish ####



summary(fish_mod_2)


## so both have an effect without the random effect here


new_fish <- data.frame(
  no.of.zones = seq(from = 1, to = 5, length = nrow(fish_an)),
  log_body_size = mean(fish_an$log_body_size)
)


pred_fish <- predict(fish_mod_2, new_fish, se.fit = T, type = "link")


new_fish$fitted <- plogis(pred_fish$fit)
new_fish$lower <- plogis(pred_fish$fit - 1.96*pred_fish$se.fit)
new_fish$upper <- plogis(pred_fish$fit + 1.96*pred_fish$se.fit)



ggplot()+
  geom_blank(data = fish_an, aes(x = no.of.zones, y = NCS))+
  geom_line(data = new_fish, aes(x = no.of.zones, y = fitted), 
            col = "darkblue"
            ,linewidth = 1.2)+
  geom_ribbon(data = new_fish, aes(x = no.of.zones, y = fitted, 
                                   ymin = lower, ymax = upper), alpha = 0.3)+
  xlab("Number of Zones")+
  ylab("Probability of being threatened")+
  fig_theme -> plot_fish_zone



#3 for the body size


new_fish_body <- data.frame(
  no.of.zones = median(fish_an$no.of.zones),
  log_body_size = seq(from = min(fish_an$log_body_size), to = max(fish_an$log_body_size),
                      length = nrow(fish_an))
)




pred_fish_body <- predict(fish_mod_2, new_fish_body, se.fit = T, type = "link")


new_fish_body$fitted <- plogis(pred_fish_body$fit)
new_fish_body$lower <- plogis(pred_fish_body$fit - 1.96*pred_fish_body$se.fit)
new_fish_body$upper <- plogis(pred_fish_body$fit + 1.96*pred_fish_body$se.fit)



ggplot()+
  geom_blank(data = fish_an, aes(x = log_body_size, y = NCS))+
  geom_line(data = new_fish_body, aes(x = log_body_size, y = fitted), 
            col = "darkblue"
            ,linewidth = 1.2)+
  geom_ribbon(data = new_fish_body, aes(x = log_body_size, y = fitted, 
                                        ymin = lower, ymax = upper), alpha = 0.3)+
  xlab("log(Body Length)")+
  ylab("Probability of being threatened")+
  fig_theme -> plot_fish_body



plot_list <- list("bird_zone" = plot_bird_zone,
                  "mammal_zone" = plot_mammal_zone,
                  "Reptile_body" = plot_reptiles_body,
                  "Reptile_Zone" = plot_reptiles_zone,
                  "Amphibians_Zone" = plot_amphibians_zone,
                  "Fish_Body" = plot_fish_body,
                  "Fish_Zone" = plot_fish_zone)

purrr::walk2(names(plot_list),plot_list, ~ ggsave(here::here("figures",paste0(.x, ".png")),
                                                  plot = .y,                    
                                                  units = "in",
                                                  width = 9,
                                                  height = 7,
                                                  dpi = 600))


#################### Discriptives ####################################
#####################################################################


## descriptive stats for the classes
## threatened status percentages for each class


mammals_an |> 
  group_by(NCS) |> 
  summarise(
    count = n()
  ) |> 
  mutate(
    percentage = count/sum(count)*100
  )


Birds_an |> 
  group_by(NCS) |> 
  summarise(
    count = n()
  ) |> 
  mutate(
    percentage = count/sum(count)*100
  )


Reptiles_fin |> 
  group_by(Threatened) |> 
  summarise(
    count = n()
  ) |> 
  mutate(
    percentage = count/sum(count)*100
  )


amph_an |> 
  group_by(amph_an$NCS) |> 
  summarise(
    count = n()
  ) |> 
  mutate(
    percentage = count/sum(count)*100
  )


fish_an |> 
  group_by(NCS) |> 
  summarise(
    count = n()
  ) |> 
  mutate(
    percentage = count/sum(count)*100
  )


(1- exp(-2.265))*100

(1- exp(-2.235))*100

(1-exp(-0.887))*100

(1- exp(-0.831))*100


(1- exp(-0.989))*100


#### 

## get the proportions of the DDs in the data

mammals <- read.csv(here::here("data/Mammals.csv"))

mammals |> 
  group_by(NCS.2012) |> 
  summarise(
    count = n()
  ) |> 
  mutate(perc = count/sum(count)*100)


birds <- read.csv(here::here("data/Birds.csv"))


birds |> 
  group_by(NCS.2021) |> 
  summarise(
    count = n()
  ) |> 
  mutate(perc = count/sum(count)*100)


Reptiles_fin |> 
  group_by(NCS.2012) |> 
  summarise(
    count = n()
  ) |> 
  mutate(perc = count/sum(count)*100)

reptiles <- read.csv(here::here("data/Reptiles.csv"))


reptiles |> 
  group_by(NCS.2012) |> 
  summarise(
    count = n()
  ) |> 
  mutate(perc = count/sum(count)*100)


amph <- read.csv(here::here("data/Frog.csv"))


amph |> 
  group_by(NCS.2012) |> 
  summarise(
    count = n()
  ) |> 
  mutate(perc = count/sum(count)*100)


fish <- read.csv(here::here("data/Fish.csv"))         


fish |> 
  group_by(NCS.2020) |> 
  summarise(
    count = n()
  ) |> 
  mutate(perc = count/sum(count)*100)


mean(fish$body.size, na.rm = T)

exp(4.0)

10^4.5

10^2

10^2.5


save.image(file = here::here("01_Analysis.RData"))
############################## END ############################################
###############################################################################