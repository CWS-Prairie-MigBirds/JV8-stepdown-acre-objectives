#Adjust Stepdown acre objectives (JV x state/province) based input from each JV
#Written by: Barry Robinson
#Date: Dec 11, 2026

#This script applies adjustments to the V3 JV8 stepdown acre objectives based on specific requires from individual JVs.
#Additions or subtractions of acres to/from a conservation action for an individual JV will be allocated to the remaining JVs proportional to the acres in that conservation action category
#Adjustments are made for an entire JV, not JV x state/province, so all adjustements will have to be apportioned to state/province strata based on proportion of existing acres.
#e.g. RWBJV wants to add ~3000 acres to their protection objectives, which requires a reduction of ~3000 acres from protection for the other JVs. The 3000 acres removed will be approtioned to each 
#JV x state/probince strata based on the porportion of total protection acres within each stratum.

#load libraries
library(dplyr)
library(readxl)
#Import V3 Stepdown results for JV x state/province
acresXjvState <- read.csv("Output/Final/StepdownObj_jvState_V3.csv")
acresXjv <- read.csv("Output/Final/StepdownObj_jv_V3.csv")

#Import manually adjusted objectives (RWBJV only)
rwb <- read_excel("Data/StepdownObj_jv_V3 -RWBJV_21Sep2026.xlsx", sheet = "StepdownObj_jv_V3")
names(rwb) <- names(acresXjv)

#calculate change in acres for each conservation category after accounting for the manual adjustment.
delta <- rwb |>
  filter(JV == "RWBJV") |>
  select(-JV) -
  rwb |>
  filter(JV == "RWBJV-JV8 Proposed") |>
  select(-JV)

#Calculate proportion of acres for each JVxState/province for each category (excluding RWBJV)
acres_prop <- acresXjvState |>
  filter(!JV == "RWBJV") |>
  mutate(across(where(is.numeric), ~ .x / sum(.x, na.rm = TRUE)))
acres_prop |> summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE)))

#multiply proportions by delta acres
delta_vec <- unlist(delta)

acres_delta <- acres_prop |>
  mutate(across(all_of(names(delta_vec)), ~ .x * delta_vec[[cur_column()]]))

acres_delta |> summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE)))

#Add acres_delta back to jvState acres
num_cols <- names(acresXjvState)[sapply(acresXjvState, is.numeric)]

acres_adjusted <- acresXjvState |>
  filter(!JV == "RWBJV")
acres_adjusted[num_cols] <- round(acres_adjusted[num_cols] + acres_delta[num_cols], 0)

#add back row for RWBJV
rwb_only <- rwb |>
  filter(JV == "RWBJV-JV8 Proposed") |>
  mutate(
    JV = "RWBJV",
    jv_state = "Rainwater Basin_US-NE"
  )

jv_order <- c("PHJV", "PPJV", "NGPJV", "RWBJV", "PLJV", "OPJV", "RGJV")
acresXjvState_adj <- bind_rows(
  acres_adjusted |>
    filter(!JV == "RWBJV"),
  rwb_only
) |> 
  arrange(factor(JV, levels = jv_order))

#calculate new total acres by JV
acresXjv_adj <- acresXjvState_adj |>
  group_by(JV) |>
  summarize(across(all_of(num_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop") |>
  arrange(factor(JV, levels = jv_order))

#export results
write.csv(acresXjv_adj, "Output/Final/StepdownObj_jv_V3.1.csv", row.names = F)
write.csv(acresXjvState_adj, "Output/Final/StepdownObj_jvState_V3.1.csv", row.names = F)

