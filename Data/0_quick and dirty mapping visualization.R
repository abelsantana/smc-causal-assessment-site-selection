library(tidyverse)

#Original dataset
orig_df<-read_csv("NotForGit/Step_0/csci_df2.csv")


#New results
#Traditional, merged
rsca_df<-read_csv("NotForGit/RSCA outputs/SMC_all_merged_output/traditional_merged_output/Merged_Module_Summary.csv") %>%
  mutate(Method="Traditional")
#Modified channel method
rsca_mod_df<-read_csv("NotForGit/RSCA outputs/SMC_all_merged_output/channel_matched_merged_output/Merged_Module_Summary.csv") %>%
  mutate(Method="Modified")


rsca_df2<-orig_df %>%
  transmute(masterid, stationcode,
            latitude, longitude, county, huc, regional_board, smcshed, smc_lu,
            chan_class,
            sampledate = as.Date(sampledate), 
            collectionmethodcode, fieldreplicate,
            csci, 
            # count, pcnt_ambiguous_individuals, pcnt_ambiguous_taxa, e 
            ) %>%
  group_by(masterid, sampledate) %>%
  slice_max(csci, with_ties = F) %>%
  ungroup() %>%
  mutate(csci_pf=case_when(csci<0.79~"Fail",T~"Pass"),
         # csci_class_pf=case_when(
         #   chan_class =="HB" & csci<0.67~"Fail_modified",chan_class =="HB" & csci<0.79~"Fail_reference",chan_class =="HB" & csci>=0.79~"Pass",
         #   chan_class =="SB0" & csci<0.78~"Fail_modified",chan_class =="SB0" & csci<0.78~"Fail_reference",chan_class =="SB0" & csci>=0.79~"Pass",
         #   chan_class =="SB2" & csci<0.75~"Fail_modified",chan_class =="SB2" & csci<0.75~"Fail_reference",chan_class =="SB2" & csci>=0.79~"Pass",
         #   csci<0.79~"Fail",T~"Pass")
  ) %>%
  group_by(masterid) %>%
  mutate(n_samples=length(csci_pf), n_fail=sum(csci_pf=="Fail")) %>%
  ungroup()

rsca_df3<-
  rsca_df2 %>%
    inner_join(
    rsca_df %>%
      transmute(
        masterid=test_site, 
        sampledate = as.Date(sampledate), 
        collectionmethodcode, fieldreplicate,
        scape_q10=qt10, scape_q50=qt50, scape_q90=qt90, 
        Std_conductivity=conductivity, 
        Std_eutrophication=eutrophication, 
        Std_habitat=habitat, 
        Std_temperature=temperature
      )) %>%
  left_join(
    rsca_mod_df %>%
      transmute(
        masterid=test_site, 
        sampledate = as.Date(sampledate), 
        collectionmethodcode, fieldreplicate,
        Mod_conductivity=conductivity, 
        Mod_eutrophication=eutrophication, 
        Mod_habitat=habitat, 
        Mod_temperature=temperature
      ))
  
write_csv(rsca_df3,"NotForGit/temp_rsca_df3.csv")

#Upon selecting a site/clicking on a site, return this table
mysite<-"402S00143"

tab_dat<-
  rsca_df3 %>%
  filter(masterid==mysite) %>%
  select(masterid,#stationcode,
         chan_class,sampledate, #csci, 
         starts_with("Std"), starts_with("Mod") ) %>%
  pivot_longer(cols=c(starts_with("Std"), starts_with("Mod")), 
               names_to = "Stressor", values_to = "Result") %>%
    mutate(Result=case_when(
      Result=="Passing CSCI"~"Pass",
      Result=="Unlikely Cause"~"Unlikely",
      Result=="Likely Cause"~"Likely",
      Result=="Indeterminate Cause"~"Indet",
      Result=="Cannot be Evaluated"~"CBE",
      T~NA_character_),
      Method=case_when(str_detect(Stressor,"Std")~"Standard",
                       str_detect(Stressor,"Mod")~"Modified",
                       T~"OTHER"
                       ),
      Stressor=case_when(str_detect(Stressor,"cond")~"Salinization",
                         str_detect(Stressor,"eutr")~"Eutrophication",
                         str_detect(Stressor,"habitat")~"Habitat",
                         str_detect(Stressor,"temperature")~"Temperature",
                         T~"OTHER"
                         )
      ) %>%
    pivot_wider(names_from = sampledate, values_from = Result) %>%
    arrange(masterid, Stressor, desc(Method))


tab_dat_alt<-
  rsca_df3 %>%
  filter(masterid==mysite) %>%
  select(masterid,#stationcode,
         chan_class,sampledate, #csci, 
         starts_with("Std"), starts_with("Mod") ) %>%
  pivot_longer(cols=c(starts_with("Std"), starts_with("Mod")), 
               names_to = "Stressor", values_to = "Result") %>%
  mutate(Result=case_when(
    Result=="Passing CSCI"~"Pass",
    Result=="Unlikely Cause"~"Unlikely",
    Result=="Likely Cause"~"Likely",
    Result=="Indeterminate Cause"~"Indet",
    Result=="Cannot be Evaluated"~"CBE",
    T~NA_character_),
    # Method=case_when(str_detect(Stressor,"Std")~"Standard",
    #                  str_detect(Stressor,"Mod")~"Modified",
    #                  T~"OTHER"
    # ),
    # Stressor=case_when(str_detect(Stressor,"cond")~"Salinization",
    #                    str_detect(Stressor,"eutr")~"Eutrophication",
    #                    str_detect(Stressor,"habitat")~"Habitat",
    #                    str_detect(Stressor,"temperature")~"Temperature",
    #                    T~"OTHER"
    # )
  ) %>%
  pivot_wider(names_from = Stressor, values_from = Result) %>%
  arrange(masterid, sampledate) %>%
  select(masterid, chan_class, sampledate, 
         Std_conductivity,Mod_conductivity, 
         Std_eutrophication,Mod_eutrophication,
         Std_habitat,Mod_habitat,
         Std_temperature,Mod_temperature)
