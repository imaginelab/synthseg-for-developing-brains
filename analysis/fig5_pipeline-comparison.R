library(ggpubr)
library(ggridges)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(stringr)
library(patchwork)
library(emmeans)

# Path to save figures to
basepath='/rds/project/kw350/rds-kw350-meld/growthcharts/dev/BOPS/'
outpath=paste0(basepath,'/figs/')
setwd('/rds/project/kw350/rds-kw350-meld/growthcharts/dev/BOPS/code/BCP-pipeline-testing')

### STEP (1) ADULT PIPELINES ON INFANT DATA ###
# SuperSynth on BOPs
files_SuperSynth <- list.files(
  "BIDS/derivatives/SuperSynth",
  pattern = "qc-labels\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
df_SuperSynth <- map_dfr(files_SuperSynth, \(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(
      subject = str_extract(file, "sub-[^/]+"),
      session = str_extract(file, "ses-[^/]+")
    )
})

# SuperSynth with resizing on BOPs 
files_SuperSynth_resize <- list.files(
  "BIDS/derivatives/SuperSynth-resize",
  pattern = "qc-labels\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
df_SuperSynth_resize <- map_dfr(files_SuperSynth_resize, \(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(
      subject = str_extract(file, "sub-[^/]+"),
      session = str_extract(file, "ses-[^/]+")
    )
})

# STEP (2) INFANT PIPELINE ON ADULT DATA
# BIBSnet on IBSR
files_IBSR <- list.files(
  "../../../../data/IBSR/BIDS/derivatives/bibsnet-vanilla/",
  pattern = "qc-labels\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
df_IBSR <- map_dfr(files_IBSR, \(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(
      subject = str_extract(file, "sub-[^/]+"),
      session = str_extract(file, "ses-[^/]+")
    )
})

# BIBSnet with resizing on IBSR
files_IBSR_byage <- list.files(
  "../../../../data/IBSR/BIDS/derivatives/bibsnet-resize-by-age/",
  pattern = "qc-labels\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
df_IBSR_byage <- map_dfr(files_IBSR_byage, \(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(
      subject = str_extract(file, "sub-[^/]+"),
      session = str_extract(file, "ses-[^/]+")
    )
})

# SynthSeg on IBSR
files_IBSR_SSr <- list.files(
  "../../../../data/IBSR/BIDS/derivatives/synthseg-robust/",
  pattern = "qc-labels\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
df_IBSR_SSr <- map_dfr(files_IBSR_SSr, \(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(
      subject = str_extract(file, "sub-[^/]+"),
      session = str_extract(file, "ses-[^/]+")
    )
})

### STEP (3) DEDICATED INFANT PIPELINE ON INFANT DATA ###
# BIBSnet on BOPs
files_bibsnet_bobs <- list.files(
  "BIDS/derivatives/bibsnet-vanilla",
  pattern = "qc-labels\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
df_bibsnet_bobs <- map_dfr(files_bibsnet_bobs, \(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(
      subject = str_extract(file, "sub-[^/]+"),
      session = str_extract(file, "ses-[^/]+")
    )
})

# SynthSeg rescale and crop on BOPs
files_ssrc_bobs <- list.files(
  "BIDS/derivatives/synthseg-robust-resize-crop",
  pattern = "T1w_dice-scores-qc-labels.csv",
  recursive = TRUE,
  full.names = TRUE
)
df_ssrc_bobs <- map_dfr(files_ssrc_bobs, \(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(
      subject = str_extract(file, "sub-[^/]+"),
      session = str_extract(file, "ses-[^/]+")
    )
})


# Assemble dataframe for comprison
df_compare_SuperSynth <- df_SuperSynth %>%
  select(subject, session, name, dice) %>%
  rename(dice_vanilla = dice) %>%
  left_join(
    df_SuperSynth_resize %>%
      select(subject, session, name, dice) %>%
      rename(dice_resize = dice),
    by = c("subject", "session", "name")
  )


df_compare_IBSR <- df_IBSR %>%
  select(subject, session, name, dice) %>%
  rename(dice_vanilla = dice) %>%
  left_join(
    df_IBSR_SSr %>%
      select(subject, session, name, dice) %>%
      rename(dice_SSr = dice),
    by = c("subject", "session", "name")
  ) %>%
  left_join(
    df_IBSR_byage %>%
      select(subject, session, name, dice) %>%
      rename(dice_byage = dice),
    by = c("subject", "session", "name")
  )

# Choose only adult subjects for IBSR
IBSR_adult_subs=c('sub-IBSR-01','sub-IBSR-02','sub-IBSR-05','sub-IBSR-06','sub-IBSR-07','sub-IBSR-09','sub-IBSR-10','sub-IBSR-11','sub-IBSR-12')
IBSR_adult_ages=c(13794.25,15255.25,15255.25,17081.5,25847.5,15255.25,13063.75,21829.75,26212.75)

df_compare_IBSR_adult <- df_compare_IBSR %>%
  filter(subject %in% IBSR_adult_subs)

df_compare_bibsnet_bops <- df_bibsnet_bobs %>%
  select(subject, session, name, dice) %>%
  rename(dice_bibsnet = dice) %>%
  left_join(
    df_ssrc_bobs %>%
      select(subject, session, name, dice) %>%
      rename(dice_ssrc = dice),
    by = c("subject", "session", "name")
  )

# Reshape for plotting
df_plot_SuperSynth <- df_compare_SuperSynth %>%
  pivot_longer(
    cols = c(dice_vanilla, dice_resize),
    names_to = "group",
    values_to = "dice"
  ) %>%
  mutate(
    group = recode(
      group,
      dice_vanilla = "SuperSynth original",
      dice_resize = "SuperSynth resize"
    )
  )

df_plot_IBSR <- df_compare_IBSR_adult %>%
  pivot_longer(
    cols = c(dice_vanilla, dice_SSr, dice_byage),
    names_to = "group",
    values_to = "dice"
  ) %>%
  mutate(
    group = recode(
      group,
      dice_vanilla = "BIBSnet original",
      dice_SSr = "SynthSeg", 
      dice_byage = 'BIBSnet resize'
    )
  )

df_plot_infant <- df_compare_bibsnet_bops %>%
  pivot_longer(
    cols = c(dice_bibsnet, dice_ssrc),
    names_to = "group",
    values_to = "dice"
  ) %>%
  mutate(
    group = recode(
      group,
      dice_bibsnet = "BIBSnet",
      dice_ssrc = "SynthSeg resize+crop"
    )
  )


df_plot_SuperSynth$pipeline = 'SuperSynth on BOPS'
df_plot_IBSR$pipeline = 'BIBSnet on IBSR'
df_plot_infant$pipeline = 'BIBSnet on BOPS'

df_plot_all = df_plot_SuperSynth %>% full_join(df_plot_IBSR) %>% full_join(df_plot_infant)
df_plot_all = df_plot_all %>% mutate(region = gsub('\\.',' & ',gsub('general.csf','csf',gsub('.white.',' white ',gsub('.grey.',' grey ',gsub('qc.','',name))))))

df_plot_all <- df_plot_all %>%
  filter(region != "csf")

df_plot_all$region = stringr::str_to_sentence(df_plot_all$region)
df_plot_all$region = factor(df_plot_all$region, levels=rev(c('General grey matter','General white matter', 'Hippocampus & amygdala','Putamen & pallidum','Brainstem','Cerebellum','Thalamus')))

# Pairwise comparisons within each region
library(dplyr)

# Pairwise comparisons within each region
stat.test <- df_plot_all %>%
  group_by(pipeline, region) %>%
  group_modify(~ as.data.frame(
    emmeans(lme(dice ~ group, random = ~ 1 | subject, data = na.omit(.x)),
            pairwise ~ group, adjust = "none")$contrasts
  ))

stat.test.significant <- stat.test %>%
  group_by(contrast) %>%
  mutate(p.fdr = p.adjust(p.value, method = "fdr")) %>%
  filter(p.value < 0.05)

stat.test.significant$p.value = cut(stat.test.significant$p.value, breaks = c(-Inf, 0.001, 0.01, 0.05, Inf), labels = c("P<0.001", "P<0.01", "P<0.05", "n.s."))
stat.test.significant$p.fdr = cut(stat.test.significant$p.fdr, breaks = c(-Inf, 0.001, 0.01, 0.05, Inf), labels = c("P<0.001", "P<0.01", "P<0.05", "n.s."))

stat.test.significant$estimate = round(stat.test.significant$estimate, 2)
stat.test.significant$t.ratio = round(stat.test.significant$t.ratio, 1)
stat.test.significant$SE = round(stat.test.significant$SE, 3)

write.csv(stat.test.significant,paste0(outpath, 'pipeline_comparison.csv'))

p1 = df_plot_all %>%
  filter(!(pipeline=='BIBSnet' & group=='resize')) %>% 
  #filter(region != 'Cerebellum' & region != 'Brainstem') %>% 
  filter(region != 'Cerebellum' ) %>% 
  filter(pipeline != 'SIAM') %>% 
  group_by(pipeline) %>% 
  ggplot(aes(x = dice, y = region, fill = group, colour = group)) +
  geom_density_ridges(
    alpha = 0.3,
    scale = 1  ) +
  facet_wrap( ~ pipeline) +
  labs(x = "Dice", y = NULL, fill = "Group", colour = "Group") +
  theme_minimal()


# Fix region order 
region_levels <- df_plot_all %>%
  filter(region != 'Cerebellum') %>%
  pull(region) %>% unique() %>% sort()   

ridge_plot <- function(dat, cols, title = NULL) {
  dat %>%
    filter(region != 'Cerebellum') %>%
    mutate(region = factor(region, levels = region_levels)) %>%
    ggplot(aes(x = dice, y = region, fill = group, colour = group)) +
    geom_density_ridges(alpha = 0.3, scale = 1,from = 0.6, to = 1, rel_min_height=0.0001) +
    scale_y_discrete(drop = FALSE) +                  # same rows in every panel
    coord_cartesian(xlim = c(0.6,1),
                ylim = c(1, length(region_levels) + 1),
                clip = 'off') +   # same x range, no data dropped
    scale_fill_manual(values = cols) +
    scale_colour_manual(values = cols) +
    labs(x = "Dice", y = NULL, fill = NULL, colour = NULL, title = title) +
    theme_minimal() +
    guides(fill = guide_legend(nrow = 3), colour = guide_legend(nrow = 2)) +
    theme(legend.position = 'bottom',
    plot.title = element_text(size = 11, hjust = 0))
}

green <- "#92c75a"; orange <- "#CB6F42FF"

p_supersynth <- ridge_plot(
  df_plot_all %>% filter(pipeline == 'SuperSynth on BOPS'),
  c("SuperSynth original" = 'steelblue1', "SuperSynth resize" = 'steelblue4'),
  title = "A | Adult pipeline on infant scans")

p_BIBSnet_adult <- ridge_plot(
  df_plot_all %>%
    filter(pipeline == 'BIBSnet on IBSR', group != 'resize') %>%
    mutate(group = forcats::fct_relevel(group, "SynthSeg", after = Inf)),
  c("BIBSnet original" = "plum", "BIBSnet resize" = 'plum4', "SynthSeg" = orange),
  title = "B | Infant pipeline on adult scans")

p_BIBSnet_infant <- ridge_plot(
  df_plot_all %>% filter(pipeline == 'BIBSnet on BOPS'),
  c("BIBSnet" = "plum", "SynthSeg resize+crop" = orange),
  title = "C | Dedicated infant pipeline")


p1 <- p_supersynth + p_BIBSnet_adult + p_BIBSnet_infant +
  plot_layout(nrow = 1, axes = 'collect_y', axis_titles = 'collect')     # region labels shown once, on the left

ggsave(p1, filename=paste0(outpath, 'pipeline_comparison_v2.png'), bg='white', width=10.5, height=5)

#files_siam_resize <- list.files(
#  "BIDS/derivatives/siam-resize",
#  recursive = TRUE,
#  pattern = "qc-labels\\.csv$",
#  full.names = TRUE
#)

#df_siam_resize <- map_dfr(files_siam_resize, \(file) {
#  read_csv(file, show_col_types = FALSE) %>%
#    mutate(
#      subject = str_extract(file, "sub-[^/]+"),
#      session = str_extract(file, "ses-[^/]+")
#    )
#})

#files_siam <- list.files(
#  "BIDS/derivatives/siam",
#  pattern = "qc-labels\\.csv$",
#  recursive = TRUE,
#  full.names = TRUE
#)

#df_siam <- map_dfr(files_siam, \(file) {
#  read_csv(file, show_col_types = FALSE) %>%
#    mutate(
#      subject = str_extract(file, "sub-[^/]+"),
#      session = str_extract(file, "ses-[^/]+")
#    )
#})


# files_mindboggle_resize <- list.files(
#   "~/Downloads/data/mindboggle/BIDS/derivatives/babyseg-resize",
#   pattern = "qc-labels\\.csv$",
#   recursive = TRUE,
#   full.names = TRUE
# )
# 
# df_mindboggle_resize <- map_dfr(files_mindboggle_resize, \(file) {
#   read_csv(file, show_col_types = FALSE) %>%
#     mutate(
#       subject = str_extract(file, "sub-[^/]+"),
#       session = str_extract(file, "ses-[^/]+")
#     )
# })
# 
# files_mindboggle <- list.files(
#   "~/Downloads/data/mindboggle/BIDS/derivatives/babyseg",
#   pattern = "qc-labels\\.csv$",
#   recursive = TRUE,
#   full.names = TRUE
# )
# 
# df_mindboggle <- map_dfr(files_mindboggle, \(file) {
#   read_csv(file, show_col_types = FALSE) %>%
#     mutate(
#       subject = str_extract(file, "sub-[^/]+"),
#       session = str_extract(file, "ses-[^/]+")
#     )
# })
# 
# files_mindboggle_SSr <- list.files(
#   "~/Downloads/data/mindboggle/BIDS/derivatives/synthseg-robust/",
#   pattern = "qc-labels\\.csv$",
#   recursive = TRUE,
#   full.names = TRUE
# )
# 
# df_mindboggle_SSr <- map_dfr(files_mindboggle_SSr, \(file) {
#   read_csv(file, show_col_types = FALSE) %>%
#     mutate(
#       subject = str_extract(file, "sub-[^/]+"),
#       session = str_extract(file, "ses-[^/]+")
#     )
# })
#
#df_compare_SIAM <- df_siam %>%
#  select(subject, session, name, dice) %>%
#  rename(dice_vanilla = dice) %>%
#  left_join(
#    df_siam_resize %>%
#      select(subject, session, name, dice) %>%
#      rename(dice_resize = dice),
#    by = c("subject", "session", "name")
#  )
#
# df_compare_mindboggle <- df_mindboggle %>%
#   select(subject, session, name, dice) %>%
#   rename(dice_vanilla = dice) %>%
#   left_join(
#     df_mindboggle_resize %>%
#       select(subject, session, name, dice) %>%
#       rename(dice_resize = dice),
#     by = c("subject", "session", "name")
#   ) %>%
#   left_join(
#     df_mindboggle_SSr %>%
#       select(subject, session, name, dice) %>%
#       rename(dice_SSr = dice),
#     by = c("subject", "session", "name")
#   )

# df_plot_SIAM <- df_compare_SIAM %>%
#   pivot_longer(
#     cols = c(dice_vanilla, dice_resize),
#     names_to = "group",
#     values_to = "dice"
#   ) %>%
#   mutate(
#     group = recode(
#       group,
#       dice_vanilla = "Vanilla",
#       dice_resize = "Resize"
#     )
#   )

# df_plot_mindboggle <- df_compare_mindboggle %>%
#   pivot_longer(
#     cols = c(dice_vanilla, dice_resize, dice_SSr),
#     names_to = "group",
#     values_to = "dice"
#   ) %>%
#   mutate(
#     group = recode(
#       group,
#       dice_vanilla = "Vanilla",
#       dice_resize = "Resize",
#       dice_SSr = "SynthSeg"
#     )
#   )
df_plot_SIAM$pipeline = 'SIAM'
