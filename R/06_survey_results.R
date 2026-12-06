# R/06_survey_results.R
# Shelter survey, Nov-Dec 2026: protection groups (NPO sheet) + municipalities.
# Produces aggregate tables and plain-language Japanese charts for the respondents' report.
#
# PRIVACY (read before changing anything)
#   - Input: data/private/survey_responses.xlsx (git-ignored). It holds organisation
#     names and e-mail addresses. Contact columns are dropped right after reading.
#   - Response-level data is written only to data/private/.
#   - output/survey2_*.csv and output/figures_survey/*.png contain counts only and are
#     safe to commit. Prefectures are reported only as regions (地方) so that a single
#     respondent cannot be identified. Free-text answers are never written to output/.
#
# Input : data/private/survey_responses.xlsx  (Google Sheets: ファイル > ダウンロード > .xlsx)
#         sheets: "NPO" (protection groups), "全国自治体" (municipalities)
#         data/processed/national_timeseries.csv, data/processed/municipal_r06.csv
# Output: data/private/survey2_clean_{npo,muni}.csv
#         output/survey2_tables.csv, output/survey2_headline.csv
#         output/figures_survey/*.png
# Run   : source("R/06_survey_results.R") from the project root

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(stringr); library(purrr)
  library(readxl); library(ggplot2); library(forcats); library(here)
})

IN  <- here("data/private/survey_responses.xlsx")
FIG <- here("output/figures_survey")
if (!file.exists(IN)) stop("data/private/survey_responses.xlsx がありません（スプレッドシートを .xlsx でダウンロードして置いてください）")
dir.create(FIG, recursive = TRUE, showWarnings = FALSE)

# ---- 0. Japanese font for charts (Mac: Hiragino, Linux: Noto) ------------------
jp_font <- local({
  cand <- c("Hiragino Sans", "Hiragino Kaku Gothic ProN", "Noto Sans CJK JP", "Noto Sans JP",
            "Yu Gothic", "Meiryo")
  have <- unique(systemfonts::system_fonts()$family)
  hit <- cand[cand %in% have]
  if (length(hit) == 0) { warning("日本語フォントが見つかりません。グラフの文字が化ける可能性があります"); "" } else hit[1]
})

# ---- 1. read & drop contacts ---------------------------------------------------
read_sheet <- function(sheet, n_expected) {
  d <- read_excel(IN, sheet = sheet, col_types = "text", .name_repair = "minimal")
  if (ncol(d) < n_expected) stop(sheet, "：列数が想定と違います（", ncol(d), "列）")
  names(d) <- paste0("q", seq_len(ncol(d)) - 1)        # q0 = timestamp, q1 = org type, ...
  d |> filter(if_any(everything(), \(x) !is.na(x) & str_trim(x) != "")) |>
    mutate(across(everything(), \(x) str_squish(coalesce(x, ""))))
}
npo  <- read_sheet("NPO", 33)        |> select(-q29, -q30, -q31) |> mutate(id = row_number())  # 連絡方法・団体名・メール
muni <- read_sheet("全国自治体", 25) |> select(-q23)             |> mutate(id = row_number())  # 団体名とメール

# ---- 2. helpers ---------------------------------------------------------------
split_multi <- function(x) str_split(x, "\\s*[,、]\\s*") |> map(\(v) v[v != ""])

region_of <- function(pref) {
  r <- list(
    "北海道・東北" = c("北海道", "青森県", "岩手県", "宮城県", "秋田県", "山形県", "福島県"),
    "関東"         = c("茨城県", "栃木県", "群馬県", "埼玉県", "千葉県", "東京都", "神奈川県"),
    "中部"         = c("新潟県", "富山県", "石川県", "福井県", "山梨県", "長野県", "岐阜県", "静岡県", "愛知県"),
    "近畿"         = c("三重県", "滋賀県", "京都府", "大阪府", "兵庫県", "奈良県", "和歌山県"),
    "中国・四国"   = c("鳥取県", "島根県", "岡山県", "広島県", "山口県", "徳島県", "香川県", "愛媛県", "高知県"),
    "九州・沖縄"   = c("福岡県", "佐賀県", "長崎県", "熊本県", "大分県", "宮崎県", "鹿児島県", "沖縄県"))
  out <- rep(NA_character_, length(pref))
  for (k in names(r)) out[pref %in% r[[k]]] <- k
  coalesce(out, "不明")
}

code_record <- function(v) case_when(
  str_detect(v, "^紙") ~ "紙のファイル・ノート",
  str_detect(v, "^(Excel|Ecel|表計算)|スプレッドシート|グーグルドライブ") ~ "Excel・スプレッドシート",
  str_detect(v, "SNS") ~ "SNSの投稿",
  str_detect(v, "LINE|チャット|メール") ~ "メール・LINE等",
  str_detect(v, "専用|データベース|FileMaker|キントーン|kintone|Access|Saas|ノーコード|システム|ポータル") ~ "専用ソフト・システム",
  str_detect(v, "記憶|ホワイトボード|カレンダー|口頭") ~ "担当者の記憶・口頭",
  str_detect(v, "記録していない") ~ "特に記録していない",
  TRUE ~ "その他")

code_task <- function(v) case_when(
  str_detect(v, "譲渡希望者") ~ "譲渡希望者とのやりとり",
  str_detect(v, "掲載|ホームページ|写真・プロフィール") ~ "募集サイト・SNSへの掲載",
  str_detect(v, "譲渡会") ~ "譲渡会の準備・運営",
  str_detect(v, "の情報の記録") ~ "動物の情報の記録・更新",
  str_detect(v, "通院|医療|健康状態") ~ "通院・医療記録の管理",
  str_detect(v, "会計") ~ "会計・寄付の管理",
  str_detect(v, "自治体・助成金|補助制度") ~ "自治体・助成金への報告書",
  str_detect(v, "寄付者") ~ "寄付者・会員向けの報告",
  str_detect(v, "預かり") ~ "預かりボランティアとの連絡",
  str_detect(v, "フォローアップ") ~ "譲渡後のフォローアップ",
  str_detect(v, "特になし|ありません") ~ "特になし",
  TRUE ~ "その他")

code_paid <- function(v) case_when(
  str_detect(v, "^特に") ~ "特になし",
  str_detect(v, "ホームページ|ドメイン|サーバー|ブログ") ~ "ホームページの運営",
  str_detect(v, "決済") ~ "寄付の決済サービス",
  str_detect(v, "会計|税理士") ~ "会計ソフト",
  str_detect(v, "Google|Microsoft") ~ "Google Workspace・Microsoft 365",
  str_detect(v, "里親募集サイト") ~ "里親募集サイトへの掲載",
  TRUE ~ "その他")

code_recruit <- function(v) case_when(
  str_detect(v, "^譲渡会$") ~ "譲渡会",
  str_detect(v, "SNS") ~ "SNS（Instagram・X等）",
  str_detect(v, "ホームページ|ブログ") ~ "自団体のホームページ・ブログ",
  str_detect(v, "ペットのおうち") ~ "ペットのおうち",
  str_detect(v, "ハグー|hugu") ~ "ハグー",
  str_detect(v, "OMUSUBI") ~ "OMUSUBI",
  str_detect(v, "アニマルドネーション") ~ "アニマルドネーション等",
  TRUE ~ "その他")

code_hard <- function(v) case_when(
  str_detect(v, "^病気") ~ "病気・障害がある",
  str_detect(v, "人馴れ") ~ "人馴れしていない",
  str_detect(v, "^高齢") ~ "高齢",
  str_detect(v, "成犬・成猫") ~ "子犬・子猫ではない",
  str_detect(v, "大型") ~ "大型（犬）",
  str_detect(v, "犬種・見た目") ~ "特定の犬種・見た目",
  str_detect(v, "噛|咬|攻撃|とびかか|吠え") ~ "噛む・攻撃性など（自由記述）",
  TRUE ~ "その他")

code_feature <- function(v) case_when(
  str_detect(v, "長く譲渡が決まらない") ~ "長く決まらない子を目立たせる仕組み",
  str_detect(v, "掲載文") ~ "募集文・SNS投稿の自動作成",
  str_detect(v, "報告書") ~ "報告書・活動報告の自動作成",
  str_detect(v, "進捗管理") ~ "問い合わせ〜譲渡までの進捗管理",
  str_detect(v, "預かりボランティア") ~ "預かりボランティアとの情報共有",
  str_detect(v, "日程調整") ~ "譲渡希望者との日程調整の自動化",
  str_detect(v, "^特になし") ~ "特になし",
  TRUE ~ "その他")

long_of <- function(d, col, coder) d |>
  select(id, value = all_of(col)) |>
  mutate(value = split_multi(value)) |> unnest(value) |>
  mutate(code = coder(value)) |> distinct(id, code)

# share of respondents (who answered the question) choosing each option
share_multi <- function(d, col, coder, group) {
  l <- long_of(d, col, coder)
  n_ans <- n_distinct(l$id)
  l |> count(code, name = "n") |> mutate(group = group, answered = n_ans, pct = n / answered)
}
share_single <- function(d, col, group, recode = identity) {
  d |> mutate(code = recode(.data[[col]])) |> filter(code != "") |>
    count(code, name = "n") |> mutate(group = group, answered = sum(n), pct = n / answered)
}

# ---- 3. clean single-choice answers --------------------------------------------
std_hours <- function(x) case_when(
  x %in% c("1時間未満", "1〜3時間", "3〜5時間", "5〜10時間", "10時間以上", "報告書は作っていない", "分からない") ~ x,
  x == "" ~ "",
  TRUE ~ "その他")
std_days <- function(x) case_when(
  str_detect(x, "^(数字で|正確に)") ~ "数字で把握している",
  str_starts(x, "おおよそ") ~ "おおよそ分かる",
  str_starts(x, "把握していない") ~ "把握していない",
  x == "" ~ "", TRUE ~ "その他")
std_hard <- function(x) case_when(
  str_starts(x, "記録をもとに") ~ "記録をもとに把握している",
  str_detect(x, "^(経験的|ある程度)") ~ "経験的には分かる",
  str_starts(x, "把握していない") ~ "把握していない",
  x == "" ~ "", TRUE ~ "その他")
std_decide <- function(x) case_when(
  str_starts(x, "自治体の手続き") | str_detect(x, "予算化") ~ "自治体の手続き（予算・契約）",
  str_detect(x, "所属長|組織の長|管理職") ~ "所属長・管理職",
  x %in% c("代表者", "理事会・役員会", "使う担当者") ~ x,
  x == "" ~ "", TRUE ~ "その他")
std_animals <- function(x) case_when(
  x %in% c("猫のみ", "犬と猫", "犬のみ") ~ x, x == "" ~ "", TRUE ~ "その他（犬猫以外も）")
std_orgtype <- function(x) case_when(
  x %in% c("任意団体・個人ボランティア", "NPO法人", "一般社団法人・公益法人") ~ x,
  x == "" ~ "", TRUE ~ "その他")
std_best <- function(x) case_when(
  x == "譲渡会" ~ "譲渡会",
  str_starts(x, "里親募集サイト") ~ "里親募集サイト",
  str_starts(x, "自団体") ~ "自団体のホームページ・ブログ",
  x == "SNS" ~ "SNS",
  str_starts(x, "口コミ") ~ "口コミ・紹介",
  x == "" ~ "", TRUE ~ "その他・複数")
std_wtp <- function(x) case_when(x == "" ~ "", TRUE ~ x)

npo <- npo |> mutate(region = region_of(q2), animals = std_animals(q3), org = std_orgtype(q1))
muni <- muni |> mutate(region = region_of(q2))

write_csv(npo |> select(-q0, -q16, -q22, -q32), here("data/private/survey2_clean_npo.csv"))   # free text excluded
write_csv(muni |> select(-q0, -q14, -q17, -q24), here("data/private/survey2_clean_muni.csv"))

# ---- 4. aggregate tables (safe to publish) --------------------------------------
NPO <- "保護団体"; MUN <- "自治体"
tables <- bind_rows(
  share_single(npo, "org", NPO) |> mutate(question = "団体の種類"),
  share_single(npo, "region", NPO) |> mutate(question = "地域"),
  share_single(muni, "region", MUN) |> mutate(question = "地域"),
  share_single(npo, "animals", NPO) |> mutate(question = "保護している動物"),
  share_multi(npo, "q14", code_task, NPO)  |> mutate(question = "時間がかかる事務作業"),
  share_multi(muni, "q12", code_task, MUN) |> mutate(question = "時間がかかる事務作業"),
  share_multi(npo, "q10", code_record, NPO) |> mutate(question = "動物の情報の記録方法"),
  share_multi(muni, "q8", code_record, MUN) |> mutate(question = "動物の情報の記録方法"),
  share_multi(npo, "q13", code_record, NPO) |> mutate(question = "譲渡の進み具合の管理方法"),
  share_multi(muni, "q11", code_record, MUN) |> mutate(question = "譲渡の進み具合の管理方法"),
  share_single(npo, "q15", NPO, std_hours) |> mutate(question = "報告書づくりの時間（先月）"),
  share_single(muni, "q13", MUN, std_hours) |> mutate(question = "報告書づくりの時間（先月）"),
  share_multi(npo, "q17", code_recruit, NPO) |> mutate(question = "里親募集に使っている方法"),
  share_single(npo, "q18", NPO, std_best) |> mutate(question = "一番譲渡が決まる方法"),
  share_single(npo, "q19", NPO, std_days) |> mutate(question = "譲渡までの平均日数を把握しているか"),
  share_single(muni, "q15", MUN, std_days) |> mutate(question = "譲渡までの平均日数を把握しているか"),
  share_single(npo, "q20", NPO, std_hard) |> mutate(question = "決まりにくい子の特徴を把握しているか"),
  share_single(muni, "q16", MUN, std_hard) |> mutate(question = "決まりにくい子の特徴を把握しているか"),
  share_multi(npo, "q21", code_hard, NPO) |> mutate(question = "決まりにくい子の特徴"),
  share_multi(npo, "q23", code_paid, NPO) |> mutate(question = "お金を払っているソフト・サービス"),
  share_multi(muni, "q18", code_paid, MUN) |> mutate(question = "お金を払っているソフト・サービス"),
  share_single(npo, "q24", NPO, std_decide) |> mutate(question = "新しいツールを決める人"),
  share_single(muni, "q19", MUN, std_decide) |> mutate(question = "新しいツールを決める人"),
  share_multi(npo, "q25", code_feature, NPO) |> mutate(question = "あれば使いたい機能"),
  share_single(npo, "q26", NPO, std_wtp) |> mutate(question = "月額いくらまで使えるか")
) |> relocate(question, group)
write_csv(tables, here("output/survey2_tables.csv"))

headline <- tibble(
  npo_responses = nrow(npo), muni_responses = nrow(muni),
  npo_emails_sent = 256L,                                  # number of groups e-mailed (outreach log)
  npo_response_rate = nrow(npo) / 256,
  npo_regions = n_distinct(npo$region), npo_prefectures = n_distinct(npo$q2[npo$q2 != ""]),
  muni_prefectures = n_distinct(muni$q2[muni$q2 != ""]),
  npo_interview_possible = sum(npo$q27 %in% c("はい", "時期によっては可能")),
  npo_want_results = sum(npo$q28 == "はい"),
  muni_want_results = sum(muni$q22 == "はい"))
write_csv(headline, here("output/survey2_headline.csv"))

# ---- 5. charts (plain Japanese, for non-specialist readers) ----------------------
COL <- c("保護団体" = "#2F7D6D", "自治体" = "#E0A458")
base_theme <- theme_minimal(base_family = jp_font, base_size = 13) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(colour = "grey35", size = 11),
        plot.caption = element_text(colour = "grey45", size = 9, hjust = 0),
        legend.position = "top", legend.title = element_blank(),
        axis.text.y = element_text(size = 12, colour = "grey15"))

save_fig <- function(p, name, h = 5) {
  ggsave(file.path(FIG, paste0(name, ".png")), p, width = 8, height = h, dpi = 200, bg = "white",
         device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png")
}

bar_one <- function(q, group, title, subtitle, top = 10, drop = c("その他", "特になし"), fill = COL[[group]],
                    order = NULL, h = NULL) {
  d <- tables |> filter(question == q, .data$group == !!group, !code %in% drop)
  d <- if (is.null(order)) d |> slice_max(n, n = top, with_ties = FALSE) |> mutate(code = fct_reorder(code, n))
       else d |> filter(code %in% order) |> mutate(code = factor(code, rev(order)))
  n_ans <- unique(tables$answered[tables$question == q & tables$group == group])
  p <- ggplot(d, aes(n, code)) +
    geom_col(fill = fill, width = 0.7) +
    geom_text(aes(label = paste0(n, "件")), hjust = -0.15, size = 4.2, family = jp_font) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(x = NULL, y = NULL, title = title, subtitle = subtitle,
         caption = sprintf("この質問に答えた%s：%d件", group, n_ans)) +
    base_theme + theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())
  save_fig(p, paste0(q, "_", group), h %||% (1.2 + 0.45 * nrow(d)))
  invisible(p)
}

bar_compare <- function(q, title, subtitle, top = 8, drop = c("その他", "特になし"), order = NULL) {
  d <- tables |> filter(question == q, !code %in% drop)
  keep <- if (is.null(order)) d |> group_by(code) |> summarise(m = max(pct)) |> slice_max(m, n = top, with_ties = FALSE) |>
    arrange(m) |> pull(code) else rev(order)
  d <- d |> filter(code %in% keep) |> mutate(code = factor(code, keep),
                                             group = factor(group, c("自治体", "保護団体")))
  ns <- tables |> filter(question == q) |> distinct(group, answered)
  p <- ggplot(d, aes(pct, code, fill = group)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    geom_text(aes(label = scales::percent(pct, 1)), position = position_dodge(width = 0.75),
              hjust = -0.15, size = 3.6, family = jp_font) +
    scale_fill_manual(values = COL, breaks = c("保護団体", "自治体")) +
    scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.15))) +
    labs(x = NULL, y = NULL, title = title, subtitle = subtitle,
         caption = paste0("割合＝その質問に答えた回答者のうち、選んだ人の割合（",
                          paste0(ns$group, " ", ns$answered, "件", collapse = "、"), "）")) +
    base_theme + theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())
  save_fig(p, paste0(q, "_比較"), 1.4 + 0.6 * length(keep))
  invisible(p)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

bar_one("保護している動物", NPO, "保護している動物", "保護団体の多くは猫を保護しています",
        drop = character(0), order = c("猫のみ", "犬と猫", "犬のみ", "その他（犬猫以外も）"))
bar_one("団体の種類", NPO, "回答した保護団体の種類", "任意団体・個人ボランティアが最も多い", drop = character(0),
        order = c("任意団体・個人ボランティア", "NPO法人", "一般社団法人・公益法人", "その他"))
bar_compare("時間がかかる事務作業", "時間がかかっている事務作業",
            "保護団体・自治体ともに「譲渡希望者とのやりとり」が1位（最大3つまで選択）")
bar_compare("動物の情報の記録方法", "動物の情報を何で記録しているか", "紙とExcelが中心（複数選択）",
            drop = c("その他", "特に記録していない"))
bar_compare("譲渡の進み具合の管理方法", "譲渡の進み具合をどう管理しているか",
            "保護団体はメール・LINEの履歴、自治体は紙が中心（複数選択）")
bar_compare("報告書づくりの時間（先月）", "報告書づくりにかかった時間（先月）",
            "保護団体は「10時間以上」が最も多い", drop = character(0),
            order = c("10時間以上", "5〜10時間", "3〜5時間", "1〜3時間", "1時間未満", "報告書は作っていない", "分からない"))
bar_one("里親募集に使っている方法", NPO, "里親募集に使っている方法", "譲渡会とSNSがほぼ全団体で使われています（複数選択）",
        drop = "その他")
bar_one("一番譲渡が決まる方法", NPO, "実際に一番譲渡が決まっている方法", "譲渡会が圧倒的",
        drop = character(0), order = c("譲渡会", "里親募集サイト", "自団体のホームページ・ブログ", "SNS", "口コミ・紹介", "その他・複数"))
bar_one("決まりにくい子の特徴", NPO, "譲渡が決まりにくい子の特徴", "病気・障害、人馴れしていない、高齢が上位（複数選択）",
        drop = "その他")
bar_one("あれば使いたい機能", NPO, "こんな支援があれば使いたい", "「長く決まらない子を目立たせる仕組み」が最多（複数選択）",
        drop = c("その他", "特になし"))
bar_one("月額いくらまで使えるか", NPO, "譲渡を支援するサービスに、月額いくらまで払えるか",
        "「無料でないと難しい」が約半数", drop = character(0),
        order = c("無料でないと難しい", "〜500円", "〜1,000円", "〜3,000円", "3,000円以上でも内容次第", "分からない"))
bar_compare("新しいツールを決める人", "新しいツールを使い始めるとき、誰が決めるか",
            "保護団体は代表者が、自治体は予算・契約の手続きで決める", drop = character(0))

# ---- 6. public-data charts for the same report ------------------------------------
nat <- read_csv(here("data/processed/national_timeseries.csv"), show_col_types = FALSE) |>
  filter(species %in% c("dog", "cat")) |>
  mutate(species = recode(species, dog = "犬", cat = "猫"))
p <- ggplot(nat, aes(fiscal_year, euthanized / 1000, colour = species)) +
  geom_line(linewidth = 1.3) + geom_point(size = 1.8) +
  geom_text(data = nat |> filter(fiscal_year == max(fiscal_year)) |>
              mutate(y = ifelse(species == "猫", 32, 9)),   # keep the two end labels apart
            aes(y = y, label = paste0(species, "：", scales::comma(euthanized), "頭")),
            hjust = -0.05, size = 4, family = jp_font, show.legend = FALSE) +
  geom_text(data = nat |> filter(fiscal_year == 2006),
            aes(y = euthanized / 1000 + 14, label = species), size = 4.5, family = jp_font,
            fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = c("犬" = "#E0A458", "猫" = "#2F7D6D")) +
  scale_x_continuous(breaks = seq(2004, 2024, 4), labels = \(x) paste0(x, "年度"),
                     expand = expansion(mult = c(0.02, 0.18))) +
  labs(x = NULL, y = "殺処分数（千頭）", title = "全国の犬・猫の殺処分数（2004〜2024年度）",
       subtitle = "20年でどちらも大きく減りました",
       caption = "出典：環境省「犬・猫の引取り及び負傷動物等の収容並びに処分の状況」") +
  base_theme + theme(panel.grid.major.y = element_line(colour = "grey90"), legend.position = "none")
save_fig(p, "公開データ_殺処分数の推移", 4.8)

m24 <- read_csv(here("data/processed/municipal_r06.csv"), show_col_types = FALSE) |>
  group_by(species) |>
  summarise(`① 譲渡に適さない（病気・攻撃性など）` = sum(euthanized_1, na.rm = TRUE),
            `② それ以外（譲渡先がない・収容の限界など）` = sum(euthanized_2, na.rm = TRUE),
            `③ 引取り後に死亡` = sum(euthanized_3, na.rm = TRUE)) |>
  pivot_longer(-species, names_to = "category", values_to = "n") |>
  mutate(species = recode(species, dog = "犬", cat = "猫")) |>
  group_by(species) |> mutate(pct = n / sum(n)) |> ungroup()
p <- ggplot(m24, aes(pct, species, fill = category)) +
  geom_col(width = 0.6, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(pct > 0.06, paste0(scales::percent(pct, 1), "\n", scales::comma(n), "頭"), "")),
            position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.6, colour = "white",
            family = jp_font, lineheight = 0.9) +
  scale_fill_manual(values = c("#B8574A", "#E0A458", "grey60")) +
  scale_x_continuous(labels = scales::percent) +
  guides(fill = guide_legend(ncol = 1)) +
  labs(x = NULL, y = NULL, title = "殺処分の内訳（2024年度）",
       subtitle = "犬は約4分の3が「譲渡に適さない」と判断された子。猫は約3分の1が引取り後に死亡（その約8割が子猫）",
       caption = "出典：環境省（都道府県・指定都市・中核市別の集計を合計）") +
  base_theme
save_fig(p, "公開データ_殺処分の内訳", 4.6)

message(sprintf("OK: 保護団体 %d件・自治体 %d件 → output/survey2_tables.csv、図 %d枚（output/figures_survey/）",
                nrow(npo), nrow(muni), length(list.files(FIG, pattern = "png$"))))
