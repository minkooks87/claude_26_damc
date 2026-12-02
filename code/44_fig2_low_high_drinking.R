# 44_fig2_low_high_drinking.R — 연구보고서 Figure 2(홍조 이력별 고음주의 고요산혈증 오즈비)를 '저음주/고음주' 표기로 다시 그린다
# 배경(2026-12-02): 연구보고서 3부의 Figure 2 그림은 조원이 만든 그림으로 '적정 음주 이내/초과' 표기가 그림 안에 들어 있다.
#                   표기를 저음주/고음주로 바꾸라는 요청에 따라 같은 배치로 다시 그린다. 수치는 결과 파일에서 읽는다(손으로 옮기지 않음).
# 입력: output/final_analysis/11_effects_by_flush.csv (code/final_analysis.R 결과, 주분석 = Model 3)
# 출력: output/최종발표/fig2_홍조이력별_고음주_OR_저고음주표기.png (2000 x 1150 px, 원래 그림과 같은 크기)
# 실행: Rscript --vanilla code/44_fig2_low_high_drinking.R
# 생성형 AI(Claude) 도움으로 작성, 조원 검토 필요.
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
eff <- fread("output/final_analysis/11_effects_by_flush.csv", encoding = "UTF-8")
e <- eff[분석 == "주분석" & 음주 == "고음주" & 결과 == "고요산혈증(OR)"]
stopifnot(nrow(e) == 6)
flush_lv <- c("비홍조", "홍조 소실", "지속 홍조")
# 세로 위치: 남성 머리글 9, 군 8·7·6 / 여성 머리글 4, 군 3·2·1 (원래 그림과 같은 배치)
e[, y := fifelse(성별 == "남자", 8, 3) - (match(홍조이력, flush_lv) - 1)]
e[, 미해석 := grepl("10명", 비고)]
e[, 유의 := !미해석 & (CI하한 > 1 | CI상한 < 1)]
f2 <- function(x) formatC(x, format = "f", digits = 2)
e[, 라벨 := fifelse(미해석, "† 사례가 적어 해석하지 않음", paste0(f2(추정치), " (", f2(CI하한), "–", f2(CI상한), ")", fifelse(유의, " *", "")))]
e[, 색 := fifelse(미해석, "grey60", fifelse(성별 == "남자", "#1F5AA6", "#C0392B"))]
XMIN <- 0.5; XMAX <- 8
e[, 상한표시 := pmin(CI상한, XMAX * 1.12)]; e[, 하한표시 := pmax(CI하한, XMIN)]
n_m <- 5110; n_f <- 4966   # 최종 분석 인원(02a_participant_flow.csv 마지막 단계와 같음)
flow <- fread("output/final_analysis/02a_participant_flow.csv", encoding = "UTF-8")
windowsFonts(Malgun = windowsFont("Malgun Gothic")); fam <- "Malgun"
lab_x <- 0.33; val_x <- 11.5
g <- ggplot(e) +
  geom_vline(xintercept = c(0.5, 2, 4, 8), colour = "grey92", linewidth = 0.4) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey35", linewidth = 0.5) +
  geom_segment(data = e[미해석 == FALSE], aes(x = 하한표시, xend = 상한표시, y = y, yend = y, colour = 색), linewidth = 0.9) +
  geom_segment(data = e[미해석 == TRUE], aes(x = 하한표시, xend = 상한표시, y = y, yend = y), colour = "grey60", linewidth = 0.9,
               arrow = arrow(length = unit(0.12, "inches"), type = "open")) +
  geom_point(data = e[미해석 == FALSE], aes(x = 추정치, y = y, fill = 색, colour = 색), shape = 22, size = 4.2) +
  geom_point(data = e[미해석 == TRUE], aes(x = 추정치, y = y), shape = 21, size = 4, fill = "white", colour = "grey60", stroke = 0.9) +
  scale_colour_identity() + scale_fill_identity() +
  # 왼쪽 이름표
  annotate("text", x = lab_x, y = c(9, 4), label = c(paste0("남성 (n = ", format(n_m, big.mark = ","), ")"), paste0("여성 (n = ", format(n_f, big.mark = ","), ")")),
           hjust = 1, family = fam, fontface = "bold", size = 6.2) +
  geom_text(aes(x = lab_x * 0.97, y = y, label = 홍조이력), hjust = 1, family = fam, size = 5.6) +
  # 오른쪽 수치
  annotate("text", x = val_x, y = 9, label = "OR (95% CI)", hjust = 0, family = fam, fontface = "bold", size = 5.6) +
  geom_text(aes(x = val_x, y = y, label = 라벨, colour = fifelse(미해석, "grey45", "black"), fontface = fifelse(유의, "bold", "plain")),
            hjust = 0, family = fam, size = 5.2) +
  annotate("text", x = 1, y = 9.55, label = "대조군: 저음주 (OR = 1)", hjust = 0.18, family = fam, colour = "grey40", size = 4.6) +
  scale_x_log10(breaks = c(0.5, 1, 2, 4, 8), labels = c("0.5", "1", "2", "4", "8")) +
  scale_y_continuous(limits = c(0.4, 9.8), breaks = NULL) +
  coord_cartesian(xlim = c(XMIN, XMAX), clip = "off") +
  labs(x = "저음주(대조군) 대비 고음주(실험군)의 고요산혈증 오즈비", y = NULL,
       caption = "* 95% CI가 1을 포함하지 않음(통계적으로 유의)     † 사례 10명 미만") +
  theme_void(base_family = fam) +
  theme(axis.text.x = element_text(size = 15, margin = margin(t = 4)), axis.ticks.x = element_line(colour = "black"),
        axis.ticks.length.x = unit(0.12, "inches"), axis.line.x = element_line(colour = "black"),
        axis.title.x = element_text(size = 16, margin = margin(t = 14)),
        plot.caption = element_text(hjust = 0.5, colour = "grey30", size = 12, margin = margin(t = 8)),
        plot.margin = margin(t = 12, r = 250, b = 10, l = 235))
out <- "output/최종발표/fig2_홍조이력별_고음주_OR_저고음주표기.png"
ggsave(out, g, width = 10, height = 5.75, dpi = 200, bg = "white")
cat("저장:", out, "\n"); print(e[, .(성별, 홍조이력, 추정치, CI하한, CI상한, 라벨)])
