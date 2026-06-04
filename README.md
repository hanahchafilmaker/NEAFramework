# NEAFramework

**Narrative Evasion Assessment Framework** — 한국 SF 영화 G·N·C 루브릭 기반 서사 정량 분석 패키지 (v2)

## 구조

```
NEAFramework/
├── DESCRIPTION
├── NAMESPACE
├── run.R                      # 전체 파이프라인 엔트리
├── R/
│   ├── 01_data.R              # raw_scores(), core7_scores()
│   ├── 02_indices.R           # compute_indices(), add_period(), prepare_data()
│   ├── 03_rubric_plots.R      # 그림 3-1 ~ 3-4 (루브릭 타일)
│   ├── 04_analysis_plots.R    # 그림 3-5 ~ 3-8, 5-1 ~ 5-8, 6-1 ~ 6-4
│   ├── 05_models.R            # run_kmeans(), run_ward()
│   ├── 06_tables.R            # table_ward_cluster(), print_*()
│   ├── utils_theme.R          # theme_bw_print(), PERIOD_* 상수, setup_font()
│   └── utils_fonts.R          # .onLoad(), get_base_font()
├── data/raw/                  # 원시 데이터 (필요 시)
├── output/
│   ├── figures/               # PNG 출력 (gitignore)
│   └── tables/                # CSV 출력 (gitignore)
├── inst/extdata/
├── man/
├── tests/testthat/
│   └── test-indices.R
└── renv.lock
```

## 지수 공식

| 기호 | 공식 | 설명 |
|------|------|------|
| S    | `0.2 × G × (N + C) / 2` | 종합 전복성 지수 |
| AI   | `G × (10 − (N + C)) / 10` | 단절 지수 |
| ψ    | `(AI − S) / √(AI² + S²)` | 질서 매개변수 |

## 실행

```r
# 개발 모드
devtools::load_all(".")
run_pipeline()

# 또는 직접 실행
Rscript run.R
```

## 테스트

```r
devtools::test()
```

## 주요 변경사항 (v2 — Appendix A 루브릭 재평가)

| 작품 | G 이전 | G v2 |
|------|--------|-------|
| 용가리(1999) | 1 | 2 |
| 지구를 지켜라 | 5 | 4 |
| 괴물 | 5 | 4 |
| 싸이보그지만 괜찮아 | 4 | 3 |
| 조작된 도시 | 3 | 2 |
| 정이 | 1 | 2 |
| 더 문 | 3 | 4 |
| 대홍수 | 2 | 3 |

C축은 1~5점 체계 (0점 없음, Appendix A 기준).
