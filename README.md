# AI_RISK_INDEX — AI의 종업원 대체 가능성 평가 모델

2025년 2학기 비즈니스애널리틱스 A팀 프로젝트.

O*NET 직무 특성 데이터(Abilities, Skills, Knowledge, Work Context, Education 등)와 Frey & Osborne 방식의 자동화 확률(automation probability)을 결합하여 직무별 AI 대체 위험을 분석하고, 이를 기업 HR 전략(재배치·재교육·인력 감축)에 적용한다.

## 분석 흐름

1. **데이터 재선정** — 처음 사용한 Kaggle 데이터셋(AI Impact on Job Market 2024–2030)은 Automation Risk와 변수 간 상관이 거의 없어(최대 약 0.01) 폐기. Frey et al. 방식의 자동화 확률 데이터를 O*NET과 SOC 코드로 join하여 사용(약 600–700개 직무, 상관 최대 약 0.7).
2. **전처리·join** — O*NET 항목별로 중요도(IM)를 SOC 코드 단위로 집계하고 하위 그룹 지표로 묶은 뒤 자동화 확률과 결합.
3. **상관분석·회귀** — 직무 특성 변수와 자동화 확률 간 Pearson 상관, 회귀 모델.
4. **k-means 군집화 (K=3, elbow method)** — 연평균 임금(BLS)과 자동화 위험 기준.
   - Cluster 1: 고위험·저임금 (정형화된 운영/집행/유지보수 직무)
   - Cluster 2: 저위험·고임금 (고학력·라이선스·전략 직무)
   - Cluster 3: 저위험·저~중임금 (대인 상호작용 중심 실무·관리 직무)
   - 요구 역량 수준은 C1 < C3 < C2 → C1 직무는 역량 격차가 작은 C3 직무로 재배치하는 전략을 제안.
5. **Growth Risk Index** — BLS Employment Projections(2024→2034)와 CES 고용 통계로 실제 고용 성장/감소 위험을 산출하고, 자동화 위험과 함께 dual risk matrix로 비교.
6. **적용 사례: CVS Health** — 홈페이지 공개 직무 목록을 O*NET과 직무명 기준으로 join하고 클러스터를 배정. 부서별 C1→C3 재배치 및 인력 감축 시나리오 수립. 비교 대안으로 Kroger 검토.

## 폴더 구조

```
.
├── analysis/
│   ├── 00_onet_preprocessing/      O*NET 원자료 전처리, 데이터 merge, 초기 회귀 (하위 폴더에 원자료 포함)
│   ├── 01_join_correlation/        O*NET 항목별 join 스크립트, Pearson 상관분석
│   ├── 02_clustering/              k-means 군집화(AMEAN_Probability.R), 이상치 capping
│   ├── 03_regression_v1/           1차 회귀 모델
│   └── 04_cvs_risk_comparison/     고용 데이터 결합, Growth Risk Index, CVS 직무 클러스터 배정
├── data/
│   ├── raw/                        O*NET 원자료(db_30_0_excel), BLS 임금, 주별 자동화 확률 등
│   ├── processed/                  join·가공 결과 (Final_Joined_Output*.csv 등)
│   └── archives/                   원본 압축 파일 (.zip)
├── docs/
│   ├── 01_기획/                    주제 제안서, 프로젝트 계획서, 자료조사, 회의 정리, 가이드
│   ├── 02_분석결과/                클러스터 분석, Salary+Probability, C1–C3 재교육 추천
│   └── 03_발표/                    발표 대본, 타깃(CVS/Kroger) 전략 논거, 발표 후기
├── figures/                        elbow, 상관, 클러스터 그래프
└── .RData, .Rhistory               R 작업 공간
```

## 실행 방법

R(4.x)에서 실행한다. 주요 패키지: `readxl`, `writexl`, `readr`, `dplyr`, `tidyr`, `ggplot2`.

```r
install.packages(c("readxl", "writexl", "readr", "dplyr", "tidyr", "ggplot2"))
```

주의: 스크립트는 원래 모든 파일이 한 폴더에 있는 상태에서 작성되었고, 일부는 `setwd("C:/Users/user/Desktop/project2...")` 절대 경로를 사용한다. 다시 실행하려면 다음 중 하나를 하라.

- `setwd()` 줄을 자신의 경로로 바꾸고, 읽는 파일 경로를 `data/raw/` 또는 `data/processed/` 기준으로 수정한다.
- `analysis/00_onet_preprocessing`, `03_regression_v1`, `04_cvs_risk_comparison`은 필요한 데이터가 같은 폴더에 있으므로 해당 폴더를 작업 디렉터리로 지정하면 된다.

## 데이터 출처

- O*NET 30.0 Database — https://www.onetcenter.org/database.html
- Frey & Osborne (2017), *The future of employment* 기반 직무별 자동화 확률 (주별 자동화 데이터, Kaggle)
- U.S. Bureau of Labor Statistics — Occupational Employment and Wage Statistics, Employment Projections, CES
- AI Impact on Job Market: 2024–2030 (Kaggle, 초기 검토용)
- CVS Health 채용 페이지 직무 목록
