# rtdown.molit

> 국토교통부 부동산 실거래가(아파트 / 연립다세대 / 단독·다가구 / 오피스텔)
> 인터랙티브 다운로더

`rtdown.molit` 패키지는 **하나의 5단계 인터랙티브 흐름**으로 4가지 부동산
유형의 매매·전월세 실거래 자료를 다운로드합니다.

> **참고**: 패키지명과 GitHub 리포지토리 이름은 모두 `rtdown.molit` 입니다.
> 8개 API 는 공공데이터포털에서 **각각 따로 활용신청**해야 합니다.

## 4가지 명령

| 함수 | 부동산 유형 | 매매 엔드포인트 | 전월세 엔드포인트 |
| --- | --- | --- | --- |
| `rtdown_apt()` | 아파트 | `RTMSDataSvcAptTrade` | `RTMSDataSvcAptRent` |
| `rtdown_RH()` | 연립다세대 | `RTMSDataSvcRHTrade2` | `RTMSDataSvcRHRent` |
| `rtdown_SH()` | 단독 / 다가구 | `RTMSDataSvcSHTrade` | `RTMSDataSvcSHRent` |
| `rtdown_O()` | 오피스텔 | `RTMSDataSvcOffiTrade` | `RTMSDataSvcOffiRent` |

네 함수 모두 동일한 인자와 동일한 5단계 흐름을 가지며, `property_type`
컬럼만 결과 tibble 에서 차이가 납니다.

## 인터랙티브 5단계 흐름

각 함수를 실행하면 다음 다섯 단계를 차례로 묻습니다:

1. **자료 유형** — 매매 또는 전월세
2. **시·도** — 17개 시도 중 하나
3. **시·군·구** — 해당 시도 산하 \(전체\) 또는 하나의 시군구
4. **시작 연월** — `YYYYMM` 6자리 숫자 (예: `202501`)
5. **종료 연월** — `YYYYMM` 6자리 숫자 (예: `202604`)
6. **(다운로드 후) 건축물대장** — "건축물대장 정보를 불러올까요?"
   아니오면 그대로 끝, 예면 건축물대장을 붙임 (단독/다가구는 묻지 않음,
   아래 참고)

다섯 입력이 끝나면 자동으로 시군구 × 월을 순차 호출하여 모든 거래를 하나의
`tibble` 로 반환합니다.

## 설치

```r
# install.packages("devtools")
devtools::install_github("derickspark/rtdown.molit")
library(rtdown.molit)
```

## 빠른 시작

```r
# 1) MOLIT 인증키 등록 (세션 단위)
rtdown_set_molit_key("MY_PUBLIC_DATA_PORTAL_KEY")

# 2) 부동산 유형별 인터랙티브 실행
df_apt  <- rtdown_apt()    # 아파트 메뉴 시작
df_rh   <- rtdown_RH()     # 연립다세대
df_sh   <- rtdown_SH()     # 단독/다가구
df_offi <- rtdown_O()      # 오피스텔
```

다운로드가 시작되면 현재 호출 중인 위치/월과 함께 누적 경과 시간 / 남은
예상 시간 / 전체 예상 시간이 한 줄에 갱신됩니다:

```
ℹ MOLIT 아파트 매매 API · 시군구 25개 × 기간 16개월 = 총 400회 호출
[42/400] 강남구 (11680) · 202504  │ 경과 1m 12s │ 남은 ~10m 18s │ 총 ~11m 30s
```

영속화하려면 `~/.Renviron` 에 `RTDOWN_MOLIT_KEY=...` 줄을 추가합니다
(`usethis::edit_r_environ()` 추천).

## 건축물대장 붙이기

아파트·연립다세대·오피스텔은 다운로드가 끝나면 마지막에 이렇게 묻습니다.

```
── 건축물대장 ──
건축물대장 정보를 불러올까요? (총괄표제부 · 서로 다른 주소 132개 → 약 132회 호출) (y/N):
```

* **아니오 (Enter 또는 n)** — 실거래가 결과를 그대로 돌려주고 끝납니다.
* **예 (y)** — 각 거래의 주소 (시군구 + 읍면동 + 지번) 로 건축물대장을
  조회해 거래 행 옆에 붙입니다. 같은 주소는 한 번만 조회합니다.

붙이는 대장 종류는 부동산 유형마다 다릅니다.

| 함수 | 유형 | 붙이는 대장 |
| --- | --- | --- |
| `rtdown_apt()` | 아파트 | **총괄표제부** (단지 전체 한 줄) |
| `rtdown_RH()` | 연립다세대 | **표제부** (여러 동이면 총괄표제부) |
| `rtdown_O()` | 오피스텔 | **표제부** (여러 동이면 총괄표제부) |
| `rtdown_SH()` | 단독/다가구 | 묻지 않음 — API 가 지번을 가려서 (`1**`) 줌 |

준비물:

```r
devtools::install_github("derickspark/BRHub.molit")
```

공공데이터포털에서 **건축HUB_건축물대장정보 서비스** 활용신청도 되어
있어야 합니다 (실거래가와 같은 키를 씁니다).

붙은 뒤에는 `bldrgst_address` (조회에 쓴 주소), 대장 열 (`bld_nm`,
`hhld_cnt`, `tot_area`, `arch_area`, `main_purps_cd_nm`, …), 상태 열
(`brhub_status`, `brhub_message`, `brhub_n`) 이 추가됩니다.

알아 둘 점:

* **거래 한 건은 항상 한 행으로 남습니다.** 표제부는 건물 한 동마다 한
  줄이라 그대로 붙이면 여러 동짜리 필지에서 거래 행이 동 수만큼 늘어납니다
  (실거래가 자료에 동 정보가 없어 어느 동인지 가릴 수 없음). 그래서
  **표제부가 여러 건인 필지는 총괄표제부 한 줄로 바꿔 붙입니다.**
  총괄표제부가 없는 필지는 연면적이 가장 큰 표제부 한 건만 남기고
  `brhub_message` 에 표시합니다.
  - `regstr_kind_cd_nm` — 붙은 대장 종류 (`표제부` / `일반건축물` /
    `총괄표제부`)
  - `bldrgst_n_title` — 그 필지의 표제부 건수
  - 예전처럼 동마다 한 줄로 받으려면
    `rtdown_add_bldrgst(df, multi_recap = FALSE)`
* **아파트의 총괄표제부는 건물이 여러 동인 필지에만 있습니다.** 한 동짜리
  아파트는 `brhub_status` 가 `no_data` 로 남습니다.
* 주소 하나당 1회 이상 호출하므로, 기간·지역이 넓으면 건축물대장 일일
  한도 (보통 10,000회) 를 넘을 수 있습니다. 질문에 예상 횟수가 나옵니다.

스크립트에서는 묻지 않게 인자로 정합니다.

```r
df <- rtdown_apt(..., bldrgst = TRUE)                         # 묻지 않고 붙임
df <- rtdown_apt(..., bldrgst = TRUE, bldrgst_type = "title") # 종류 바꾸기
df <- rtdown_RH(..., bldrgst = FALSE)                         # 묻지 않음

out <- rtdown_add_bldrgst(df)        # 이미 받은 자료에 나중에 붙이기
```

## 오류가 날 때

네트워크나 서버의 일시적인 문제는 패키지가 알아서 다시 시도합니다
(호출당 최대 2번, 2초·5초 간격; `retries` 인자로 조정).

| 메시지 | 뜻 | 조치 |
| --- | --- | --- |
| `네트워크 오류 — 인터넷/DNS 연결을 확인하세요: Could not resolve host ...` | 내 컴퓨터가 서버 주소를 찾지 못함 (와이파이 끊김, 절전 복귀, VPN·DNS 문제) | 인터넷 연결 확인 후 `rtdown_retry_failed()` |
| `MOLIT HTTP 403 [...] — 서버가 XML 이 아닌 응답을 보냈습니다` | 포털 관문의 일시 차단·과부하·점검 | 잠시 뒤 `rtdown_retry_failed()` |
| `HTTP 403, 코드=30` | 키가 틀렸거나 해당 API 활용신청이 안 됨 | 공공데이터포털 마이페이지 확인 |
| `코드=22` | 일일 호출 한도 초과 | 다음 날 다시 |
| `코드=04` | 국토부 서버 오류 (포털 정기점검 때 자주 발생) | 포털 공지 확인 후 나중에 |

실패한 (시군구, 월) 은 결과에 기록되므로, 전체를 다시 받지 않고 실패분만
다시 받을 수 있습니다.

```r
df <- rtdown_SH(type = "trade", sido_code = "41", sigungu = "양평군",
                ymd_from = "202401", ymd_to = "202512")
length(attr(df, "failed"))      # 실패한 호출 수
df <- rtdown_retry_failed(df)   # 실패분만 다시 받아 합치기
```

## 비대화형 모드

스크립트나 테스트에서 쓸 때는 모든 인자를 직접 전달하면 메뉴를 거치지 않고
바로 실행됩니다. 함수만 다르고 인자 형식은 동일합니다:

```r
df <- rtdown_apt(
  type      = "trade",        # 또는 "rent"
  sido_code = "11",           # 서울특별시
  sigungu   = "강남구",       # 또는 "all" (시도 전체)
  ymd_from  = "202501",
  ymd_to    = "202604",
  confirm   = FALSE
)

df <- rtdown_RH(type = "rent", lawd_cd = "11680",
                ymd_from = "202501", ymd_to = "202604")

df <- rtdown_O(type = "trade", sido_code = "11", sigungu = "all",
               ymd_from = "202501", ymd_to = "202604")
```

## 반환 컬럼

| 컬럼 | 설명 |
| --- | --- |
| `lawd_cd` | 5자리 시군구 코드 |
| `sigungu_nm` | 시군구 한글명 |
| `deal_ymd` | 호출 대상 연월 (YYYYMM) |
| `data_type` | `"trade"` 또는 `"rent"` |
| `property_type` | `"apt"` / `"rh"` / `"sh"` / `"offi"` |
| `apt_nm` / `mhouse_nm` / `house_type` / `offi_nm` | 부동산 유형별 단지·유형 (해당 없는 항목은 NA/빈값) |
| `floor`, `exclu_use_ar`, `land_ar`, `plottage_ar`, `total_floor_ar` | 면적·층 (`land_ar` = 연립다세대 대지권면적) |
| `deal_year/month/day`, `deal_date` | 계약일 |
| `deal_amount_manwon`, `deal_amount_won`, `price_per_m2_won` | (매매) |
| `deposit_manwon`, `monthly_rent_manwon`, `deposit_won`, … | (전월세) |
| `full_address`, `full_address_road` | 지번/도로명 주소 |

같은 오류로 5회 연속 실패하면 남은 호출을 자동으로 중단합니다
(`max_consecutive_fail` 로 조정, `0` = 끄기; 중단 여부는
`attr(df, "aborted")`).

`attr(df, "failed")` 에 실패한 (property, 시군구, 월, 에러) 기록이 list 로
첨부됩니다.

## 보조 함수

```r
rtdown_lawd_codes()           # 전체 법정동 tibble
rtdown_sido_table()           # 17개 시·도 코드/이름
rtdown_sigungu_table("11")    # 시도별 시군구 (서울 = "11")
rtdown_set_molit_key("...")   # MOLIT 키 설정
rtdown_get_molit_key()        # 현재 키 조회
```

## 의존성

`httr2`, `xml2`, `tibble`, `cli` (Imports)
`BRHub.molit`, `testthat`, `withr` (Suggests)

## 테스트

```r
devtools::test()
```

## 라이선스

MIT © 2026 Derick S. Park
