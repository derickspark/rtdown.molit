# rtdown.molit 0.5.0

* **일시적 오류 자동 재시도** — 네트워크 끊김·DNS 실패
  (`Could not resolve host: apis.data.go.kr`)·타임아웃, HTTP 429/5xx,
  XML 이 아닌 응답 (관문의 일시 차단·과부하 때 나오는 `HTTP 403` 등),
  제공기관 서버 오류 (코드 01/04/05) 는 2초·5초 쉬었다가 호출당 최대 2번
  다시 시도한다. 인증 오류처럼 다시 해도 같은 오류는 재시도하지 않는다.
  `retries` 인자로 조정 (`0` = 끄기).
* **`rtdown_retry_failed()` 추가** — 그래도 실패한 (시군구, 월) 만 나중에
  다시 받아 원래 결과에 합친다. 전체를 처음부터 다시 받을 필요가 없다.
* **오류 메시지 개선** — 네트워크 오류는 "네트워크 오류 — 인터넷/DNS 연결을
  확인하세요: ..." 로, XML 이 아닌 응답은 서버가 보낸 내용 앞부분과 함께
  표시한다 (이전에는 `MOLIT HTTP 403` 만 나와 원인을 알 수 없었다).
* **구가 있는 시의 시 코드 제외** — 수원시 (41110), 부천시 (41190), 화성시
  (41590) 등 13개 시 코드는 실거래가 API 가 항상 0건을 준다 (자료는
  과거분까지 구 코드에 있음을 실제 호출로 확인). 시군구 메뉴와 "전체"
  에서 빼서 헛호출을 없앴다 (경기도 55 → 47회/월).
  `rtdown_sigungu_table(callable_only = FALSE)` 로 예전 목록을 볼 수 있다.
* 테스트에서 `mockery` 의존 제거.

# rtdown.molit 0.4.1

* **여러 동 필지는 총괄표제부로 대체** — 연립다세대·오피스텔에 표제부를
  붙일 때, 한 필지에 표제부가 여러 건 (건물 여러 동) 이면 총괄표제부 한
  줄로 바꿔 붙인다. 거래 한 건이 동 수만큼 반복되던 문제를 막는다.
  총괄표제부가 없는 필지는 연면적이 가장 큰 표제부 한 건만 남기고
  `brhub_message` 에 표시한다. 따라서 거래 한 건은 항상 한 행이다.
  - 새 열 `bldrgst_n_title` — 그 필지의 표제부 건수.
  - 어느 대장이 붙었는지는 `regstr_kind_cd_nm` 열로 구분.
  - `rtdown_add_bldrgst(multi_recap = FALSE)` 로 끌 수 있다.

# rtdown.molit 0.4.0

* **건축물대장 연결** — 다운로드가 끝나면 (대화형 세션에서)
  "건축물대장 정보를 불러올까요?" 라고 묻는다. **아니오** 면 실거래가
  결과를 그대로 돌려주고 끝내고, **예** 면 각 거래의 주소 (시군구 + 읍면동
  + 지번) 로 건축물대장을 조회해 행 옆에 붙인다. 조회는 `BRHub.molit`
  (>= 0.2.0) 패키지가 맡는다.
  - 유형별 대장 종류: 아파트 = **총괄표제부**, 연립다세대·오피스텔 =
    **표제부**. 단독/다가구는 API 가 지번을 가려 주므로 **묻지 않는다**.
  - `bldrgst = TRUE` 는 묻지 않고 붙이고, `bldrgst = FALSE` 는 묻지 않는다.
  - `bldrgst_type` 으로 종류를 직접 지정할 수 있다.
  - 이미 받은 자료에는 새 함수 `rtdown_add_bldrgst(df)` 를 쓴다.

# rtdown.molit 0.3.3

* **연속 실패 시 자동 중단** — 같은 오류로 5회 연속 실패하면 (서버 장애
  `코드=04`, 인증 오류 등) 남은 호출을 생략하고 경고와 함께 그때까지 받은
  자료를 반환한다. 실패한 호출도 일일 한도에서 차감되기 때문.
  `max_consecutive_fail` 인자로 횟수 조정, `0` 이면 끄기.
  `attr(result, "aborted")` 로 중단 여부 확인.

# rtdown.molit 0.3.2

* **버그 수정 — `rtdown_RH()` 매매 403** — 공공데이터포털이 연립다세대 매매
  주소를 `RTMSDataSvcRHTrade2/getRTMSDataSvcRHTrade2` 로 바꿨는데 옛 주소를
  호출하고 있어 승인된 키로도 `HTTP 403` 이 났다. 새 주소로 변경.
  나머지 7개 주소는 포털 명세와 일치함을 확인 (2026-11-28).
* **오류 원인 표시** — 인증 오류(HTTP 4xx)의 XML 본문을 읽어
  `MOLIT API 오류 (HTTP 403, 코드=30): SERVICE_KEY_IS_NOT_REGISTERED_ERROR ...`
  와 활용신청 확인 안내를 보여준다. 이전에는 `MOLIT HTTP 403` 만 표시.
* **세종특별자치시** — 코드표에 시도 행이 없어 메뉴와 `sido_code = "36"` /
  `lawd_cd = "36110"` 에서 빠지던 문제 수정.
* **컬럼 추가** — `land_ar` (연립다세대 매매 대지권면적), `sgg_nm`
  (오피스텔), `land_leasehold_gbn` (아파트 매매 토지임대부 여부).
* 단독/다가구는 전용면적이 없으므로 `price_per_m2_won` 을 연면적
  (`total_floor_ar`) 기준으로 계산.
* `library(rtdown.molit)` 실행 시 인증키 등록과 4개 함수 사용법 안내
  메시지를 표시 (`suppressPackageStartupMessages()` 로 끌 수 있음).
* 조각 결합(`rbind`) 실패 시 조용히 빈 결과를 돌려주던 것을 경고 +
  `attr(result, "pieces")` 보존으로 변경.

# rtdown.molit 0.3.1

* **버그 수정** — `cli::pb_total_time` 토큰이 cli 패키지에 존재하지 않아
  `rtdown_apt()` / `rtdown_RH()` / `rtdown_SH()` / `rtdown_O()` 호출 시
  진행 표시 갱신에서 `'pb_total_time' is not an exported object from
  'namespace:cli'` 오류가 발생하던 문제를 수정. 빌트인 토큰 대신 매
  반복마다 `elapsed × total / k` 로 총 예상 시간을 직접 계산해
  `pb_extra$total` 로 주입한다. 새 헬퍼 `.fmt_secs()` 추가
  (예: `"5m 30s"`, `"1h 23m 4s"`).
* `cli (>= 3.4.0)` 으로 버전 제약 추가 — `cli_progress_update(extra = ...)`
  지원이 필요하다.

# rtdown.molit 0.3.0

* **다운로드 진행 표시 + 시간** — `verbose = TRUE` 일 때 한 줄에 in-place
  갱신되는 `cli::cli_progress_bar` 가 표시됩니다. 형식:

  ```
  [42/400] 강남구 (11680) · 202504  │ 경과 1m 12s │ 남은 ~10m 18s │ 총 ~11m 30s
  ```

  현재 호출 중인 시군구·월, 누적 경과 시간, 남은 예상 시간 (ETA), 전체
  예상 시간이 모두 한 줄에 보입니다. 완료 시:

  ```
  ✔ 400회 호출 완료 · 총 소요 11m 25s
  ```

  실패한 (시군구, 월) 은 진행 바 위에 별도 경고로 표시됩니다.

* **선택 입력창 UX** — 안내 문구가 입력창과 같은 줄에 보이도록 개선.
  `utils::menu()` 의 고정된 "Selection:" 프롬프트 대신 새로 만든
  `.menu_prompt()` 헬퍼가 메뉴 옵션을 출력한 뒤 안내문이 포함된
  `readline()` 프롬프트 (예: `"시·도를 선택하세요 (1-17, 0=취소): "`)
  를 한 줄에 표시. YYYYMM 입력도 별도 안내 줄 없이 프롬프트 한 줄에
  형식 안내가 포함됩니다
  (예: `"시작 연월 (YYYYMM 6자리 숫자, 예: 202501, 빈 입력=취소): "`).

# rtdown.molit 0.2.0

* **부동산 4유형 지원** — 동일한 5단계 인터랙티브 흐름을 공유하는 4개 함수.
  - `rtdown_apt()` — 아파트 (`RTMSDataSvcAptTrade` / `RTMSDataSvcAptRent`)
  - `rtdown_RH()`  — 연립다세대 (`RTMSDataSvcRHTrade2` / `RTMSDataSvcRHRent`)
  - `rtdown_SH()`  — 단독/다가구 (`RTMSDataSvcSHTrade` / `RTMSDataSvcSHRent`)
  - `rtdown_O()`   — 오피스텔 (`RTMSDataSvcOffiTrade` / `RTMSDataSvcOffiRent`)
* 결과 tibble 에 `property_type` 컬럼 추가 (`"apt"` / `"rh"` / `"sh"` / `"offi"`).
* 스키마 확장 — `apt_nm` / `mhouse_nm` / `house_type` / `offi_nm` /
  `plottage_ar` / `total_floor_ar` 가 모두 동일 스키마에 포함되며 응답에
  없는 필드는 NA / 빈값.
* 내부 리팩터: `.fetch_apt` → `.fetch_property(property, type, ...)`.

# rtdown.molit 0.1.0

* 최초 릴리스 — 아파트 매매·전월세 지원 (`rtdown_apt()`).
* MOLIT API 클라이언트 (httr2 + xml2, 페이지네이션, OpenAPI 인증오류 분기).
* 시도/시군구 lookup, 인증키 헬퍼.
