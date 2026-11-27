# 패키지 전용 환경 (캐시 등)
.pkg_env <- new.env(parent = emptyenv())

`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (length(a) == 1L && is.na(a)) return(b)
  a
}

.onLoad <- function(libname, pkgname) {
  invisible(NULL)
}

# library(rtdown.molit) 시 사용법 안내.
# suppressPackageStartupMessages() 로 끌 수 있다.
.onAttach <- function(libname, pkgname) {
  packageStartupMessage(paste(
    "# 1) MOLIT 인증키 등록 (세션 단위)",
    "rtdown_set_molit_key(\"MY_PUBLIC_DATA_PORTAL_KEY\")",
    "",
    "# 2) 부동산 유형별 인터랙티브 실행",
    "df_apt  <- rtdown_apt()    # 아파트 메뉴 시작",
    "df_rh   <- rtdown_RH()     # 연립다세대",
    "df_sh   <- rtdown_SH()     # 단독/다가구",
    "df_offi <- rtdown_O()      # 오피스텔",
    sep = "\n"
  ))
}
