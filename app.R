# Project 2: PCA를 이용한 신발 이미지 검색 앱
# 발표 전에는 이미지 전처리, PCA, 거리, 예측, 시각화가 어떻게 이어지는지
# 팀원 모두가 설명할 수 있어야 한다.

# 앱에서 직접 사용하는 패키지를 한곳에서 불러온다.
# 패키지 설치는 app.R 안에서 하지 않고, 실행 전에 install.packages()로 한 번만 한다.
library(shiny)    # 웹 앱의 화면(UI)과 서버 로직을 만든다.
library(magick)   # 사진을 읽고 64 x 64 흑백 이미지로 바꾼다.
library(ggplot2)  # PCA 점수 지도와 막대그래프를 그린다.
library(dplyr)    # Data 1을 필터링하고 그룹별 통계를 계산한다.
library(plotly)    # Data 1·2의 지도와 산점도에서 hover와 선택을 제공한다.
library(irlba)    # 큰 이미지 행렬에서 앞쪽 주성분만 빠르게 계산한다.
library(scales)   # 그래프의 비율을 백분율 형식으로 표시한다.
# 업로드할 수 있는 사진의 최대 크기를 10MB로 제한한다.
options(shiny.maxRequestSize = 10 * 1024^2)

# ---- Team configuration -----------------------------------------------------
# 앱의 제목과 브라우저 창 제목에 사용할 팀 이름이다.
team_name <- "PRISM"
# AI 탭의 서명과 개인 성찰 표에 표시할 팀원 이름이다.
team_members <- c("Juwon Lee", "Jiwon Hyung", "Seungyeon Yoo", "Moona Cho", "Kamelia Daddi")

# L은 R에서 정수(integer)를 뜻한다. 모든 사진을 64 x 64로 통일하므로
# 사진 한 장은 64^2 = 4,096개의 픽셀 값으로 표현된다.
image_size <- 64L
pixel_count <- image_size^2

# 최대 100개의 주성분을 계산해 슬라이더와 비교 그래프에서 사용한다.
max_pcs <- 100L
# 기본 검색에는 앞쪽 주성분 42개를 사용하며, 슬라이더로 값을 바꿀 수 있다.
# 발표와 앱의 기본 검색에 사용할 팀 설정값이다.
DEFAULT_K <- 42L
# 앱에서 인정하는 네 가지 정답 라벨과 득표 표의 표시 순서이다.
categories <- c("Boots", "Sandals", "Shoes", "Slippers")

# 아래 경로는 app.R이 있는 폴더를 기준으로 한 상대 경로이다.
# 카탈로그 신발 사진 폴더이다.
catalog_dir <- "shoes"
# 카탈로그 사진의 id와 종류가 적힌 CSV 파일이다.
metadata_path <- "shoes_meta.csv"
# 확인용 사진과 정답 labels.csv가 있는 폴더이다.
selfcheck_dir <- "selfcheck"
# 파일명에 이름과 종류를 적은 팀원 사진 폴더이다.
our_shoes_dir <- "our_shoes"
# Data 1·2 탭에서 사용하는 사전 계산 Spotify·이동 네트워크 파일이다.
# 배포 폴더의 analysis_data에 파일이 있으면 그것을, 없으면 상위 폴더의 analysis_data를 파일별로 사용한다.
# (폴더만 있고 파일이 없는 경우에도 Data 1·2가 비활성화되지 않도록 파일 단위로 확인한다.)
analysis_candidates <- c("analysis_data", file.path("..", "analysis_data"))
find_data <- function(...) {
  for (root in analysis_candidates) {
    path <- file.path(root, ...)
    if (file.exists(path)) return(path)
  }
  file.path(analysis_candidates[1], ...)
}
network_entries_path <- find_data("02_derived", "migration_network", "track_country_first_entries_2017_2022.csv")
network_routes_path <- find_data("02_derived", "migration_network", "chart_transition_vs_migration_edges_2017_2022.csv")
network_codes_path <- find_data("02_derived", "migration_network", "matched_markets.csv")
network_qap_path <- find_data("02_derived", "migration_network", "qap_robustness_summary.csv")
network_exceptions_path <- find_data("02_derived", "migration_network", "migration_chart_route_exceptions.csv")
network_regional_path <- find_data("02_derived", "migration_network", "region_opportunity_adjusted_summary.csv")
network_stream_qap_path <- find_data("02_derived", "migration_network", "initial_stream_qap", "qap_by_initial_stream_group.csv")
# UN 지역 조회표: code/export_market_un_regions.py가 기존 분석과 같은 Natural Earth REGION_UN으로 만든다.
network_regions_path <- find_data("02_derived", "migration_network", "app_support", "market_un_regions.csv")
similarity_summary_path <- find_data("02_derived", "migration_network", "chart_similarity", "country_pair_chart_similarity_summary.csv")
similarity_qap_path <- find_data("02_derived", "migration_network", "chart_similarity", "chart_similarity_migration_qap.csv")
similarity_coverage_path <- find_data("02_derived", "migration_network", "chart_similarity", "country_month_coverage.csv")

# 핵심 데이터가 없으면 뒤에서 이해하기 어려운 오류가 나므로 시작할 때 확인한다.
if (!dir.exists(catalog_dir) || !file.exists(metadata_path)) {
  stop("shoes/ and shoes_meta.csv must be beside app.R.", call. = FALSE)
}

# ---- 1. 이미지 전처리 -------------------------------------------------------
# 카탈로그, self-check, 업로드 사진에 반드시 같은 전처리를 적용해야
# PCA 좌표와 거리를 공정하게 비교할 수 있다.
# 입력: 이미지 파일 경로 1개
# 출력: 길이 4,096의 숫자 벡터(각 값은 0=검정, 255=흰색)
read_shoe <- function(path) {
  # 1) 파일을 magick 이미지 객체로 읽는다.
  img <- magick::image_read(path)
  # 2) 원본 비율과 관계없이 정확히 64 x 64로 맞춘다. !는 강제 크기 지정이다.
  img <- magick::image_resize(img, sprintf("%dx%d!", image_size, image_size))
  # 3) 색상 정보를 제거해 모든 사진을 한 개의 밝기 채널로 통일한다.
  img <- magick::image_convert(img, colorspace = "gray", format = "png")
  # 4) 픽셀을 정수로 꺼낸다. 정상이라면 정확히 4,096개여야 한다.
  pixels <- as.integer(magick::image_data(img, channels = "gray"))
  if (length(pixels) != pixel_count) stop("Image conversion failed: ", path)
  # 5) 64 x 64 행렬의 행 방향 순서가 맞도록 전치(t)한 뒤 벡터로 편다.
  as.numeric(t(matrix(pixels, image_size, image_size)))
}

# 길이 4,096의 벡터를 다시 64 x 64 이미지로 그리는 보조 함수이다.
# signed=FALSE: 일반 사진처럼 0~255 밝기로 표시한다.
# signed=TRUE : 평균과의 차이/eigenshoe처럼 음수와 양수가 모두 있는 값을 표시한다.
plot_shoe <- function(x, title = "", signed = FALSE) {
  # read_shoe()에서 전치해 펼쳤던 벡터를 다시 전치하여 원래 방향으로 복원한다.
  # 이 t()가 없으면 이미지의 행과 열이 바뀌어 신발이 돌아가 보인다.
  z <- t(matrix(x, image_size, image_size))
  # 새 그림 영역을 준비한다.
  plot.new()
  # 그림을 놓을 가로·세로 좌표를 0~1로 정하고 한 단위의 길이를 같게 한다.
  plot.window(c(0, 1), c(0, 1), asp = 1)
  if (signed) {
    # 가장 큰 절댓값을 기준으로 -1~1 범위에 맞춘다.
    # 양수와 음수를 같은 기준으로 비교하기 위한 과정이다.
    lim <- max(abs(z), na.rm = TRUE)
    # 0이나 유효하지 않은 값으로 나누는 일을 막기 위해 lim을 1로 대체한다.
    if (!is.finite(lim) || lim == 0) lim <- 1
    # 절댓값 기준으로 나눈 뒤 각 값을 -1~1 안으로 제한한다.
    scaled <- pmax(-1, pmin(1, z / lim))
    # -1~1을 0~1로 바꾼다. 음수는 어둡게, 0은 중간 회색, 양수는 밝게 표시한다.
    gray_pixels <- grDevices::gray((scaled + 1) / 2)
    # 색 목록을 64 x 64로 배치하고 그릴 수 있는 래스터 이미지로 바꾼다.
    raster <- as.raster(matrix(gray_pixels, image_size, image_size))
  } else {
    # 실제 사진의 픽셀 범위를 0~255로 제한하고 gray()가 요구하는 0~1로 바꾼다.
    # gray()는 행렬 차원을 없애므로 matrix()로 64 x 64 차원을 다시 붙인다.
    gray_pixels <- grDevices::gray(pmax(0, pmin(255, z)) / 255)
    # 색 목록을 64 x 64로 배치하고 그릴 수 있는 래스터 이미지로 바꾼다.
    raster <- as.raster(matrix(gray_pixels, image_size, image_size))
  }
  # 좌표 영역 전체에 이미지를 그리고 픽셀 사이의 보간은 사용하지 않는다.
  rasterImage(raster, 0, 0, 1, 1, interpolate = FALSE)
  # 이미지 영역의 테두리를 그린다.
  box()
  # 이미지 위에 전달받은 제목을 표시한다.
  title(main = title)
}

# ---- 2. 카탈로그 검사와 PCA 모델 만들기 -------------------------------------
# metadata의 각 행은 신발 이미지 한 장과 대응한다.
metadata <- read.csv(metadata_path, stringsAsFactors = FALSE)
# id/category 열과 정확히 2,000개 행이 있는지 확인한다.
if (!all(c("id", "category") %in% names(metadata)) || nrow(metadata) != 2000L) {
  stop("shoes_meta.csv must have 2,000 rows and id/category columns.")
}
# id 오름차순으로 행을 정렬하고 drop=FALSE로 표 형태를 유지한다.
metadata <- metadata[order(metadata$id), , drop = FALSE]
# id=1이면 shoes/0001.png가 되도록 실제 파일 경로를 만든다.
catalog_paths <- file.path(catalog_dir, sprintf("%04d.png", metadata$id))
# 경로 목록 중 실제 파일이 하나라도 없으면 실행을 멈춘다.
if (any(!file.exists(catalog_paths))) stop("Catalogue images are missing.")

# 2,000장의 이미지를 읽어 PCA 모델을 새로 만드는 함수이다.
build_model <- function() {
  # 오래 걸릴 수 있는 작업의 진행 상황을 R 콘솔에 알린다.
  message("Reading 2,000 catalogue images...")
  # vapply 결과는 처음에 4096 x 2000이므로 t()로 전치한다.
  # X의 크기: 2,000행(사진) x 4,096열(픽셀)
  X <- t(vapply(catalog_paths, read_shoe, numeric(pixel_count)))
  # 오래 걸릴 수 있는 작업의 진행 상황을 R 콘솔에 알린다.
  message("Computing the first 100 principal components...")
  # 같은 데이터에서 항상 재현 가능한 결과를 얻기 위한 난수 시드이다.
  set.seed(39209)
  # center=TRUE: 각 픽셀에서 평균 이미지를 뺀 뒤 PCA를 수행한다.
  # scale.=FALSE: 모든 픽셀이 같은 0~255 단위이므로 표준편차로 나누지 않는다.
  # prcomp_irlba는 전체 4,096개 대신 필요한 앞 100개 PC를 효율적으로 계산한다.
  fit <- irlba::prcomp_irlba(X, n = max_pcs, center = TRUE, scale. = FALSE)

  # 각 PC가 전체 픽셀 변동 중 얼마를 설명하는지 구하기 위한 전체 분산이다.
  total_var <- sum(apply(X, 2, stats::var))
  # 평균 이미지, PC 방향, 점수, 설명 분산과 메타데이터를 한 객체에 보관한다.
  ans <- list(
    # mean: 길이 4,096의 평균 신발
    # rotation: 4,096 x 100 행렬, 각 열은 하나의 eigenshoe(PC 방향)
    # scores: 2,000 x 100 행렬, 각 카탈로그 사진의 PCA 좌표
    mean = fit$center, rotation = fit$rotation,
    # scores는 사진별 PC 점수이고 sdev는 PC 점수의 표준편차이다.
    scores = fit$x, sdev = fit$sdev,
    # 각 PC의 분산을 전체 픽셀 분산으로 나누어 설명 분산 비율을 구한다.
    explained = fit$sdev^2 / total_var, metadata = metadata
  )
  # 계산한 결과 목록을 함수의 반환값으로 돌려준다.
  ans
}

# 앱을 시작할 때마다 전체 카탈로그로 PCA 모델을 새로 계산한다.
catalog <- build_model()

# ---- 3. PCA 좌표, 복원, 최근접 검색 ----------------------------------------
# 새 사진 x를 PCA 공간의 첫 k개 좌표로 변환한다.
# 수식: z = (x - 평균) %*% rotation[, 1:k]
# 입력 x는 길이 4,096, 출력 z는 길이 k이다.
query_scores <- function(x, k = max_pcs) {
  # 사진에서 평균을 빼고 PC 방향에 투영한 뒤, 결과의 불필요한 차원을 없앤다.
  drop((x - catalog$mean) %*% catalog$rotation[, seq_len(k), drop = FALSE])
}

# 첫 k개 PCA 좌표만 사용해 사진을 픽셀 공간으로 되돌린다.
# 수식: 복원 사진 = 평균 + rotation[, 1:k] %*% z
# k가 커질수록 보통 원본의 세부 정보를 더 많이 복원한다.
reconstruct <- function(x, k) {
  z <- query_scores(x, k)
  # 선택한 PC들의 기여분을 합하고 평균 이미지를 더해 픽셀 값으로 복원한다.
  drop(catalog$mean + catalog$rotation[, seq_len(k), drop = FALSE] %*% z)
}

# 선택 사진과 가장 가까운 카탈로그 신발 5개를 찾고 카테고리를 예측한다.
# exclude_id: 카탈로그 사진으로 검색할 때 자기 자신을 결과에서 제외할 id
# true_label: 정답을 아는 경우 예측이 맞았는지 확인하기 위한 실제 카테고리
find_matches <- function(x, k, exclude_id = NA_integer_, true_label = NA_character_) {
  # 선택 사진을 길이 k의 PCA 좌표로 바꾼다.
  z <- query_scores(x, k)
  # 카탈로그 사진마다 첫 k개 PCA 점수를 한 행씩 가져온다.
  catalogue_scores <- catalog$scores[, seq_len(k), drop = FALSE]
  # 각 사진과 선택 사진의 점수 차이에 유클리드 거리 공식을 적용한다.
  # apply(..., 1, ...)에서 1은 행 단위로 함수를 실행한다는 뜻이다.
  distance <- apply(catalogue_scores, 1, function(one_shoe) {
    sqrt(sum((one_shoe - z)^2))
  })
  if (!is.na(exclude_id)) {
    # 자기 자신과의 거리는 항상 0이므로 Inf로 바꿔 Top 5에 들어가지 않게 한다.
    own_row <- match(exclude_id, catalog$metadata$id)
    if (!is.na(own_row)) distance[own_row] <- Inf
  }
  # 거리가 작은 순서대로 앞의 5개 행을 선택한다.
  rows <- order(distance)[1:5]
  top <- catalog$metadata[rows, c("id", "category"), drop = FALSE]
  # 검색 순서에 맞는 거리를 Top 5 표에 추가한다.
  top$distance <- distance[rows]
  # Top 5 사진을 그릴 때 사용할 실제 파일 경로를 추가한다.
  top$path <- catalog_paths[rows]

  # Top 5에 가장 많이 등장한 카테고리를 최종 예측으로 사용한다.
  # factor(..., levels=categories)를 사용하면 0표인 카테고리도 표에 남는다.
  counts <- table(factor(top$category, levels = categories))
  # 가장 많은 표를 받은 카테고리를 모두 찾는다. 동률이면 여러 개가 남는다.
  tied <- names(counts)[counts == max(counts)]
  # 2-2-1 동률이면 top이 이미 거리순이므로 동률 카테고리 중 가장 가까운 것을 고른다.
  prediction <- top$category[which(top$category %in% tied)[1]]
  # 정답을 모르면 NA, 알면 TRUE/FALSE를 반환한다.
  correct <- if (is.na(true_label) || !nzchar(true_label)) NA else identical(prediction, true_label)
  # 화면 여러 곳에서 재사용할 값들을 하나의 list로 묶는다.
  list(top = top, votes = counts, prediction = prediction, correct = correct, score = z)
}

# ---- 4. Self-check, 팀 사진, Project 1 데이터 준비 --------------------------
# self-check 사진 파일명과 실제 카테고리의 대응표이다.
selfcheck_labels <- read.csv(file.path(selfcheck_dir, "labels.csv"), stringsAsFactors = FALSE)

# 팀 사진 파일명 형식 Member_Category_Number.jpg에서 이름과 카테고리를 분리한다.
parse_our_shoe <- function(path) {
  # 확장자를 제거한 파일명을 밑줄로 나눠 이름·카테고리·번호를 구분한다.
  bits <- strsplit(tools::file_path_sans_ext(basename(path)), "_", fixed = TRUE)[[1]]
  data.frame(
    # 전체 경로, 파일명, 첫 번째 조각인 팀원 이름을 저장한다.
    path = path, file = basename(path), member = bits[1],
    # 두 번째 조각이 인정된 종류일 때만 정답으로 쓰고, 아니면 NA로 둔다.
    category = if (length(bits) >= 2 && bits[2] %in% categories) bits[2] else NA_character_,
    # 문자열을 factor로 자동 변환하지 않고 문자형 그대로 보관한다.
    stringsAsFactors = FALSE
  )
}
# jpg/jpeg/png 확장자를 가진 팀 사진만 찾는다.
our_paths <- if (dir.exists(our_shoes_dir)) {
  list.files(our_shoes_dir, "\\.(jpg|jpeg|png)$", full.names = TRUE, ignore.case = TRUE)
} else character()
# 각 사진의 경로, 파일명, 팀원, 실제 카테고리를 한 데이터프레임으로 합친다.
our_info <- if (length(our_paths)) do.call(rbind, lapply(our_paths, parse_our_shoe)) else {
  data.frame(path = character(), file = character(), member = character(), category = character())
}

# Spotify chart diffusion and international mobility files are derived in advance.
# The 10 GB source chart is never loaded by the app.

# ---- Data 2 공통 문구: Streamlit(app.py)의 같은 이름 상수와 문장을 맞춘다 ---------------
TXT_DISPLAY_SAMPLE <- "방향 경로 표시 자료: 72개 시장·5,112 방향쌍 (BY·IL은 2017–2022 차트 최초 진입 기록이 없어 전이 0인 경로로만 포함)"
TXT_TRANSITION_QAP <- "방향 전이 QAP: 70개 시장·4,830쌍 · 999회 순열 · 출발/도착 시장 효과, 로그 지리 거리, 같은 UN 지역 통제"
TXT_SIMILARITY_QAP <- "차트 유사성 QAP: 56개국·1,540쌍 · 999회 순열"
TXT_STREAM <- "스트리밍 층화는 각 곡의 첫 차트 진입일 스트리밍 기준(낮음·중간·높음)이며, 첫 7일 스트리밍을 통제한 결과가 아닙니다. 그룹 간 r 차이는 검정하지 않았습니다."
TXT_CAUSAL <- "이주량은 모델 추정치이며, 이 분석은 연관성을 보여줄 뿐 인과를 뜻하지 않습니다."
TXT_STRENGTH <- "국가별 in/out 강도는 차트에서 먼저/나중에 관찰된 연결 역할의 요약이며, 실제 음악 발견·전파를 증명하지 않습니다."
TXT_CONTRAST <- "방향 전이(이주 연결과 양의 연관)와 차트 구성 유사성(이주량과 뚜렷한 연관 없음)은 단위·표본·질문이 다른 별개의 결과입니다."
QUADRANTS <- c("이주·전이 모두 많음", "이주 많음·전이 적음", "이주 적음·전이 많음", "이주·전이 모두 적음")
IN_COLOR <- "#2B7A9B"
OUT_COLOR <- "#D9822B"
REGION_TYPE_COLORS <- c("지역 내" = "#D97757", "지역 간" = "#557A95")
GEO_LAYOUT <- list(showland = TRUE, landcolor = "#F1F3F5", showcountries = TRUE, countrycolor = "#D0D4D9",
                   projection = list(type = "natural earth"))

fmt_r <- function(x) sprintf("%.3f", x)
fmt_p <- function(x) sub("^0", "", sprintf("%.3f", x))

# 방향쌍 표에 UN 지역, 기회 보정 기대값, 사분면, 역방향 값을 붙인다 (원본 CSV는 바꾸지 않음).
enrich_routes <- function(routes, regions) {
  region <- setNames(regions$un_region, regions$spotify_iso2)
  d <- routes
  d$source_region <- unname(region[d$source_market]); d$source_region[is.na(d$source_region)] <- "Other"
  d$target_region <- unname(region[d$target_market]); d$target_region[is.na(d$target_region)] <- "Other"
  d$region_type <- ifelse(d$source_region == d$target_region, "지역 내", "지역 간")
  # 기대값 = 출발국 전체 유출 × 도착국 전체 유입 / 전체 전이 (secondary_migration_robustness_checks.py와 같은 정의)
  out_s <- ave(d$chart_transition_tracks, d$source_market, FUN = sum)
  in_s <- ave(d$chart_transition_tracks, d$target_market, FUN = sum)
  d$expected_transitions <- out_s * in_s / sum(d$chart_transition_tracks)
  d$obs_exp_ratio <- ifelse(d$expected_transitions > 0, d$chart_transition_tracks / d$expected_transitions, NA_real_)
  d$log_transitions <- log1p(d$chart_transition_tracks)
  # 사분면 기준은 필터와 무관하게 72개 시장 전체 방향쌍의 중앙값으로 고정한다.
  mig_high <- d$migration_flow_log1p >= median(d$migration_flow_log1p)
  chart_high <- d$log_transitions >= median(d$log_transitions)
  d$quadrant <- ifelse(mig_high & chart_high, QUADRANTS[1], ifelse(mig_high, QUADRANTS[2], ifelse(chart_high, QUADRANTS[3], QUADRANTS[4])))
  d$route_label <- paste(d$source_market, d$target_market, sep = " → ")
  reverse_row <- match(paste(d$target_market, d$source_market), paste(d$source_market, d$target_market))
  d$reverse_transitions <- d$chart_transition_tracks[reverse_row]
  d$reverse_migration <- d$migration_flow_estimate[reverse_row]
  qap_markets <- regions$spotify_iso2[as.logical(regions$in_transition_qap_sample)]
  d$in_qap_sample <- d$source_market %in% qap_markets & d$target_market %in% qap_markets
  d
}

country_strength <- function(d) {
  markets <- sort(unique(c(d$source_market, d$target_market)))
  out_s <- tapply(d$chart_transition_tracks, factor(d$source_market, markets), sum, default = 0)
  in_s <- tapply(d$chart_transition_tracks, factor(d$target_market, markets), sum, default = 0)
  s <- data.frame(market = markets, out_strength = as.numeric(out_s), in_strength = as.numeric(in_s))
  s$total_strength <- s$out_strength + s$in_strength
  s$balance <- ifelse(s$total_strength > 0, (s$out_strength - s$in_strength) / s$total_strength, NA_real_)
  s
}

region_matrix <- function(d) {
  m <- d %>% group_by(source_region, target_region) %>%
    summarise(pairs = n(), observed = sum(chart_transition_tracks), expected = sum(expected_transitions), .groups = "drop")
  m$ratio <- ifelse(m$expected > 0, m$observed / m$expected, NA_real_)
  m
}

read_if <- function(path) if (file.exists(path)) read.csv(path, stringsAsFactors = FALSE) else NULL

# Data 2(방향 전이)와 Data 1 경로 지도는 아래 작은 요약 파일만 있으면 된다.
network_ready <- all(file.exists(c(network_routes_path, network_codes_path, network_qap_path,
                                   network_exceptions_path, network_regional_path, network_regions_path, network_stream_qap_path)))
# Data 1 확산 지도는 곡별 최초 진입 기록(약 22MB)이 추가로 필요하다. 없으면 Data 1만 비활성화된다.
entries_ready <- network_ready && file.exists(network_entries_path)
if (entries_ready) {
  chart_entries <- read.csv(network_entries_path, stringsAsFactors = FALSE)
  chart_entries$first_chart_date_in_window <- as.Date(chart_entries$first_chart_date_in_window)
  track_counts <- sort(table(chart_entries$track_uri), decreasing = TRUE)
  track_choices <- names(track_counts)[seq_len(min(100, length(track_counts)))]
} else {
  chart_entries <- NULL
  track_choices <- character(0)
}
if (network_ready) {
  market_codes <- read.csv(network_codes_path, stringsAsFactors = FALSE)
  market_regions <- read.csv(network_regions_path, stringsAsFactors = FALSE)
  chart_routes <- enrich_routes(read.csv(network_routes_path, stringsAsFactors = FALSE), market_regions)
  qap_summary <- read.csv(network_qap_path, stringsAsFactors = FALSE)
  stream_qap <- read.csv(network_stream_qap_path, stringsAsFactors = FALSE)
  route_exceptions <- read.csv(network_exceptions_path, stringsAsFactors = FALSE)
  route_exceptions$route_label <- paste(route_exceptions$source_market, route_exceptions$target_market, sep = " → ")
  regional_summary <- read.csv(network_regional_path, stringsAsFactors = FALSE)
  rownames(regional_summary) <- regional_summary$comparison
  iso3_of <- setNames(market_codes$migration_iso3, market_codes$spotify_iso2)
  route_strength <- country_strength(chart_routes)
  route_strength$iso3 <- unname(iso3_of[route_strength$market])
  route_region_matrix <- region_matrix(chart_routes)
  route_markets <- sort(unique(c(chart_routes$source_market, chart_routes$target_market)))
  route_region_names <- sort(unique(chart_routes$source_region))
  region_pair_choices <- c("전체", as.vector(t(outer(route_region_names, route_region_names, paste, sep = " → "))))
  # 경로 선택 목록은 전이 곡 수가 많은 순서로 둔다.
  route_choices <- chart_routes$route_label[order(chart_routes$chart_transition_tracks, decreasing = TRUE)]
} else {
  chart_routes <- market_codes <- qap_summary <- route_exceptions <- regional_summary <- stream_qap <- NULL
  route_choices <- route_markets <- character(0)
  region_pair_choices <- "전체"
}
chart_similarity <- read_if(similarity_summary_path)
chart_similarity_qap <- read_if(similarity_qap_path)
similarity_coverage <- read_if(similarity_coverage_path)
similarity_ready <- !is.null(chart_similarity) && !is.null(chart_similarity_qap)
if (similarity_ready) {
  # 공통곡 포함/제외 두 모드에서 같은 축·색 범위를 쓰도록 전체 자료 기준으로 고정한다.
  sim_y_max <- 1.05 * max(chart_similarity$mean_monthly_jaccard, chart_similarity$mean_monthly_jaccard_ex_global)
  sim_x_max <- 1.03 * max(chart_similarity$geographic_distance_km)
  sim_mig_range <- range(log1p(chart_similarity$bilateral_migration_flow))
  sim_qap_value <- function(outcome, effect) {
    chart_similarity_qap[chart_similarity_qap$outcome == outcome & chart_similarity_qap$effect_tested == effect, , drop = FALSE][1, ]
  }
  sim_countries <- sort(unique(c(chart_similarity$country_a, chart_similarity$country_b)))
} else {
  sim_countries <- character(0)
}

# Data 2 첫 화면의 요약 문장 (결과 파일 값에서 만든다).
data2_overview <- function() {
  transition_box <- if (network_ready) wellPanel(
    h4("방향 전이 네트워크 · A→B와 B→A는 다른 간선"),
    p(strong(sprintf("이주 추정량–차트 전이 부분 QAP r = %s, p = %s",
                     fmt_r(qap_summary$observed_partial_qap_r[1]), fmt_p(qap_summary$qap_two_sided_p[1])))),
    p(sprintf("기회 보정 관측/기대 중앙 비율: 지역 내 %.2f / 지역 간 %.2f",
              regional_summary["within_region", "median_observed_expected_ratio"],
              regional_summary["across_regions", "median_observed_expected_ratio"])),
    p(paste0(TXT_TRANSITION_QAP, ". p=.001은 999회 순열에서 가능한 최소값입니다."))
  ) else wellPanel(h4("방향 전이 결과 파일을 찾을 수 없습니다."))
  similarity_box <- if (similarity_ready) {
    a <- sim_qap_value("mean_monthly_jaccard", "geographic_distance"); b <- sim_qap_value("mean_monthly_jaccard", "bilateral_migration")
    c2 <- sim_qap_value("mean_monthly_jaccard_ex_global", "geographic_distance"); d2 <- sim_qap_value("mean_monthly_jaccard_ex_global", "bilateral_migration")
    wellPanel(
      h4("국가별 차트 유사성 · A↔B 무방향, 월별 Jaccard 평균"),
      p(strong(sprintf("공통곡 포함: 거리 r = %s (p = %s), 이주량 r = %s (p = %s)",
                       fmt_r(a$partial_qap_r), fmt_p(a$qap_two_sided_p), fmt_r(b$partial_qap_r), fmt_p(b$qap_two_sided_p)))),
      p(strong(sprintf("공통곡 제외: 거리 r = %s (p = %s), 이주량 r = %s (p = %s)",
                       fmt_r(c2$partial_qap_r), fmt_p(c2$qap_two_sided_p), fmt_r(d2$partial_qap_r), fmt_p(d2$qap_two_sided_p)))),
      p(paste0(TXT_SIMILARITY_QAP, "."))
    )
  } else wellPanel(h4("차트 유사성 결과 파일을 찾을 수 없습니다."))
  tagList(
    h2("Data 2 · 국가 네트워크의 두 결과"),
    fluidRow(column(6, transition_box), column(6, similarity_box)),
    div(class = "alert alert-info", paste(TXT_CONTRAST, TXT_CAUSAL))
  )
}

# 지도에 방향 경로 한 개를 추가한다. arrow=TRUE이면 도착 지점에 화살표 표식을 둔다.
add_geo_route <- function(fig, source, target, color, width, opacity, hover, arrow = FALSE, dash = "solid", name = NULL) {
  fig %>% add_trace(
    inherit = FALSE,
    type = "scattergeo", mode = if (arrow) "lines+markers" else "lines",
    locations = unname(iso3_of[c(source, target)]), locationmode = "ISO-3",
    line = list(width = width, color = color, dash = dash), opacity = opacity,
    marker = if (arrow) list(size = c(8, 17), symbol = c("circle", "arrow"), angleref = "previous", color = color) else NULL,
    text = hover, hoverinfo = "text", name = if (is.null(name)) "" else name, showlegend = !is.null(name)
  )
}
# ---- 5. UI: 사용자가 보는 화면 ---------------------------------------------
# UI에서 만든 id는 server의 input$id 또는 output$id와 연결된다.
# 예: sliderInput("K", ...)의 값은 server에서 input$K로 읽는다.
# navbarPage()는 탭 메뉴를 만들고 tabPanel()은 각 탭의 화면을 정의한다.
# fluidRow()는 가로 행, column()은 12칸 중 사용할 폭을 지정한다.
# h2/h3/h4는 제목, p는 문단, strong은 굵은 글씨를 만든다.
# plotOutput/tableOutput/textOutput/uiOutput은 같은 id의 서버 출력을 표시할 자리이다.
# selectInput은 단일 선택, checkboxGroupInput은 복수 선택, sliderInput은 숫자 선택이다.
ui <- navbarPage(
  team_name,
  windowTitle = paste(team_name, "- PCA Shoe Search"),
  header = tags$head(
    tags$style(HTML(".tab-content p { font-size: 16px; line-height: 1.5; }"))
  ),

  # PCA를 하나의 최상위 탭으로 묶고 세 가지 shoe 탐색 화면을 안쪽 탭으로 둔다.
  tabPanel(
    "PCA",
    tabsetPanel(
  tabPanel(
    "Shoe Search",
    h2("Find a similar shoe"),
    p("Choose a photo. Distances use its first K principal-component scores."),
    fluidRow(
      column(
        3,
        # src 값에 따라 catalogue/selfcheck/upload 입력 중 하나만 화면에 보여준다.
        radioButtons(
          "src", "Photo source",
          c("Catalogue" = "catalogue", "Self-check" = "selfcheck", "Upload" = "upload")
        ),
        conditionalPanel(
          "input.src == 'catalogue'",
          # 카탈로그에서 검색할 사진 번호를 1~2000 범위로 입력한다.
          numericInput("cat_id", "Catalogue id", 1, 1, 2000)
        ),
        conditionalPanel(
          "input.src == 'selfcheck'",
          selectInput("sc_file", "Self-check photo", selfcheck_labels$photo)
        ),
        conditionalPanel(
          "input.src == 'upload'",
          # 업로드 사진을 선택한다. 표시 형식 제한 외에 서버에서도 확장자를 검사한다.
          fileInput("photo", "Upload JPG or PNG", accept = c(".jpg", ".jpeg", ".png")),
          # 알고 있는 실제 종류를 선택해 정오답을 확인한다. Unknown이면 평가하지 않는다.
          selectInput("upload_label", "Actual category (optional)", c("Unknown" = "", categories))
        ),
        # 거리 계산과 복원에 사용할 PC 개수를 1~100에서 선택하며 초기값은 DEFAULT_K이다.
        sliderInput("K", "Number of PCs (K)", 1, max_pcs, DEFAULT_K)
      ),
      column(
        9,
        # textOutput, plotOutput, tableOutput의 id는 server의 output$id와 연결된다.
        h3(textOutput("prediction_card")),
        h3("Photo, average, reconstruction, and best match"),
        plotOutput("search_images", height = 280),
        h3("Top 5 shoe images"),
        plotOutput("top5_images", height = 260),
        # 아래 두 표를 좌우로 나누어 빈 공간 없이 균형 있게 배치한다.
        fluidRow(
          column(
            6,
            h3("Top 5 details"),
            tableOutput("top5")
          ),
          column(
            6,
            h3("Category votes"),
            tableOutput("category_votes")
          )
        ),
        textOutput("vote_explanation")
      )
    )
  ),

  # [탭 2] 검색에 사용한 PCA 과정을 단계별 그래프로 설명한다.
  tabPanel(
    "Explain PCA",
    h2("How PCA finds the closest shoe"),
    p("This tab uses the photo and K selected in Shoe Search."),
    fluidRow(
      column(
        6,
        h3("Step 1. Average shoe"),
        p("Pixel-wise mean of all 2,000 images."),
        plotOutput("mean_plot", height = 300)
      ),
      column(
        6,
        h3("Step 2. Photo minus average"),
        p("Dark and light shades are deviations in opposite directions."),
        plotOutput("difference_plot", height = 300)
      )
    ),
    h3("Step 3. PC1-PC2 score map"),
    p("The selected photo is the black star."),
    plotOutput("score_map", height = 520),
    fluidRow(
      column(4, h3("Step 4. Eigenshoes"),
             # 앞에서부터 보여줄 eigenshoe 개수만 조절한다. 검색에 쓰는 K와는 별개이다.
             sliderInput("n_eigenshoes", "Number to display", 2, 12, 6))
    ),
    plotOutput("eigenshoes", height = 520),
    h3("Step 5. First K scores"),
    plotOutput("score_bars", height = 360),
    h3("Step 6. Rebuild with several K values"),
    plotOutput("rebuild_plot", height = 470),
    h3("Step 7. Cumulative explained variance across all 2,000 catalogue images"),
    fluidRow(
      column(
        4,
        # Shoe Search의 K와 동기화되어 어느 탭에서든 같은 값을 조절한다.
        sliderInput("K_explain", "Number of PCs (K)", 1, max_pcs, DEFAULT_K)
      )
    ),
    textOutput("variance_summary"),
    plotOutput("cumulative_variance", height = 360)
  ),

  # [탭 3] 카탈로그 밖에서 직접 촬영한 팀 신발로 일반화 성능을 확인한다.
  tabPanel(
    "Our Shoes",
    h2("Can the model recognize our real shoes?"),
    fluidRow(
      column(
        4,
        selectInput(
          "our_file", "Choose a team photo",
          setNames(our_info$file, paste(our_info$member, our_info$category, sep = " - "))
        ),
        h3(textOutput("our_status"))
      ),
      column(
        4,
        sliderInput("K_our", "Number of PCs (K)", 1, max_pcs, DEFAULT_K)
      )
    ),
    # Shoe Search와 같은 네 패널로 선택 사진부터 Best match까지 비교한다.
    h3("Photo, average, reconstruction, and best match"),
    plotOutput("our_match_plot", height = 300),
    h3("Top 5"),
    tableOutput("our_top5"),
    h3("Team photo classification accuracy by K"),
    p(sprintf("Each point shows the percentage of our 12 labelled shoe photos classified correctly at that K. The dashed line marks the default K = %d.", DEFAULT_K)),
    textOutput("our_k_accuracy_summary"),
    plotOutput("our_k_accuracy_plot", height = 360),
    # 전체 팀 사진 결과는 선택 사진의 상세 결과 아래, 탭 맨 밑에 표시한다.
    h3("All team shoe results"),
    # 전체 팀 사진의 정확도도 갤러리와 함께 표시한다.
    h4(textOutput("team_accuracy")),
    p("Red = Incorrect | Green = Correct."),
    plotOutput("our_gallery", height = 620)
  )
    )
  ),
  # [최상위 탭 2] 국가별 곡 차트 확산
  tabPanel(
    "Data 1 · Chart diffusion",
    h2("곡은 어떤 국가에서 먼저 차트에 나타났나?"),
    p("2017–2022년 국가별 일간 차트에서 곡별 최초 진입을 시간순으로 보여줍니다. 같은 날짜 진입은 동시 진입으로 처리하며, 곡명 데이터가 없어 Spotify URI를 표시합니다."),
    if (entries_ready) fluidRow(
      column(4, wellPanel(h4("관측 곡"), h3(format(length(unique(chart_entries$track_uri)), big.mark = ",")))),
      column(4, wellPanel(h4("최초 진입 기록"), h3(format(nrow(chart_entries), big.mark = ",")))),
      column(4, wellPanel(h4("활성 시장"), h3(length(unique(chart_entries$country)))))
    ),
    if (!entries_ready) tagList(h4("Data 1 확산 지도용 파일(track_country_first_entries_2017_2022.csv)이 없어 이 탭을 표시하지 않습니다."), p("Data 2는 이 파일 없이 작동합니다.")) else tagList(
      selectInput("diffusion_track", "곡 선택 (Spotify URI) · 관찰 국가 수가 많은 예시", choices = track_choices, width = "100%"),
      uiOutput("diffusion_date_ui"),
      plotlyOutput("diffusion_map", height = "500px"),
      tableOutput("diffusion_table"),
      hr(),
      h3("반복적으로 관찰된 국가 간 다음 진입 경로"),
      fluidRow(column(4, sliderInput("chart_route_min", "최소 전이 곡 수", 10, 500, 100, 10)),
               column(4, sliderInput("chart_route_n", "상위 경로 수", 10, 100, 40, 5))),
      plotlyOutput("chart_route_map", height = "520px"),
      tableOutput("chart_route_table")
    )
  ),

  # [최상위 탭 3] Data 2: 방향 전이 네트워크 / 국가별 차트 유사성
  tabPanel(
    "Data 2 · Networks",
    data2_overview(),
    tabsetPanel(
      tabPanel("방향 전이 네트워크",
        h2("이주 추정량이 큰 방향쌍에서 차트 전이도 자주 관찰되는가?"),
        p("2017–2022 · 한 곡이 A국 차트에 처음 관찰된 날 다음의 서로 다른 날짜에 B국에서 처음 관찰되면 A→B 전이 1곡으로 셉니다. 같은 날 진입은 동시 진입으로 두고 순서를 만들지 않습니다."),
        p(paste(TXT_DISPLAY_SAMPLE, TXT_TRANSITION_QAP, sep = " · ")),
        if (!network_ready) h4("파생 데이터 파일을 찾을 수 없습니다.") else tagList(
          tags$details(
            tags$summary("첫 진입일 스트리밍 층화 QAP (70개 시장·4,830쌍, 각 999회 순열)"),
            tableOutput("stream_qap_table"), p(TXT_STREAM)
          ),
          fluidRow(
            column(4, selectInput("mobility_market", "국가 (출발 또는 도착)", choices = c("전체", route_markets))),
            column(4, selectInput("mobility_quadrant", "경로 유형 (72개 시장 전체 중앙값 기준)", c("전체", QUADRANTS))),
            column(4, selectInput("region_pair", "UN 지역쌍 (출발 → 도착, 아래 히트맵 클릭으로도 선택)", region_pair_choices))
          ),
          htmlOutput("mobility_qap_summary"),
          plotlyOutput("mobility_scatter", height = "540px"),
          fluidRow(
            column(6, selectizeInput("mobility_route", "방향 경로 선택 (산점도 점·예외 경로 선택으로도 바뀜)", choices = NULL, width = "100%")),
            column(6, checkboxInput("route_context", "현재 필터에서 전이 곡 수 상위 25개 경로를 옅게 함께 표시", TRUE))
          ),
          plotlyOutput("mobility_route_map", height = "430px"),
          tableOutput("mobility_route_values"),
          h3("UN 지역 구조: 기회 보정 관측/기대"),
          fluidRow(
            column(5, plotlyOutput("region_ratio_bar", height = "420px"),
                   p("기대값 = 출발국 전체 유출 전이 × 도착국 전체 유입 전이 ÷ 전체 전이(독립성 기준선). 72개 시장·5,112쌍 기준이며, 지역 내 전이가 기대치를 더 자주 넘는 기술적 패턴일 뿐 지역이 전이를 일으킨다는 검정이 아닙니다.")),
            column(7, radioButtons("heat_metric", "히트맵 값", c("관측/기대 비율 (셀 합계)" = "ratio", "전이 곡 수 합계" = "count"), inline = TRUE),
                   plotlyOutput("region_heatmap", height = "470px"),
                   p("관측/기대 비율의 색 기준선은 1.0(흰색)입니다. 아프리카 4개·오세아니아 2개 시장만 포함되어 해당 셀은 방향쌍이 적습니다. 필터 해제는 위 지역쌍 선택에서 '전체'."))
          ),
          h3("국가별 차트 전이 in-strength / out-strength"),
          p(paste("out-strength = 그 국가가 먼저 관찰된 전이 곡 수 합계, in-strength = 그 국가가 나중에 관찰된 전이 곡 수 합계 (72개 시장 표시 자료).", TXT_STRENGTH)),
          fluidRow(
            column(7, plotlyOutput("role_scatter", height = "520px"),
                   p("BY·IL은 차트 진입 기록이 없어 in/out 강도가 0이므로 산점도에서 제외했습니다. 큰 시장은 차트 활동량 자체가 많아 두 값이 함께 큽니다. 국가 간 비교에는 크기보다 균형 지표(색)를 함께 보세요.")),
            column(5, selectInput("role_country", "국가 선택 (들어오는·나가는 경로 강조)", c("선택 안 함", route_markets)),
                   sliderInput("role_top_n", "방향별 표시 경로 수", 3, 20, 8),
                   plotlyOutput("role_map", height = "420px"))
          ),
          htmlOutput("role_summary"),
          fluidRow(column(6, htmlOutput("role_in_title"), tableOutput("role_in_table")),
                   column(6, htmlOutput("role_out_title"), tableOutput("role_out_table"))),
          h3("예외 경로"),
          p("72개 시장·5,112쌍 기준 분위수로 정의: 이주 추정량 상위 10%이면서 전이 곡 수 하위 25%, 또는 전이 곡 수 상위 10%이면서 이주 추정량 하위 25%. 경로를 고르면 위 지도의 선택 경로가 바뀝니다."),
          fluidRow(
            column(6, h4(textOutput("exc_high_migration_title")),
                   selectInput("exc_high_migration_pick", "지도에서 볼 경로", choices = c("선택" = "")),
                   tableOutput("mobility_high_migration")),
            column(6, h4(textOutput("exc_high_chart_title")),
                   selectInput("exc_high_chart_pick", "지도에서 볼 경로", choices = c("선택" = "")),
                   tableOutput("mobility_high_chart"))
          )
        )
      ),
      tabPanel("국가별 차트 유사성",
        h2("국가 전체 차트 구성은 거리·이주량과 함께 닮는가?"),
        p("같은 달 두 국가 차트에 오른 곡 목록의 Jaccard 유사도를 국가쌍별로 평균했습니다(무방향 A↔B). 국가 차트 목록의 겹침이지 개인·이주민 집단의 선호가 아닙니다."),
        p(paste0(TXT_SIMILARITY_QAP, " · 방향 전이(70개 시장·4,830쌍)와 표본이 다릅니다.")),
        if (!similarity_ready) h4("차트 유사도 분석 파일이 없습니다. code/analyze_country_chart_similarity_migration.py를 실행하세요.") else tagList(
          if (!is.null(similarity_coverage)) {
            excluded <- similarity_coverage$country[!as.logical(similarity_coverage$included_in_pair_analysis)]
            p(sprintf("충분한 월별 관측 기준을 통과하지 못해 제외된 시장 %d개: %s", length(excluded), paste(excluded, collapse = ", ")))
          },
          radioButtons("similarity_outcome", "글로벌 공통곡",
                       c("포함" = "mean_monthly_jaccard", "제외 (한 달에 분석 시장 절반 이상에서 보인 곡 제외)" = "mean_monthly_jaccard_ex_global"), inline = TRUE),
          tableOutput("chart_similarity_qap"),
          p("공통곡 포함 시 거리와 약한 음의 연관(r=−0.164, p=.001)이 있고 이주량은 뚜렷한 증거가 없습니다(r=−0.079, p=.254). 공통곡을 빼면 둘 다 뚜렷한 연관 증거가 없습니다(거리 r=−0.073, p=.138; 이주량 r=−0.011, p=.880). 글로벌 히트곡이 거리 관계에 기여했을 가능성은 있으나 이 표만으로 원인을 확정할 수 없습니다."),
          selectInput("similarity_country", "국가 선택 (해당 국가의 쌍만 강조하고 유사 국가 지도·목록 표시)", choices = c("전체", sim_countries)),
          plotlyOutput("chart_similarity_scatter", height = "500px"),
          conditionalPanel("input.similarity_country != '전체'",
            sliderInput("similarity_top_n", "지도·목록에 표시할 유사 국가 수", 5, 30, 15),
            plotlyOutput("chart_similarity_map", height = "480px"),
            tableOutput("chart_similarity_top_pairs")
          ),
          conditionalPanel("input.similarity_country == '전체'",
            p("국가를 선택하면 그 나라와 차트 구성이 비슷한 국가를 지도와 목록으로 볼 수 있습니다."))
        )
      )
    ),
    hr(),
    p(paste("분석 단위: Data 1은 Spotify 곡·국가별 차트, Data 2는 국가 간 방향 전이·무방향 차트 유사성 네트워크입니다.", TXT_CAUSAL))
  ),

  # [최상위 탭 4] AI 사용 내역, 윤리 문구, 팀원별 성찰을 표시한다.
  tabPanel(
    "AI",
    h2("AI disclosure and reflection"),
    h3("Ethics statement"),
    p("We understand the rules on data and AI use for this project, including following the license and privacy rules of every dataset we used, understanding all of our code, and knowing that presenting AI output as our own work may be academic misconduct. We certify that we have followed all of them. Any violation is our responsibility, and we agree to receive an F in this course if we have not."),
    # 설정에 적힌 팀원 이름을 쉼표로 이어 서명란에 표시한다.
    p(strong("Signed: "), paste(team_members, collapse = ", ")),
    h3("What AI did and what we did"),
    tableOutput("ai_table"),
    h3("Reflection"),
    p("The app was developed collaboratively through continuous team feedback and revision. During the second feedback stage, we discussed ideas in real-time meetings, divided the agreed changes among team members, and reviewed the updated results together."),
    tableOutput("ai_reflection")
  )
)

# ---- 6. Server: 입력이 바뀔 때 계산하고 화면을 갱신 -------------------------
# Shiny의 핵심 흐름:
# input 변경 -> selected() -> selected_x() -> result() -> 여러 output 자동 갱신
# input은 선택값, output은 화면에 보낼 결과, session은 현재 접속 세션이다.
# renderText/renderTable/renderPlot/renderUI는 각각 글·표·그림·HTML 출력을 만든다.
# req()는 입력 준비를 기다리고 validate(need())는 조건에 맞지 않을 때 안내를 표시한다.
# par(mfrow=...)는 그림 칸 수, mar는 여백, res는 출력 이미지 해상도이다.
# ggplot의 aes()는 축·색상 매핑, geom은 그림 요소, labs는 이름, theme은 모양을 정한다.
server <- function(input, output, session) {

  # 각 탭의 K 슬라이더를 동기화해 어느 탭에서 바꿔도 같은 K를 사용한다.
  observeEvent(input$K, {
    req(input$K_explain, input$K_our)
    if (as.integer(input$K_explain) != as.integer(input$K)) {
      updateSliderInput(session, "K_explain", value = input$K)
    }
    if (as.integer(input$K_our) != as.integer(input$K)) {
      updateSliderInput(session, "K_our", value = input$K)
    }
  })

  observeEvent(input$K_explain, {
    req(input$K)
    if (as.integer(input$K) != as.integer(input$K_explain)) {
      updateSliderInput(session, "K", value = input$K_explain)
    }
  })

  observeEvent(input$K_our, {
    req(input$K)
    if (as.integer(input$K) != as.integer(input$K_our)) {
      updateSliderInput(session, "K", value = input$K_our)
    }
  })

  # 사용자가 고른 사진의 경로, 실제 라벨, 제외할 id, 표시 이름을 통일된 list로 만든다.
  # reactive() 안에서 읽은 input이 바뀌면 이 코드가 자동으로 다시 실행된다.
  selected <- reactive({
    if (input$src == "catalogue") {
      # 카탈로그 id가 유효한지 검사하고 metadata에서 해당 행을 찾는다.
      id <- as.integer(input$cat_id)
      # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
      validate(need(!is.na(id) && id >= 1 && id <= 2000, "Choose id 1-2000."))
      row <- match(id, metadata$id)
      list(path = catalog_paths[row], label = metadata$category[row], exclude = id,
           name = sprintf("Catalogue %04d", id))
    } else if (input$src == "selfcheck") {
      # labels.csv에서 선택한 self-check 사진의 정답 카테고리를 찾는다.
      row <- match(input$sc_file, selfcheck_labels$photo)
      path <- file.path(selfcheck_dir, input$sc_file)
      # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
      validate(need(file.exists(path), "Self-check image not found."))
      list(path = path, label = selfcheck_labels$category[row], exclude = NA_integer_, name = input$sc_file)
    } else {
      # Upload를 선택한 직후에는 아직 파일이 없으므로 NULL을 반환한다.
      # 아래 반응형 계산들은 NULL을 확인하고 사진이 준비될 때까지 조용히 기다린다.
      if (is.null(input$photo)) return(NULL)

      # 파일이 선택되면 허용된 이미지 확장자인지 검사한다.
      # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
      validate(need(tolower(tools::file_ext(input$photo$name)) %in% c("jpg", "jpeg", "png"), "Upload JPG or PNG."))
      label <- if (nzchar(input$upload_label)) input$upload_label else NA_character_
      list(path = input$photo$datapath, label = label, exclude = NA_integer_, name = input$photo$name)
    }
  })

  # 선택 정보가 있을 때만 사진을 4,096개 픽셀 벡터로 변환한다.
  selected_x <- reactive({
    info <- selected()
    req(!is.null(info))
    read_shoe(info$path)
  })

  # 현재 K로 Top 5, 예측, 정답 여부를 한 번 계산해 여러 output에서 공유한다.
  result <- reactive({
    info <- selected()
    req(!is.null(info))
    find_matches(selected_x(), input$K, info$exclude, info$label)
  })

  # textOutput("prediction_card") 자리에 사진 이름, 예측, 정답 여부를 한 줄로 표시한다.
  output$prediction_card <- renderText({
    info <- selected()
    if (is.null(info)) {
      return("Please select a JPG or PNG image.")
    }

    r <- result()
    status <- if (is.na(r$correct)) {
      "Actual category is unknown"
    } else if (r$correct) {
      "Correct prediction"
    } else {
      paste("Incorrect - actual:", info$label)
    }
    paste(info$name, "| Prediction:", r$prediction, "|", status)
  })

  # 선택 사진, 평균, K개 PC 복원 사진, 가장 가까운 사진을 한 줄에 그린다.
  output$search_images <- renderPlot({
    x <- selected_x()
    r <- result()
    old <- par(mfrow = c(1, 4), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(x, "Selected photo")
    plot_shoe(catalog$mean, "Average shoe")
    plot_shoe(reconstruct(x, input$K), sprintf("Rebuilt (K=%d)", input$K))
    plot_shoe(read_shoe(r$top$path[1]), sprintf("Best: %04d (%s)", r$top$id[1], r$top$category[1]))
  }, res = 110)

  # 가장 가까운 신발 5개를 순서대로 보여준다.
  # 각 이미지 제목에는 순위, id, 카테고리, PCA 거리를 함께 표시한다.
  output$top5_images <- renderPlot({
    top <- result()$top
    old <- par(mfrow = c(1, 5), mar = c(1, 1, 6, 1), cex.main = 1.25)
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))

    for (i in 1:5) {
      image_title <- sprintf(
        "Rank %d: %04d\n%s\nDistance: %.3f",
        i, top$id[i], top$category[i], top$distance[i]
      )
      plot_shoe(read_shoe(top$path[i]), image_title)
    }
  }, res = 110)

  # Top 5 결과에서 화면에 필요한 id/category/distance만 일반 Shiny 표로 보여준다.
  output$top5 <- renderTable({
    shown <- result()$top[, c("id", "category", "distance")]
    # 거리순으로 정렬된 Top 5에 1~5위 순위 열을 추가한다.
    shown <- cbind(Rank = 1:5, shown)
    # 표시용 거리만 소수 셋째 자리까지 반올림하며 검색 순서에는 영향을 주지 않는다.
    shown$distance <- round(shown$distance, 3)
    shown
  }, striped = TRUE, spacing = "xs", width = "100%", rownames = FALSE)

  # Top 5 안에서 각 카테고리가 받은 표의 수를 보여준다.
  # 최종 예측은 이 표에서 가장 많은 표를 받은 카테고리이다.
  output$category_votes <- renderTable({
    vote_table <- data.frame(
      Category = categories,
      Votes = as.integer(result()$votes),
      Selected = ifelse(categories == result()$prediction, "Predicted category", "")
    )
    vote_table
  }, striped = TRUE, spacing = "xs", width = "100%", rownames = FALSE)

  # 동률인 경우에만 처리 기준을 표시하고, 일반 득표 안내 문장은 생략한다.
  output$vote_explanation <- renderText({
    r <- result()
    counts <- table(r$top$category)
    # 가장 많은 표를 받은 카테고리를 모두 찾는다. 동률이면 여러 개가 남는다.
    tied <- names(counts)[counts == max(counts)]
    if (length(tied) > 1) {
      sprintf(
        "Tie: %s each received %d votes. %s was selected because its closest photo ranks highest among the tied categories.",
        paste(tied, collapse = ", "), max(counts), r$prediction
      )
    } else {
      ""
    }
  })

  # ---- Explain PCA 탭의 출력 -----------------------------------------------
  # 전체 카탈로그의 픽셀별 평균 신발이다.
  output$mean_plot <- renderPlot({
    old <- par(mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(catalog$mean, "Mean of 2,000 images")
  }, res = 110)
  output$difference_plot <- renderPlot({
    # 선택 사진 - 평균 신발: 선택 사진이 평균에서 어느 방향으로 다른지 보여준다.
    old <- par(mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(selected_x() - catalog$mean, "Selected - average", TRUE)
  }, res = 110)

  # 카탈로그를 PC1-PC2 평면에 그리고 선택 사진을 별표로 표시한다.
  output$score_map <- renderPlot({
    # 업로드 사진이 아직 없으면 행렬 계산을 시작하지 않고 조용히 기다린다.
    req(!is.null(selected()))
    q <- query_scores(selected_x(), 2)
    d <- data.frame(PC1 = catalog$scores[, 1], PC2 = catalog$scores[, 2], Category = catalog$metadata$category)
    p <- ggplot(d, aes(PC1, PC2, color = Category)) + geom_point(alpha = .55, size = 1.7) +
      geom_point(data = data.frame(PC1 = q[1], PC2 = q[2]), aes(PC1, PC2), inherit.aes = FALSE,
                 shape = 8, size = 6, stroke = 1.4) +
      labs(x = sprintf("PC1 (%.1f%%)", 100 * catalog$explained[1]), y = sprintf("PC2 (%.1f%%)", 100 * catalog$explained[2]))
    print(p)
  }, res = 110)

  # rotation의 각 열을 64 x 64로 바꾸어 eigenshoe로 그린다.
  # eigenshoe는 해당 PC가 이미지의 어떤 변화를 포착하는지 보여준다.
  output$eigenshoes <- renderPlot({
    n <- input$n_eigenshoes
    # 한 줄에 최대 네 개의 이미지를 배치한다.
    cols <- min(4, n)
    old <- par(mfrow = c(ceiling(n / cols), cols), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    for (i in seq_len(n)) {
      plot_shoe(
        catalog$rotation[, i],
        sprintf("PC%d (%.2f%%)", i, 100 * catalog$explained[i]),
        TRUE
      )
    }
  }, res = 110)

  # 선택 사진의 첫 K개 PCA 점수를 막대그래프로 표시한다.
  # 이 K개 숫자가 실제 거리 계산에 사용된다.
  output$score_bars <- renderPlot({
    # 업로드 사진이 아직 없으면 PCA 점수를 계산하지 않는다.
    req(!is.null(selected()))
    z <- query_scores(selected_x(), input$K)
    d <- data.frame(PC = seq_along(z), Score = z, Direction = ifelse(z >= 0, "Positive", "Negative"))
    print(ggplot(d, aes(PC, Score, fill = Direction)) + geom_col(width = .82) +
      geom_hline(yintercept = 0) +
      labs(x = "Principal component", y = "Score"))
  }, res = 110)

  # 서로 다른 K로 복원한 사진을 비교해 K의 영향을 시각화한다.
  output$rebuild_plot <- renderPlot({
    x <- selected_x()
    # 작은 K부터 최대 K까지 넓게 비교하고, 기본 K와 현재 선택값도 포함한다.
    ks <- unique(sort(c(1L, 10L, 25L, DEFAULT_K, 70L, 100L, as.integer(input$K))))
    # 계산해 둔 최대 PC 개수를 넘는 비교값은 제외한다.
    ks <- ks[ks <= max_pcs]
    # 원본 이미지 한 칸과 K별 복원 이미지 칸 수를 합한다.
    panels <- length(ks) + 1
    # 한 줄에 최대 네 개의 이미지를 배치한다.
    cols <- min(4, panels)
    old <- par(mfrow = c(ceiling(panels / cols), cols), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(x, "Original")
    for (k in ks) {
      plot_shoe(reconstruct(x, k), sprintf("K=%d", k))
    }
  }, res = 110)

  # 전체 픽셀의 총분산을 기준으로 하며, 저장한 PC 100개끼리 재정규화하지 않는다.
  # 전체 분산 대비 PC별 비율을 누적하고, 선택한 K의 위치를 강조한다.
  output$variance_summary <- renderText({
    # 슬라이더의 K값이 준비된 뒤 계산한다.
    req(input$K)
    # PC1부터 각 PC까지 설명 분산을 차례대로 더한다.
    cumulative <- cumsum(catalog$explained)
    sprintf("K = %d: cumulative explained variance = %.2f%%", input$K, 100 * cumulative[input$K])
  })

  # 선택한 K와 관계없이 전체 100개 PC의 누적 곡선을 그리고 현재 위치를 강조한다.
  output$cumulative_variance <- renderPlot({
    # 슬라이더의 K값이 준비된 뒤 계산한다.
    req(input$K)
    # 가로축의 PC 개수와 세로축의 누적 설명 분산을 표로 만든다.
    d <- data.frame(K = seq_along(catalog$explained), Variance = cumsum(catalog$explained))
    k <- as.integer(input$K)
    # 현재 K까지 누적한 설명 분산 비율 하나를 선택한다.
    fraction <- d$Variance[k]
    # 선택한 K 외에 표시할 기본 가로축 눈금이다.
    regular_ticks <- c(20, 40, 60, 80)
    # 현재 K와 8 미만으로 가까운 기본 눈금을 빼서 글자가 겹치지 않게 한다.
    ticks <- sort(unique(c(1, max_pcs, k, regular_ticks[abs(regular_ticks - k) >= 8])))
    print(
      ggplot(d, aes(K, Variance)) +
        geom_line(colour = "#3478A5", linewidth = 1) +
        # 현재 선택한 K의 위치에 세로 안내선을 그린다.
        geom_vline(xintercept = k, linetype = "dashed", colour = "#B64B24") +
        # 현재 K의 누적 설명 분산 높이에 가로 안내선을 그린다.
        geom_hline(yintercept = fraction, linetype = "dotted", colour = "#B64B24") +
        # 현재 K와 누적 비율이 만나는 지점을 점으로 표시한다.
        annotate("point", x = k, y = fraction, colour = "#B64B24", size = 3) +
        # 현재 K와 백분율을 점 위에 표시하되 그래프 위쪽을 넘지 않도록 위치를 제한한다.
        annotate("label", x = k, y = min(0.96, fraction + 0.09),
                 label = sprintf("K = %d | %.2f%%", k, 100 * fraction),
                 # 큰 K에서는 라벨을 왼쪽으로 펼쳐 오른쪽 경계를 벗어나지 않게 한다.
                 hjust = if (k > max_pcs / 2) 1 else 0, colour = "#B64B24") +
        # 계산한 PC 범위 안에서 가로축 눈금을 표시한다.
        scale_x_continuous(limits = c(1, max_pcs), breaks = ticks) +
        # 전체 분산 기준인 0~100% 범위를 유지한다. PC100에서 100%가 되도록 바꾸지 않는다.
        scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1)) +
        labs(x = "Number of principal components (K)", y = "Cumulative explained variance") +
        theme_minimal(base_size = 12)
    )
  }, res = 110)

  # ---- Our Shoes 탭의 반응형 계산과 출력 ----------------------------------
  # 라벨이 있는 팀 사진 전체에 대해 K=1~100 각각의 정답 수와 정확도를 계산한다.
  our_k_accuracy <- reactive({
    labelled <- our_info[!is.na(our_info$category), , drop = FALSE]
    validate(need(nrow(labelled) > 0, "No labelled team photos yet."))

    correct <- matrix(FALSE, nrow = nrow(labelled), ncol = max_pcs)
    catalogue_scores <- catalog$scores[, seq_len(max_pcs), drop = FALSE]

    withProgress(message = "Evaluating all Our Shoes photos for K = 1–100", value = 0, {
      for (i in seq_len(nrow(labelled))) {
        x <- read_shoe(labelled$path[i])
        query <- query_scores(x, max_pcs)
        # 각 주성분의 제곱 차이를 누적해 모든 K의 거리를 한 번에 만든다.
        differences <- sweep(catalogue_scores, 2, query, "-")
        cumulative_squared_distance <- t(apply(differences^2, 1, cumsum))

        for (k in seq_len(max_pcs)) {
          # 제곱 거리의 순서는 거리의 순서와 같으므로 제곱근 계산은 생략한다.
          top_rows <- order(cumulative_squared_distance[, k])[1:5]
          top_categories <- catalog$metadata$category[top_rows]
          votes <- table(factor(top_categories, levels = categories))
          tied_categories <- names(votes)[votes == max(votes)]
          prediction <- top_categories[which(top_categories %in% tied_categories)[1]]
          correct[i, k] <- identical(prediction, labelled$category[i])
        }
        incProgress(1 / nrow(labelled))
      }
    })

    correct_n <- colSums(correct)
    data.frame(
      K = seq_len(max_pcs),
      Correct = as.integer(correct_n),
      Total = nrow(labelled),
      Accuracy = correct_n / nrow(labelled)
    )
  })

  output$our_k_accuracy_summary <- renderText({
    d <- our_k_accuracy()
    default <- d[d$K == DEFAULT_K, ]
    best_accuracy <- max(d$Accuracy)
    best_k <- d$K[d$Accuracy == best_accuracy]
    sprintf(
      "Across %d team photos: K = %d classified %d/%d correctly (%.1f%%). Highest accuracy: %.1f%% at K = %s.",
      default$Total, DEFAULT_K, default$Correct, default$Total,
      100 * default$Accuracy, 100 * best_accuracy, paste(best_k, collapse = ", ")
    )
  })

  output$our_k_accuracy_plot <- renderPlot({
    d <- our_k_accuracy()
    default <- d[d$K == DEFAULT_K, ]
    print(
      ggplot(d, aes(K, Accuracy)) +
        geom_line(colour = "#3478A5", linewidth = 1) +
        geom_point(colour = "#3478A5", size = 1.8) +
        geom_vline(xintercept = DEFAULT_K, linetype = "dashed", colour = "#B64B24") +
        geom_point(data = default, colour = "#B64B24", size = 3) +
        scale_x_continuous(limits = c(1, max_pcs), breaks = c(1, 20, 40, 60, 80, 100)) +
        scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
        labs(x = "Number of principal components (K)",
             y = "Accuracy across all team photos",
             caption = sprintf("Dashed line and orange point: default K = %d", DEFAULT_K)) +
        theme_minimal(base_size = 12)
    )
  }, res = 110)

  # 선택한 팀 사진에 해당하는 our_info 한 행을 반환한다.
  our_selected <- reactive({
    # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
    validate(need(nrow(our_info) > 0, "Add team photos to our_shoes/ and restart."))
    row <- match(input$our_file, our_info$file)
    # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
    validate(need(!is.na(row), "Choose a team photo."))
    our_info[row, , drop = FALSE]
  })

  # 같은 사진을 여러 번 읽고 검색하지 않도록 정보, 픽셀, 결과를 한 번에 묶는다.
  our_bundle <- reactive({
    info <- our_selected()
    x <- read_shoe(info$path)
    list(info = info, x = x, result = find_matches(x, input$K, true_label = info$category))
  })

  # 카테고리가 파일명에 적힌 팀 사진을 현재 K로 하나씩 예측한다.
  # 같은 결과를 정확도 문장과 전체 결과 표에서 함께 사용한다.
  team_results <- reactive({
    # 파일명에서 올바른 정답 종류를 얻은 팀 사진만 평가한다.
    labelled <- our_info[!is.na(our_info$category), , drop = FALSE]
    # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
    validate(need(nrow(labelled) > 0, "No labelled team photos yet."))

    # 각 사진에 같은 전처리와 검색을 적용해 사진별 예측 결과를 만든다.
    rows <- lapply(seq_len(nrow(labelled)), function(i) {
      x <- read_shoe(labelled$path[i])
      # 현재 K로 Top 5를 검색하고 실제 종류와 예측을 비교한다.
      match_result <- find_matches(x, input$K, true_label = labelled$category[i])

      data.frame(
        Photo = labelled$file[i],
        Actual = labelled$category[i],
        Predicted = match_result$prediction,
        # 명확히 TRUE일 때만 정답으로 기록하고 나머지는 오답으로 기록한다.
        Result = if (isTRUE(match_result$correct)) "Correct" else "Incorrect",
        # 문자열을 factor로 자동 변환하지 않고 문자형 그대로 보관한다.
        stringsAsFactors = FALSE
      )
    })

    # 사진별 한 행짜리 표들을 위아래로 이어 전체 평가표를 만든다.
    do.call(rbind, rows)
  })

  # 맞힌 사진 수, 전체 사진 수, 백분율을 화면 상단에 한 줄로 표시한다.
  output$team_accuracy <- renderText({
    results <- team_results()
    # 정답으로 표시된 사진 수를 센다.
    correct_n <- sum(results$Result == "Correct")
    # 평가에 포함된 전체 사진 수이다.
    total_n <- nrow(results)
    # 정답 사진 수를 전체 사진 수로 나눈 뒤 100을 곱해 정확도(%)를 구한다.
    accuracy <- 100 * correct_n / total_n

    sprintf(
      "Team Test Accuracy (K=%d): %d/%d correct (%.1f%%)",
      input$K, correct_n, total_n, accuracy
    )
  })

  # 오답 사진을 먼저 놓고, 실제값과 예측값을 이미지 제목에 함께 표시한다.
  # 빨간 테두리는 오답, 초록 테두리는 정답을 뜻한다.
  output$our_gallery <- renderPlot({
    results <- team_results()
    # 오답(FALSE)을 먼저, 정답(TRUE)을 나중에 놓고 같은 결과 안에서는 파일명순으로 정렬한다.
    results <- results[order(results$Result == "Correct", results$Photo), ]
    n <- nrow(results)
    # 한 줄에 최대 네 개의 이미지를 배치한다.
    cols <- min(4, n)
    old <- par(
      mfrow = c(ceiling(n / cols), cols),
      mar = c(1, 1, 5, 1),
      cex.main = 1.25
    )
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))

    for (i in seq_len(n)) {
      # 평가표의 파일명에 해당하는 원본 사진 경로를 찾는다.
      photo_row <- match(results$Photo[i], our_info$file)
      # 정답에는 초록색, 오답에는 빨간색 테두리를 사용한다.
      border_colour <- if (results$Result[i] == "Correct") "darkgreen" else "firebrick3"
      image_title <- sprintf(
        "%s\n%s -> %s",
        results$Photo[i], results$Actual[i], results$Predicted[i]
      )

      plot_shoe(
        read_shoe(our_info$path[photo_row]),
        image_title
      )
      # 그림의 기존 테두리 위에 정오답 색상의 굵은 테두리를 덧그린다.
      box(col = border_colour, lwd = 4)
    }
  }, res = 105)

  # 선택 팀 사진의 예측과 정답 여부를 일반 텍스트로 표시한다.
  output$our_status <- renderText({
    b <- our_bundle()
    r <- b$result
    status <- if (is.na(r$correct)) {
      "Filename has no recognized category."
    } else if (r$correct) {
      "Correct prediction"
    } else {
      paste("Incorrect - actual:", b$info$category)
    }
    paste("Prediction:", r$prediction, "|", status)
  })

  # Shoe Search와 같은 순서로 팀 사진, 평균, 복원, Best match를 보여준다.
  output$our_match_plot <- renderPlot({
    b <- our_bundle()
    old <- par(mfrow = c(1, 4), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(b$x, "Our shoe")
    plot_shoe(catalog$mean, "Average shoe")
    plot_shoe(reconstruct(b$x, input$K), sprintf("Rebuilt (K=%d)", input$K))
    plot_shoe(
      read_shoe(b$result$top$path[1]),
      sprintf("Best: %04d (%s)", b$result$top$id[1], b$result$top$category[1])
    )
  }, res = 110)

  # 선택 팀 사진과 가까운 카탈로그 Top 5를 일반 Shiny 표로 표시한다.
  output$our_top5 <- renderTable({
    shown <- our_bundle()$result$top[, c("id", "category", "distance")]
    # 거리순으로 정렬된 Top 5에 1~5위 순위 열을 추가한다.
    shown <- cbind(Rank = 1:5, shown)
    # 표시용 거리만 소수 셋째 자리까지 반올림하며 검색 순서에는 영향을 주지 않는다.
    shown$distance <- round(shown$distance, 3)
    shown
  }, striped = TRUE, spacing = "xs", rownames = FALSE)

  # ---- Data 1: 곡별 최초 차트 진입 지도와 반복 경로 ----------------------------
  diffusion_rows <- reactive({
    req(entries_ready, input$diffusion_track)
    d <- chart_entries[chart_entries$track_uri == input$diffusion_track, , drop = FALSE]
    d[order(d$first_chart_date_in_window), , drop = FALSE]
  })

  output$diffusion_date_ui <- renderUI({
    d <- diffusion_rows()
    dates <- sort(unique(d$first_chart_date_in_window))
    req(length(dates) > 0)
    if (length(dates) == 1) return(p(sprintf("모든 국가가 %s에 동시에 처음 관찰됐습니다.", format(dates))))
    sliderInput("diffusion_date", "지도에 표시할 마지막 진입일", min = min(dates), max = max(dates),
                value = max(dates), timeFormat = "%Y-%m-%d", width = "100%")
  })

  output$diffusion_map <- renderPlotly({
    d <- diffusion_rows()
    reveal <- if (is.null(input$diffusion_date)) max(d$first_chart_date_in_window) else as.Date(input$diffusion_date)
    shown <- d[d$first_chart_date_in_window <= reveal, , drop = FALSE]
    shown$iso3 <- unname(iso3_of[shown$country])
    shown <- shown[!is.na(shown$iso3), , drop = FALSE]
    shown$days <- as.numeric(shown$first_chart_date_in_window - min(d$first_chart_date_in_window))
    plot_ly(shown, type = "scattergeo", locations = ~iso3, locationmode = "ISO-3", mode = "markers",
            marker = list(size = 10, color = ~days, colorscale = "Viridis", showscale = TRUE,
                          colorbar = list(title = "첫 진입 후 일수")),
            text = ~paste0(country, "<br>최초 관찰일 ", first_chart_date_in_window), hoverinfo = "text") %>%
      layout(title = paste0(input$diffusion_track, " · ", format(reveal), "까지 관찰된 국가 (",
                            nrow(shown), "개 시장, ", length(unique(d$first_chart_date_in_window)), "개 진입 날짜)"),
             geo = GEO_LAYOUT, margin = list(l = 0, r = 0, t = 55, b = 0))
  })

  output$diffusion_table <- renderTable({
    d <- diffusion_rows()
    data.frame(`곡 URI` = d$track_uri, 시장 = d$country, `최초 관찰일` = format(d$first_chart_date_in_window), check.names = FALSE)
  }, striped = TRUE, spacing = "xs")

  repeated_routes <- reactive({
    req(network_ready, input$chart_route_min, input$chart_route_n)
    d <- chart_routes[chart_routes$chart_transition_tracks >= input$chart_route_min, , drop = FALSE]
    head(d[order(d$chart_transition_tracks, decreasing = TRUE), , drop = FALSE], input$chart_route_n)
  })

  output$chart_route_map <- renderPlotly({
    d <- repeated_routes()
    fig <- plot_ly()
    for (i in seq_len(nrow(d))) {
      fig <- add_geo_route(fig, d$source_market[i], d$target_market[i], "#4385BE",
                           max(0.6, min(5, log1p(d$chart_transition_tracks[i]) / 1.5)), 0.45,
                           sprintf("%s<br>전이 곡 수: %s", d$route_label[i], format(d$chart_transition_tracks[i], big.mark = ",")))
    }
    fig %>% layout(title = "선 두께는 해당 방향으로 관찰된 전이 곡 수", geo = GEO_LAYOUT, margin = list(l = 0, r = 0, t = 50, b = 0))
  })

  output$chart_route_table <- renderTable({
    d <- repeated_routes()
    data.frame(경로 = d$route_label, `전이 곡 수` = d$chart_transition_tracks, check.names = FALSE)
  }, striped = TRUE, spacing = "xs")

  # ---- Data 2: 방향 전이 네트워크 -------------------------------------------
  # 5,112개 경로 목록은 서버 쪽 selectize로 보내 초기 화면을 가볍게 한다.
  observe({
    req(network_ready)
    updateSelectizeInput(session, "mobility_route", choices = route_choices, selected = route_choices[1], server = TRUE)
  })

  filtered_routes <- reactive({
    req(network_ready)
    d <- chart_routes
    if (!identical(input$mobility_market, "전체")) d <- d[d$source_market == input$mobility_market | d$target_market == input$mobility_market, , drop = FALSE]
    if (!identical(input$mobility_quadrant, "전체")) d <- d[d$quadrant == input$mobility_quadrant, , drop = FALSE]
    if (!identical(input$region_pair, "전체")) {
      parts <- strsplit(input$region_pair, " → ", fixed = TRUE)[[1]]
      d <- d[d$source_region == parts[1] & d$target_region == parts[2], , drop = FALSE]
    }
    d
  })

  output$stream_qap_table <- renderTable({
    data.frame(`첫 진입일 스트리밍 구간` = stream_qap$stream_group, `곡 수` = format(stream_qap$songs, big.mark = ","),
               방향쌍 = format(stream_qap$directed_pairs, big.mark = ","), `전이가 있는 방향쌍` = format(stream_qap$pairs_with_chart_transition, big.mark = ","),
               `부분 QAP r` = fmt_r(stream_qap$observed_partial_qap_r), p = fmt_p(stream_qap$qap_two_sided_p), check.names = FALSE)
  }, striped = TRUE, spacing = "xs")

  output$mobility_qap_summary <- renderUI({
    fluidRow(
      column(4, wellPanel(h5("전체 표본 QAP 부분 r (필터와 무관)"), h3(fmt_r(qap_summary$observed_partial_qap_r[1])))),
      column(4, wellPanel(h5("전체 표본 QAP p (999회 순열)"), h3(fmt_p(qap_summary$qap_two_sided_p[1])))),
      column(4, wellPanel(h5("현재 필터의 방향쌍 (기술 통계)"), h3(sprintf("%s / 5,112", format(nrow(filtered_routes()), big.mark = ","))))),
      column(12, p("QAP 수치는 70개 시장·4,830쌍 전체에 대한 검정입니다. 필터한 부분 표본을 다시 검정한 값이 아닙니다."))
    )
  })

  output$mobility_scatter <- renderPlotly({
    d <- filtered_routes()
    validate(need(nrow(d) > 0, "현재 필터에 해당하는 방향쌍이 없습니다."))
    p <- plot_ly(d, x = ~migration_flow_log1p, y = ~log_transitions, color = ~region_type, colors = REGION_TYPE_COLORS,
                 type = "scatter", mode = "markers", source = "route_scatter", customdata = ~route_label,
                 # 점 크기는 전체 72개 시장의 최대 전이 곡 수를 기준으로 고정해 필터 사이에서도 비교 가능하게 한다.
                 marker = list(opacity = 0.6, line = list(width = 0),
                               size = 4 + 14 * sqrt(d$chart_transition_tracks / max(chart_routes$chart_transition_tracks))),
                 text = ~paste0(route_label, "<br>추정 이주량 ", format(round(migration_flow_estimate, 1), big.mark = ","),
                                "<br>전이 곡 수 ", format(chart_transition_tracks, big.mark = ","), "<br>", quadrant),
                 hoverinfo = "text") %>%
      layout(title = "방향 국가쌍별 이주 추정량과 차트 전이 (점을 클릭하면 아래 지도에 표시)",
             xaxis = list(title = "모델 추정 이주량 · log(1+x)"), yaxis = list(title = "차트 전이 곡 수 · log(1+x)"),
             legend = list(orientation = "h", y = 1.05))
    event_register(p, "plotly_click")
  })

  observeEvent(event_data("plotly_click", source = "route_scatter"), {
    label <- event_data("plotly_click", source = "route_scatter")$customdata[[1]]
    if (!is.null(label)) updateSelectizeInput(session, "mobility_route", choices = route_choices, selected = label, server = TRUE)
  })

  selected_edge <- reactive({
    req(network_ready, input$mobility_route)
    edge <- chart_routes[chart_routes$route_label == input$mobility_route, , drop = FALSE]
    req(nrow(edge) == 1)
    edge
  })

  output$mobility_route_map <- renderPlotly({
    edge <- selected_edge()
    fig <- plot_ly()
    if (isTRUE(input$route_context)) {
      ctx <- head(filtered_routes()[order(filtered_routes()$chart_transition_tracks, decreasing = TRUE), , drop = FALSE], 25)
      for (i in seq_len(nrow(ctx))) {
        fig <- add_geo_route(fig, ctx$source_market[i], ctx$target_market[i], "#8AA9C1", 1 + ctx$log_transitions[i] / 3, 0.35,
                             sprintf("%s<br>전이 곡 수 %s", ctx$route_label[i], format(ctx$chart_transition_tracks[i], big.mark = ",")))
      }
    }
    reverse_label <- paste(edge$target_market, edge$source_market, sep = " → ")
    fig <- add_geo_route(fig, edge$target_market, edge$source_market, "#7A7A7A", 2, 0.8,
                         sprintf("역방향 %s<br>전이 곡 수 %s", reverse_label, format(edge$reverse_transitions, big.mark = ",")),
                         dash = "dot", name = paste("역방향", reverse_label))
    fig <- add_geo_route(fig, edge$source_market, edge$target_market, "#E45756", 4, 1,
                         sprintf("%s<br>전이 곡 수 %s<br>추정 이주량 %s", edge$route_label, format(edge$chart_transition_tracks, big.mark = ","),
                                 format(round(edge$migration_flow_estimate, 1), big.mark = ",")),
                         arrow = TRUE, name = paste("선택", edge$route_label))
    fig %>% layout(title = paste0("선택 경로 ", edge$route_label, " · 2017–2022"), geo = GEO_LAYOUT,
                   margin = list(l = 0, r = 0, t = 50, b = 0), legend = list(orientation = "h", y = 0))
  })

  output$mobility_route_values <- renderTable({
    edge <- selected_edge()
    reverse_label <- paste(edge$target_market, edge$source_market, sep = " → ")
    data.frame(
      항목 = c("차트 전이 곡 수", "모델 추정 이주량 (2017–2022 평균)", "관측/기대 전이 비율", "UN 지역", "경로 유형", "QAP 표본"),
      `선택 경로` = c(format(edge$chart_transition_tracks, big.mark = ","), format(round(edge$migration_flow_estimate, 1), big.mark = ","),
                  if (is.na(edge$obs_exp_ratio)) "계산 불가(기대값 0)" else sprintf("%.2f", edge$obs_exp_ratio),
                  paste(edge$source_region, "→", edge$target_region), edge$quadrant,
                  if (edge$in_qap_sample) "포함" else "QAP 표본 밖 (BY·IL)"),
      역방향 = c(format(edge$reverse_transitions, big.mark = ","), format(round(edge$reverse_migration, 1), big.mark = ","), "", "", "", ""),
      check.names = FALSE
    ) %>% setNames(c("항목", edge$route_label, paste("역방향", reverse_label)))
  }, striped = TRUE, spacing = "xs")

  output$region_ratio_bar <- renderPlotly({
    d <- regional_summary
    d$label <- ifelse(d$comparison == "within_region", "지역 내", "지역 간")
    plot_ly(d, x = ~label, y = ~median_observed_expected_ratio, type = "bar",
            marker = list(color = unname(REGION_TYPE_COLORS[d$label])),
            text = ~sprintf("중앙 %.2f<br>기대 초과 %.1f%%", median_observed_expected_ratio, 100 * pairs_above_expected), textposition = "outside",
            hovertext = ~sprintf("%s<br>방향쌍 %s<br>관측 전이 %s", label, format(directed_pairs, big.mark = ","), format(observed_transitions, big.mark = ",")),
            hoverinfo = "text") %>%
      layout(title = "방향쌍 관측/기대 비율의 중앙값", yaxis = list(title = "관측 ÷ 기대", range = c(0, 1.5)), xaxis = list(title = ""),
             shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 1, y1 = 1, line = list(dash = "dash", color = "#333"))),
             annotations = list(list(xref = "paper", x = 1, y = 1, text = "기대 = 관측 (1.0)", showarrow = FALSE, yanchor = "bottom", xanchor = "right")))
  })

  output$region_heatmap <- renderPlotly({
    m <- route_region_matrix
    if (identical(input$heat_metric, "count")) {
      z <- log10(m$observed); labels <- format(m$observed, big.mark = ",")
      colorscale <- "Blues"; zmid <- NULL; zrange <- range(z)
      colorbar <- list(title = "전이 곡 수", tickvals = 2:5, ticktext = c("100", "1천", "1만", "10만"))
    } else {
      z <- log2(m$ratio); labels <- sprintf("%.2f", m$ratio)
      limit <- max(abs(z), na.rm = TRUE)
      colorscale <- list(c(0, "#2166AC"), c(0.5, "#F7F7F7"), c(1, "#B2182B")); zmid <- 0; zrange <- c(-limit, limit)
      colorbar <- list(title = "관측/기대", tickvals = log2(c(0.5, 0.75, 1, 1.5, 2)), ticktext = c("0.5", "0.75", "1.0", "1.5", "2.0"))
    }
    hover <- sprintf("%s → %s<br>방향쌍 %s<br>관측 전이 %s<br>기대 전이 %s<br>관측/기대 %.2f", m$source_region, m$target_region,
                     format(m$pairs, big.mark = ","), format(m$observed, big.mark = ","), format(round(m$expected), big.mark = ","), m$ratio)
    selected <- if (identical(input$region_pair, "전체")) NULL else strsplit(input$region_pair, " → ", fixed = TRUE)[[1]]
    p <- plot_ly(x = m$target_region, y = m$source_region, z = z, type = "heatmap", source = "region_heat",
                 colorscale = colorscale, zmid = zmid, zmin = zrange[1], zmax = zrange[2], colorbar = colorbar,
                 text = hover, hoverinfo = "text", xgap = 2, ygap = 2) %>%
      add_annotations(x = m$target_region, y = m$source_region, text = labels, showarrow = FALSE, font = list(size = 11, color = "#111")) %>%
      layout(title = "출발 지역(세로) × 도착 지역(가로) · 셀을 클릭하면 위 지역쌍 필터에 적용",
             xaxis = list(title = "도착 UN 지역", type = "category"), yaxis = list(title = "출발 UN 지역", type = "category", autorange = "reversed"),
             shapes = if (is.null(selected)) list() else list(list(type = "rect", xref = "x", yref = "y",
                       x0 = match(selected[2], sort(unique(m$target_region))) - 1.5, x1 = match(selected[2], sort(unique(m$target_region))) - 0.5,
                       y0 = match(selected[1], sort(unique(m$source_region))) - 1.5, y1 = match(selected[1], sort(unique(m$source_region))) - 0.5,
                       line = list(color = "#111", width = 3))))
    event_register(p, "plotly_click")
  })

  observeEvent(event_data("plotly_click", source = "region_heat"), {
    ev <- event_data("plotly_click", source = "region_heat")
    if (!is.null(ev$x) && !is.null(ev$y)) updateSelectInput(session, "region_pair", selected = paste(ev$y, ev$x, sep = " → "))
  })

  output$role_scatter <- renderPlotly({
    s <- route_strength[route_strength$total_strength > 0, , drop = FALSE]
    lo <- max(1, 0.8 * min(s$out_strength, s$in_strength)); hi <- 1.2 * max(s$out_strength, s$in_strength)
    p <- plot_ly(s, x = ~out_strength, y = ~in_strength, type = "scatter", mode = "markers+text", text = ~market,
                 textposition = "top center", textfont = list(size = 9), source = "role_scatter", customdata = ~market,
                 marker = list(size = ~6 + 24 * sqrt(total_strength / max(total_strength)), color = ~balance, cmin = -1, cmax = 1,
                               colorscale = list(c(0, IN_COLOR), c(0.5, "#EEEEEE"), c(1, OUT_COLOR)), showscale = TRUE,
                               colorbar = list(title = "(out−in)/(out+in)"), line = list(width = 0.5, color = "#555")),
                 hovertext = ~sprintf("%s<br>out %s<br>in %s<br>균형 %.2f", market, format(out_strength, big.mark = ","), format(in_strength, big.mark = ","), balance),
                 hoverinfo = "text") %>%
      add_trace(x = c(lo, hi), y = c(lo, hi), type = "scatter", mode = "lines", line = list(dash = "dash", color = "#999"),
                hoverinfo = "skip", inherit = FALSE, showlegend = FALSE) %>%
      layout(title = "점 크기 = 총 연결량, 색 = in/out 균형 (점을 클릭하면 국가 선택)", showlegend = FALSE,
             xaxis = list(title = "out-strength (먼저 관찰된 전이 곡 수, log)", type = "log"),
             yaxis = list(title = "in-strength (나중에 관찰된 전이 곡 수, log)", type = "log"))
    event_register(p, "plotly_click")
  })

  observeEvent(event_data("plotly_click", source = "role_scatter"), {
    market <- event_data("plotly_click", source = "role_scatter")$customdata[[1]]
    if (!is.null(market) && market %in% route_markets) updateSelectInput(session, "role_country", selected = market)
  })

  role_routes <- reactive({
    req(network_ready, input$role_country, input$role_country != "선택 안 함")
    top_routes <- function(d) head(d[order(d$chart_transition_tracks, decreasing = TRUE), , drop = FALSE], input$role_top_n)
    list(incoming = top_routes(chart_routes[chart_routes$target_market == input$role_country, , drop = FALSE]),
         outgoing = top_routes(chart_routes[chart_routes$source_market == input$role_country, , drop = FALSE]))
  })

  output$role_map <- renderPlotly({
    # BY·IL은 전이가 0이라 균형을 정의할 수 없으므로 색칠하지 않는다.
    s <- route_strength[!is.na(route_strength$balance), , drop = FALSE]
    fig <- plot_ly(type = "choropleth", locations = s$iso3, z = s$balance, zmin = -1, zmax = 1, text = s$market,
                   colorscale = list(c(0, IN_COLOR), c(0.5, "#EEEEEE"), c(1, OUT_COLOR)), marker = list(line = list(color = "#FFF")),
                   colorbar = list(title = "in ← → out", len = 0.6),
                   hovertext = sprintf("%s<br>out %s<br>in %s<br>균형 %.2f", s$market, format(s$out_strength, big.mark = ","), format(s$in_strength, big.mark = ","), s$balance),
                   hoverinfo = "text")
    title <- "국가별 in/out 균형"
    if (!identical(input$role_country, "선택 안 함")) {
      r <- role_routes()
      for (i in seq_len(nrow(r$incoming))) {
        e <- r$incoming[i, ]
        fig <- add_geo_route(fig, e$source_market, e$target_market, IN_COLOR, 1 + e$log_transitions / 2.5, 0.8,
                             sprintf("들어오는 %s<br>전이 곡 수 %s", e$route_label, format(e$chart_transition_tracks, big.mark = ",")), arrow = TRUE)
      }
      for (i in seq_len(nrow(r$outgoing))) {
        e <- r$outgoing[i, ]
        fig <- add_geo_route(fig, e$source_market, e$target_market, OUT_COLOR, 1 + e$log_transitions / 2.5, 0.8,
                             sprintf("나가는 %s<br>전이 곡 수 %s", e$route_label, format(e$chart_transition_tracks, big.mark = ",")), arrow = TRUE)
      }
      title <- paste0(title, " · ", input$role_country, ": 파랑=들어오는, 주황=나가는")
    }
    fig %>% layout(title = title, geo = GEO_LAYOUT, margin = list(l = 0, r = 0, t = 40, b = 0))
  })

  output$role_summary <- renderUI({
    req(!identical(input$role_country, "선택 안 함"))
    s <- route_strength[route_strength$market == input$role_country, ]
    if (is.na(s$balance)) return(p(sprintf("%s: 차트 진입 기록이 없어 강도가 0입니다.", s$market)))
    p(sprintf("%s: out-strength %s · in-strength %s · 균형 %.2f", s$market, format(s$out_strength, big.mark = ","), format(s$in_strength, big.mark = ","), s$balance))
  })

  route_table <- function(d) data.frame(경로 = d$route_label, `전이 곡 수` = d$chart_transition_tracks,
                                        `추정 이주량` = round(d$migration_flow_estimate, 1), `UN 지역` = d$region_type, check.names = FALSE)
  output$role_in_title <- renderUI({ req(!identical(input$role_country, "선택 안 함")); h4(sprintf("%s로 들어오는 경로 (먼저 관찰된 국가 → %s)", input$role_country, input$role_country)) })
  output$role_out_title <- renderUI({ req(!identical(input$role_country, "선택 안 함")); h4(sprintf("%s에서 나가는 경로 (%s → 나중에 관찰된 국가)", input$role_country, input$role_country)) })
  output$role_in_table <- renderTable(route_table(role_routes()$incoming), striped = TRUE, spacing = "xs")
  output$role_out_table <- renderTable(route_table(role_routes()$outgoing), striped = TRUE, spacing = "xs")

  exception_block <- function(case) {
    d <- route_exceptions[route_exceptions$case == case, , drop = FALSE]
    if (!identical(input$mobility_market, "전체")) d <- d[d$source_market == input$mobility_market | d$target_market == input$mobility_market, , drop = FALSE]
    d
  }
  exception_table <- function(d) data.frame(경로 = d$route_label, `전이 곡 수` = d$chart_transition_tracks, `추정 이주량` = round(d$migration_flow_estimate, 1),
                                            `출발 지역` = d$source_region, `도착 지역` = d$target_region, check.names = FALSE)
  observe({
    req(network_ready)
    updateSelectInput(session, "exc_high_migration_pick", choices = c("선택" = "", exception_block("high_migration_low_chart_transition")$route_label))
    updateSelectInput(session, "exc_high_chart_pick", choices = c("선택" = "", exception_block("high_chart_transition_low_migration")$route_label))
  })
  for (pick in c("exc_high_migration_pick", "exc_high_chart_pick")) local({
    id <- pick
    observeEvent(input[[id]], {
      if (nzchar(input[[id]])) updateSelectizeInput(session, "mobility_route", choices = route_choices, selected = input[[id]], server = TRUE)
    })
  })
  output$exc_high_migration_title <- renderText(sprintf("이주 추정량은 큰데 전이는 적은 경로 · %d개", nrow(exception_block("high_migration_low_chart_transition"))))
  output$exc_high_chart_title <- renderText(sprintf("전이는 많은데 이주 추정량은 작은 경로 · %d개", nrow(exception_block("high_chart_transition_low_migration"))))
  output$mobility_high_migration <- renderTable(exception_table(exception_block("high_migration_low_chart_transition")), striped = TRUE, spacing = "xs")
  output$mobility_high_chart <- renderTable(exception_table(exception_block("high_chart_transition_low_migration")), striped = TRUE, spacing = "xs")

  # ---- Data 2: 국가별 차트 유사성 ------------------------------------------
  similarity_view <- reactive({
    req(similarity_ready, input$similarity_outcome)
    d <- chart_similarity
    d$similarity <- d[[input$similarity_outcome]]
    d$log_migration <- log1p(d$bilateral_migration_flow)
    d$pair <- paste(d$country_a, d$country_b, sep = " ↔ ")
    d$is_focus <- d$country_a == input$similarity_country | d$country_b == input$similarity_country
    d
  })
  similarity_mode_label <- reactive(if (identical(input$similarity_outcome, "mean_monthly_jaccard")) "포함" else "제외")

  output$chart_similarity_qap <- renderTable({
    req(similarity_ready)
    d <- chart_similarity_qap
    data.frame(
      현재 = ifelse(d$outcome == input$similarity_outcome, "●", ""),
      유사도 = ifelse(d$outcome == "mean_monthly_jaccard", "공통곡 포함", "공통곡 제외"),
      `검정 효과` = ifelse(d$effect_tested == "geographic_distance", "거리 (이주량·언어·지역·차트 규모 차이 통제)", "이주량 (거리·언어·지역·차트 규모 차이 통제)"),
      `부분 QAP r` = fmt_r(d$partial_qap_r), p = fmt_p(d$qap_two_sided_p), 국가쌍 = format(d$pairs, big.mark = ","), check.names = FALSE
    )
  }, striped = TRUE, spacing = "xs")

  output$chart_similarity_scatter <- renderPlotly({
    d <- similarity_view()
    focus <- input$similarity_country
    hover <- function(x) sprintf("%s<br>유사도 %.3f<br>거리 %s km<br>양방향 추정 이주량 %s<br>비교 월 %d<br>주요 언어 공유 %s",
                                 x$pair, x$similarity, format(round(x$geographic_distance_km), big.mark = ","),
                                 format(round(x$bilateral_migration_flow, 1), big.mark = ","), x$months_compared, x$shared_major_language)
    shown <- if (identical(focus, "전체")) d else d[d$is_focus, , drop = FALSE]
    fig <- plot_ly()
    if (!identical(focus, "전체")) {
      rest <- d[!d$is_focus, , drop = FALSE]
      fig <- fig %>% add_trace(data = rest, x = ~geographic_distance_km, y = ~similarity, type = "scatter", mode = "markers",
                               name = "다른 국가쌍", marker = list(color = "#D5D8DC", size = 5), text = hover(rest), hoverinfo = "text")
    }
    fig %>% add_trace(data = shown, x = ~geographic_distance_km, y = ~similarity, type = "scatter", mode = "markers",
                      name = if (identical(focus, "전체")) "국가쌍" else focus, text = hover(shown), hoverinfo = "text",
                      marker = list(size = if (identical(focus, "전체")) 6 else 9, opacity = 0.85, color = shown$log_migration,
                                    colorscale = "Viridis", cmin = sim_mig_range[1], cmax = sim_mig_range[2], showscale = TRUE,
                                    colorbar = list(title = "양방향 추정 이주량<br>log(1+x)"),
                                    line = list(width = if (identical(focus, "전체")) 0 else 0.5, color = "#333"))) %>%
      layout(title = sprintf("국가 간 거리와 월별 차트 Jaccard 평균 · 공통곡 %s (두 모드 축·색 범위 동일)", similarity_mode_label()),
             xaxis = list(title = "국가 간 거리(km)", range = c(0, sim_x_max)), yaxis = list(title = "월별 차트 Jaccard 유사도 평균", range = c(0, sim_y_max)),
             showlegend = !identical(focus, "전체"), legend = list(orientation = "h", y = 1.05))
  })

  similarity_top <- reactive({
    req(!identical(input$similarity_country, "전체"), input$similarity_top_n)
    focus <- input$similarity_country
    d <- similarity_view()
    d <- d[d$is_focus, , drop = FALSE]
    d$other_country <- ifelse(d$country_a == focus, d$country_b, d$country_a)
    focus_first <- d$country_a == focus
    d$lon_focus <- ifelse(focus_first, d$longitude_a, d$longitude_b); d$lat_focus <- ifelse(focus_first, d$latitude_a, d$latitude_b)
    d$lon_other <- ifelse(focus_first, d$longitude_b, d$longitude_a); d$lat_other <- ifelse(focus_first, d$latitude_b, d$latitude_a)
    head(d[order(d$similarity, decreasing = TRUE), , drop = FALSE], input$similarity_top_n)
  })

  output$chart_similarity_map <- renderPlotly({
    d <- similarity_top()
    focus <- input$similarity_country
    fig <- plot_ly()
    for (i in seq_len(nrow(d))) {
      fig <- fig %>% add_trace(type = "scattergeo", mode = "lines", lon = c(d$lon_focus[i], d$lon_other[i]), lat = c(d$lat_focus[i], d$lat_other[i]),
        line = list(width = 1 + 8 * d$similarity[i] / sim_y_max, color = "#3C78A8"), opacity = 0.6, showlegend = FALSE, hoverinfo = "text",
        text = sprintf("%s ↔ %s<br>유사도 %.3f<br>거리 %s km<br>추정 이주량 %s<br>비교 월 %d", focus, d$other_country[i], d$similarity[i],
                       format(round(d$geographic_distance_km[i]), big.mark = ","), format(round(d$bilateral_migration_flow[i], 1), big.mark = ","), d$months_compared[i]))
    }
    fig %>% add_trace(type = "scattergeo", mode = "markers+text", lon = d$lon_other, lat = d$lat_other, text = d$other_country, textposition = "top center",
                      marker = list(size = 10, color = d$similarity, colorscale = "Blues", cmin = 0, cmax = sim_y_max, showscale = TRUE, colorbar = list(title = "유사도")),
                      hovertext = sprintf("%s · 유사도 %.3f", d$other_country, d$similarity), hoverinfo = "text", showlegend = FALSE) %>%
      layout(title = sprintf("%s와 차트 구성이 비슷한 상위 %d개국 · 공통곡 %s", focus, nrow(d), similarity_mode_label()),
             geo = GEO_LAYOUT, margin = list(l = 0, r = 0, t = 45, b = 0))
  })

  output$chart_similarity_top_pairs <- renderTable({
    d <- similarity_top()
    data.frame(국가 = d$other_country, 유사도 = round(d$similarity, 3), `거리(km)` = round(d$geographic_distance_km),
               `양방향 추정 이주량` = round(d$bilateral_migration_flow, 1), `주요 언어 공유` = d$shared_major_language,
               `비교 월` = d$months_compared, check.names = FALSE)
  }, striped = TRUE, spacing = "xs")

  # ---- AI 탭의 정적 표 ------------------------------------------------------
  # 팀이 실제로 수행한 AI 활용과 검토 내용을 표로 표시한다.
  output$ai_table <- renderTable(data.frame(
    Tab = c("Shoe Search", "Explain PCA", "Our Shoes", "Data 1 · Chart diffusion", "Data 2 · Networks"),
    `What AI did` = c(
      "AI generated the code for image preprocessing, PCA-based similarity search, Top 5 matching, and category prediction.",
      "AI generated the code for the required PCA visualizations in Steps 1–6 and the additional cumulative explained variance graph.",
      "AI generated the code for image preprocessing, PCA-based similarity search, Top 5 matching, category prediction, and team test accuracy visualization.",
      "AI implemented the interactive chart-entry map, date selector, directed transition map and route filters using precomputed Spotify chart data.",
      "AI implemented the directed-transition scatterplot linked to the route map, UN region heatmap filter, country in/out-strength views, exception routes, and the chart-similarity comparison with fixed axes."
    ),
    `What we did` = c(
      "We unpacked the end-to-end PCA code using the concepts learned in class and verified each stage. To make the prediction process easier to understand, we added Top 5 images, category-vote and tie-break explanations, reorganized the results, and compared K values using our team photos before choosing K=42 as the default.",
      "We followed the instructor’s requirements for Steps 1–6. After discussing visualization options with our teammates, we chose to add a cumulative explained variance graph to help users understand how much variation is retained as K increases.",
      "We collected 12 real shoe photos and tested K values from 1 to 100. Although K=42 achieved the highest category classification accuracy (83.3%), we discovered that some Best Matches looked visually different from the input shoes. Through this observation, we identified a limitation of the model, as classification accuracy alone does not fully reflect visual similarity.",
      "We chose the question of how songs appear across country charts and reviewed first-entry dates and simultaneous arrivals as the event definition.",
      "We compared the derived chart-transition network with estimated international mobility and interpreted QAP as an association, not a causal effect."
    ), check.names = FALSE
  ))
  # 팀원별 AI 사용 성찰을 표로 표시한다.
  output$ai_reflection <- renderTable(data.frame(
    Member = team_members,
    # 각 팀원 이름에 맞는 성찰 내용을 선택한다.
    Reflection = ifelse(
      team_members == "Juwon Lee",
      paste(
        "AI was helpful at the beginning because it produced a working version of the Shoe Search code and connected preprocessing, PCA, distance calculation, and prediction all at once. However, because many steps were written together, I did not fully understand the role of each part at first. I went through the code again using what I had learned in class and checked how each step affected the output. We also felt that a table of IDs and distances was not enough to understand the result, so I added the Top 5 images and category votes. This made it easier to see why the model produced a particular prediction.",
        "One part I questioned was the explanation of K. AI initially made it sound as though using more principal components would generally improve performance, with increased computation being the main disadvantage. This did not match my understanding of PCA, since PCA preserves overall variation but does not directly try to separate categories. When we compared different K values using our team photos, the accuracy did not continuously improve as K increased. This helped me understand that explained variance, reconstruction quality, and classification accuracy are different. We chose K=42 because it performed best on our 12 photos, although I understand that this is only a provisional choice based on a small dataset. I learned that AI can provide a useful starting point, but I still need to question its explanations and check them against both course concepts and actual results.",
        sep = "\n\n"
      ),
      ifelse(
        team_members == "Moona Cho",
        paste(
          "AI helped me follow the PCA code and explain the Explain PCA tab. However, at K = 42, Explain PCA Step 7 showed 83.44%, while Our Shoes showed 83.3%, which initially made me question whether there was a calculation error. After reviewing the code, I understood that the first value measured the proportion of total variation retained across the catalogue images, while the second measured prediction accuracy on our team’s photos.",
          "This experience helped me understand that PCA preserves differences between images, but those differences do not necessarily help distinguish shoe categories. Since variation in background or lighting can also be retained, I learned to interpret explained variance and prediction accuracy separately. I also realized the importance of checking AI explanations against the code and course concepts, rather than relying on them alone, so that I can explain the results in my own words.",
          sep = "\n\n"
        ),
        ifelse(
          team_members == "Jiwon Hyung",
          paste(
            "AI helped me turn my ideas into working graphs quickly, but I still had to review how the results were presented. In the country reach comparison chart, the largest proportion was about 26 percent while the vertical axis extended to 100 percent, so I adjusted the scale to make the differences clearer. AI also added several checks and conditions when a simple install.packages() call would have been enough for our setup. I went through these steps and removed unnecessary code, which taught me that more complicated code is not always better. While preparing the shoe photos, I also noticed that their orientation could affect predictions, although I could not align every photo consistently.",
            "Working on Data 1 helped me understand why the mean and median should be considered together. Average country reach increased across duration groups, but the median remained one country in every group, showing that a higher average does not necessarily describe the typical song. I also learned that what we display in a chart can differ from what we include in the calculation. We hid songs reaching only one country in the comparison chart but kept them in the denominator so the bars still represented shares of all songs in each group. Through this experience, I learned that AI can make implementation faster, but clear presentation and accurate interpretation still depend on my own judgment.",
            sep = "\n\n"
          ),
          ifelse(
            team_members == "Seungyeon Yoo",
          paste(
            "AI was helpful in developing our R Shiny application, especially for writing code for image preprocessing, shoe search using PCA, and data visualization. However, some of the code generated by AI had errors, so we had to fix them through testing and debugging. I also worked on resolving file path and package compatibility issues. For Data 1, we came up with our own research question, decided how to group the Spotify data, and chose graphs and statistics to make the comparisons clear and meaningful.",
            "Through this project, I learned that getting the code to run successfully does not necessarily mean the model performs well. We tested different K values from 1 to 100 using 12 shoe photos and found that K=42 correctly classified 10 of them. This showed me that classification accuracy alone cannot fully capture visual similarity. Working on Data 1 also taught me that choosing the right visualizations and interpreting the results are just as important as writing code. In the end, I learned the importance of solving problems independently, checking results from AI, and making my own analytical decisions rather than simply trusting the output.",
            sep = "\n\n"
          ),
            ifelse(
              team_members == "Kamelia Daddi",
              "Due to illness, I was unable to participate in this assignment.",
              ""
            )
          )
        )
      )
    ),
    # 공백이나 문장부호가 있는 표의 열 이름을 R이 임의로 바꾸지 않게 한다.
    check.names = FALSE
  ))
}

# 위에서 정의한 화면(ui)과 계산 로직(server)을 결합해 Shiny 앱 객체를 만든다.
shinyApp(ui, server)
  
