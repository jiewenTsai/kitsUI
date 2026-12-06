# 圖的顏色（KIT 設計語言 3.9）：類別色用色盲友善的 Okabe–Ito。
# 靜態圖照 kits 畫的顏色（也是 Okabe–Ito），kitsUI 不換色；kitsUI 自己畫的點（偏移把關圖）用下面的角色色。
# 圖上的字（標題、軸、圖例）照 kits 畫的英文；資料裡的名字（題號、世代、量尺、領域）照原樣。

# 不是類別、也不是中性的點：黑
KIT_CHART_INK <- "#000000"

#' 有意思的顏色（不是依序取色）：偏移把關圖的點
#'
#' 固定在題庫的值是藍、偏移換成新版本是朱紅、其他原因固定在題庫的值是綠；
#' 沒有判斷的步驟是中性的灰；其他是黑。
#' @noRd
kit_chart_role <- function(role) {
  switch(
    role,
    fixed = kitDesign::kit_chart_colors()[["blue"]],
    moved = kitDesign::kit_chart_colors()[["vermillion"]],
    kept = kitDesign::kit_chart_colors()[["green"]],
    unjudged = kitDesign::kit_chart_neutral(),
    KIT_CHART_INK
  )
}
