# 下載按鈕（kitDesign::kit_download_button()）測試共用的小工具

# 按下載：kitDesign::kit_test_download()（testServer 的假 session 不會真的註冊，kitDesign 存在 userData）
# id：模組裡用不含 namespace 的 id；kit_server 層用完整 id（如 "score-fixed_dl"）
kit_test_download <- function(session, id) kitDesign::kit_test_download(session, id)

# 下載回來的檔案路徑
kit_test_download_file <- function(session, id) kit_test_download(session, id)$content$file

# 下載的檔名（註冊時的檔名，也就是網址最後一段、標頭與 download 屬性用的名字；不寫檔）
kit_test_download_name <- function(session, id) {
  kitDesign::kit_test_download(session, id, write = FALSE)$filename
}

# HTML 裡某個 id 的下載按鈕的屬性值。kitDesign 0.5.2 起按鈕是 <button>，網址與檔名在
# data-kit-href、data-kit-download；這裡照舊用 "href"、"download" 來問
kit_link_attr <- function(html, id, attr) {
  attr <- switch(attr, href = "data-kit-href", download = "data-kit-download", attr)
  tag <- regmatches(html, regexpr(paste0('<(a|button) [^>]*id="', id, '"[^>]*>'), html))
  value <- sub(paste0('.*\\s', attr, '="([^"]*)".*'), "\\1", tag)
  gsub("&amp;", "&", value, fixed = TRUE)
}

file_bytes <- function(path) readBin(path, "raw", file.size(path))

# zip 裡每個檔的位元組（zip 本身帶時間，不直接比）
zip_bytes <- function(path) {
  dir <- withr::local_tempdir()
  files <- utils::unzip(path, exdir = dir)
  stats::setNames(lapply(files, file_bytes), basename(files))
}

# testServer 裡：先畫出下載鈕（output$<id>_ui），再按下載，回傳檔案路徑
kit_test_dl_file <- function(output, session, id) {
  output[[paste0(id, "_ui")]]
  kit_test_download_file(session, id)
}

# 同上，讀成表
kit_test_dl_csv <- function(output, session, id) {
  readr::read_csv(kit_test_dl_file(output, session, id), show_col_types = FALSE)
}

# 下載的圖是 PNG 嗎（檔頭的 8 個位元組）
is_png <- function(path) {
  identical(readBin(path, "raw", 8), as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
}
