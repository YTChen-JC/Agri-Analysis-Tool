# ==============================================================================
# 農藝試驗分析一鍵啟動腳本
# ==============================================================================

# 1. 確保 output 資料夾存在
if (!dir.exists("output")) {
  dir.create("output")
  message("已建立 output 資料夾以存放報告。")
}

# 2. 準備時間戳記與檔名
# 格式：AgriReport_yyyymmdd_hh:mm.html
time_stamp <- format(Sys.time(), "%Y%m%d_%H%M")
report_name <- paste0("AgriReport_", time_stamp, ".html")
final_path <- file.path("output", report_name)

# 3. 執行 Render
message("--------------------------------------------------")
message("正在產出報告：", report_name)
message("儲存路徑：", final_path)
message("--------------------------------------------------")

tryCatch({
  quarto::quarto_render(
    input = "Agri_Report_CRD_RCBD.qmd",
    output_file = report_name  # 指定產出的檔名
  )
  
  # 4. 將產出的檔案移動到 output 資料夾
  if (file.exists(report_name)) {
    file.rename(from = report_name, to = final_path)
  }
  
  # 5. 自動開啟最新的報告
  if (file.exists(final_path)) {
    message("\n[成功] 分析完成！")
    browseURL(final_path)
  }
  
}, error = function(e) {
  message("\n[錯誤] 執行失敗：", e$message)
})
