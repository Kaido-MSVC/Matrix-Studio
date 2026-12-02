# Matrix Studio v0.1.0 驗收

Windows 11 x64 組建 26200 上的 Release 建置為 0 警告、0 錯誤。13 項 Core、CLI 與 GUI ViewModel 測試通過。正式附件沿用已驗收的應用程式檔案。組合 Portable 與 MSI 管理映像的 714 檔逐檔相符，CLI-only 的 215 個程式檔與組合版 CLI 相符。

- Portable 實測涵蓋 GUI 矩陣逐格結果、步驟、結果回填、繁中／英文／日文切換，以及 CLI 的浮點與精確運算、退出碼及預設輸出保護。
- 英文 MSI 通過 WiX ICE。C 槽全新安裝驗證 UAC、開始功能表與桌面捷徑、GUI／CLI 執行及解除安裝。D 槽測試使用獨立英文 0.0.9 封裝驗證升級、原路徑保留、降版阻擋、失敗回復及解除安裝。偏好和測試工作區的雜湊相符。
- C／D 槽部分升級與解除安裝的 `InstallFinalize` 日誌記錄 `Config.Msi` 的 1321／2911。實測的檔案、註冊與回復結果已核對。確切根因尚未確認，乾淨 Windows 環境對照留待日後。MSI 未簽署。
- 封裝附有專案 MIT 授權及適用的第三方原廠條款。完整 MSI 精靈設有 Microsoft 條款接受頁。ZIP 與無介面 MSI 部署的同意方式、下游散布義務及適用 REDIST 清單的版本範圍，請見[第三方聲明](../THIRD-PARTY-NOTICES.txt)。

附件與 SHA-256 校驗清單位於 [v0.1.0 Release](https://github.com/Kaido-MSVC/Matrix-Studio/releases/tag/v0.1.0)。安全審查仍有隔離驗證限制。[安全審查](SECURITY-AUDIT.md)
