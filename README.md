# Matrix Studio v0.2.0

[English](README.en.md)

Matrix Studio 是 Windows 11 x64 的離線矩陣與線性代數工具。WinUI 3 圖形介面和命令列共用同一套 F# 運算核心。

[下載 v0.2.0](https://github.com/Kaido-MSVC/Matrix-Studio/releases/tag/v0.2.0)

![新版 WinUI 3 矩陣工作區，結果已送回矩陣 B](docs/images/matrix-studio-zh-TW.png)

## 系統需求與安裝方式

- GUI 目標為 Windows 11 x64，組建 22000 以上。最終 Portable 實測環境為組建 26200。兩份 ZIP 都隨附 .NET 11 執行階段，組合版另隨附 Windows App SDK 元件。
- 將組合 Portable ZIP 完整解壓縮到同一資料夾，啟動 `GUI/MatrixStudio.exe`，或從命令列執行 `CLI/matrixstudio-cli.exe`。CLI-only ZIP 在解壓目錄根目錄提供 `matrixstudio-cli.exe`。GUI 語言、主題與視窗偏好設定存放在 `%LOCALAPPDATA%\Matrix Studio`。
- `MatrixStudio-v0.2.0-win-x64.msi` 提供英文安裝精靈，採全機安裝，預設位置為 `%ProgramFiles%\Matrix Studio`。精靈含授權接受頁、自訂目錄、開始功能表捷徑及可選桌面捷徑。已安裝 v0.1.0 時直接升級，沿用原安裝路徑。實測結果見[驗收報告](docs/VALIDATION.md)。
- 應用程式支援繁體中文、英文及日文。預設跟隨系統顯示語言，也可在 GUI 設定中手動切換。

## GUI 與運算

點選矩陣上的尺寸按鈕可調整大小。方向鍵、Tab 與 Enter 可在儲存格間移動，Shift 搭配方向鍵可選取連續區塊。貼上從選取範圍的左上角開始，可依內容擴充矩陣。工作區檔儲存 A／B、運算模式、運算及參數。可查看步驟、將結果送回 A／B、匯出報告，以及瀏覽本次工作階段的計算歷程。

- 矩陣運算涵蓋加減、相乘、純量乘除、冪次、轉置、反矩陣、偽逆、行列式、秩、跡、範數、條件數、Hadamard 與 Kronecker 積。可產生零、全一、單位、對角、隨機、對稱、三角及 Hilbert 矩陣。
- 向量運算涵蓋加減、縮放、內積、外積、叉積、長度、正規化、夾角、投影及正交化。
- 線性方程式涵蓋一般求解、高斯消去、高斯–喬登消去、REF、RREF 與最小平方法。矩陣分解支援 LU、QR、Cholesky、SVD 與特徵值分解。

### 視覺化與結果檢視

- **2D 變換**：輸入 2 × 2 線性或 3 × 3 齊次矩陣，或套用旋轉、縮放、剪切、鏡射、平移預設，畫面同時顯示原始與變換後的網格、i／j 基底向量和範例圖形，並標示行列式、面積倍率、方向翻轉與奇異矩陣。射影變換遇到 w 接近 0 的點時，線段在無窮遠處斷開並顯示提示。滾輪縮放、拖曳平移，按兩下或 0 鍵重設。
- **熱力圖**：依數值為矩陣 A、B 或最近一次結果的每個元素上色，可切換線性與對稱對數色階，游標移到格子上可看數值。空白或非數值的格子以灰色顯示並提示。
- **運算統計**：結果區與計算歷程顯示運算耗時、輸入尺寸、運算模式、顯示精度、相對殘差與警告數量。
- **大結果呈現**：輸出超過 100,000 格時，結果區改顯示尺寸、最大值、最小值、Frobenius 範數（浮點數模式）與耗時，並可直接以熱力圖檢視。複製與 CSV／JSON 匯出仍包含完整數值。
- **取消**：按下取消後畫面立即恢復，結果不會寫入。無法中斷的函式庫呼叫在背景跑完之前，不能開始新的計算。

浮點數模式接受整數、小數和科學記號。精確分數模式接受整數、分數及有限小數，可用於矩陣加減乘、純量乘除、冪次、轉置、反矩陣、行列式、秩、跡、Hadamard 積、列消去及線性求解。設定中的顯示精度只影響預覽。CSV、TSV、JSON 匯出與送回 A／B 使用可回讀的數值表示。

## CLI

```powershell
.\matrixstudio-cli.exe --help
.\matrixstudio-cli.exe multiply --a A.csv --b B.tsv --output C.csv --format csv
.\matrixstudio-cli.exe rref --input A.csv --mode exact --steps --format json
.\matrixstudio-cli.exe solve --a A.csv --b B.csv --tolerance 1e-12 --report
.\matrixstudio-cli.exe random --rows 4 --columns 4 --min -5 --max 5 --seed 17
.\matrixstudio-cli.exe transpose --batch jobs.json --format tsv
```

一般 JSON 矩陣格式為巢狀陣列，例如 `[[1,"2/3"],[3,4]]`。純文字可使用空格、定位字元或逗號分隔。批次 JSON 為最多 100 組工作，例如 `[{"a":"A.csv","output":"A-transposed.tsv"}]`，同一批次共用一個運算及其命令列參數。相對路徑以清單所在目錄為準。清單代表檔案操作指令，請在執行前確認來源及路徑。輸出檔預設禁止覆寫，`--force` 啟用覆寫。退出碼為 0（成功）、2（參數）、3（輸入／輸出）、4（運算）、130（取消）。聯立方程式無解是有效的數學結果。

## 數值條件

- 數值矩陣最多每軸 2,000、共 1,000,000 個儲存格。SVD 完整分解等會配置方陣的運算另受中間矩陣維度限制。精確模式最多 64 × 64，分數分子或分母最多 16,384 位元。
- LU 與特徵值分解須為方陣。QR 與 SVD 接受長方陣。Cholesky 須為對稱正定矩陣。特徵值與向量可以是複數。
- 浮點數的秩、偽逆與一般求解採相對容差。逐步求解以消去法顯示實際列運算。病態資料可能對容差或所用方法敏感。最小平方法提供最小範數解。
- 步驟快照上限為 150 份，每份最多 256 個儲存格。取消後結果立即捨棄，但進行中的第三方函式庫呼叫會在背景跑完，期間不能開始新的計算。
- 矩陣、工作區檔案讀寫上限為 32 MiB。結果視窗分頁預覽，超過 100,000 格改顯示摘要，完整資料可複製及匯出。

## 建置與候選檔

```powershell
dotnet restore MatrixStudio.sln --locked-mode
dotnet build MatrixStudio.sln -c Release -p:Platform=x64
dotnet test MatrixStudio.sln -c Release -p:Platform=x64
.\packaging\Build-Release.ps1 -OutputDirectory artifacts/local-rebuild
.\packaging\Build-Msi.ps1 -OutputDirectory artifacts/local-rebuild
```

工具鏈使用 .NET SDK 11.0.100、C# 15、F#、Windows App SDK 2.7.0、Math.NET Numerics 5.0.0 及 MSTest。MSI 建置另需 WiX 7.0.1 及同版 UI 擴充套件。產物的 `SHA256SUMS.txt` 是本機候選檔驗收清單。

[驗收結果與限制](docs/VALIDATION.md) · [安全審查](docs/SECURITY-AUDIT.md) · [第三方授權](THIRD-PARTY-NOTICES.txt) · [版本紀錄](CHANGELOG.md)

Matrix Studio 自有程式碼採 [MIT](LICENSE)。各第三方元件依自己的條款散布。使用或再散布隨附的 Microsoft 元件前，請閱讀並同意適用條款。[第三方授權](THIRD-PARTY-NOTICES.txt)
