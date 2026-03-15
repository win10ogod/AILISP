# AILISP

AILISP 是一個以 Rust 實作的靜態型別、同像性 Lisp 語言。它使用方括號 S-expression（`[ ... ]`）語法，降低多層括號造成的可讀性問題，同時保留 Lisp「程式即資料」的核心特性。

經過全面升級，AILISP 現在具備與 Python / Rust 媲美的完整語言特性，包含：
- **核心控制流**：`if`, `cond`, `while`, `for-each`, `match` (模式匹配)
- **錯誤處理**：`try`, `catch`, `throw`, `assert`
- **可變狀態**：`let`, `set!`, `vec-set`, `map-set`
- **豐富標準函式庫**：
  - 字串處理 (`string-append`, `substring`, `string-split`, `string-replace`, `string-index-of`, 等)
  - 集合操作 (`vec`, `vec-push`, `vec-pop`, `map`, `map-get`, `map-keys`, 等)
  - 數學運算 (`sin`, `cos`, `pow`, `sqrt`, `floor`, `random`, 等)
  - 檔案 I/O (`file-read`, `file-write`, `file-exists?`)
  - 型別檢查 (`int?`, `float?`, `str?`, `bool?`, `fn?`, `vec?`)
- **高階函數與閉包**：完整支援一級函數、詞法閉包、`map-fn`, `filter`, `fold`
- **巨集系統**：`defmacro`, `quote`, `quasiquote`, `unquote`, `unquote-splicing`
- **並行系統**：OS 執行緒 (`spawn`) 與頻道 (`chan`, `send`, `recv`)，支援安全跨執行緒閉包傳遞
- **記憶體管理**：精確的 Stop-the-world Mark-and-Sweep Garbage Collector

## 效能與架構

AILISP 由 Rust 建構，包含自製 Lexer, Parser, Macro Expander, Type Checker, Interpreter 與 GC。
- **編譯極快**：Release build 僅約 1.2MB
- **執行高效**：自舉直譯器（Mini-Lisp）在 AILISP 上執行 8 組測試僅需 ~60ms
- **跨平台**：支援 Linux, macOS, Windows

## 測試範例 (Examples)

專案包含 6 個展示 AILISP 強大能力的綜合測試範例：

1. **`calculator.al` (計算機程式)**
   - 實作完整的中綴表達式 (Infix) 轉後綴表達式 (RPN) 解析器
   - 支援括號、四則運算、運算子優先順序，並具備互動式 REPL 介面
2. **`tui.al` (UI 介面)**
   - 純 AILISP 實作的文字模式使用者介面 (TUI) 框架
   - 支援 ANSI 顏色控制、進度條渲染、表格繪製與視窗排版
3. **`turing.al` (圖靈完備性測試)**
   - 實作圖靈機模擬器 (二進位加法)
   - 實作 Lambda Calculus (Church Numerals)
   - 實作 Rule 110 細胞自動機與 Collatz 猜想
4. **`macros_advanced.al` (巨集系統範例)**
   - 展示強大的 AST 操作能力，實作 `swap!`, `repeat`, `assert-eq`, `time-it` 等進階巨集
   - 包含完整的 `quasiquote` 嵌套與展開測試
5. **`concurrency.al` (並行系統範例)**
   - 展示 `spawn` 與 `chan` 的多執行緒通訊
   - 實作 Fan-out/Fan-in 架構、Pipeline 處理、平行陣列加總與 Producer-Consumer 模式
6. **`bootstrap.al` (小型直譯器 / 自舉實作)**
   - 在 AILISP 中實作一個完整的 Mini-Lisp 直譯器
   - 包含自製 Tokenizer、Parser、AST 序列化與 Eval 引擎
   - 支援變數綁定、條件判斷、遞迴、以及**詞法閉包 (Lexical Closures)**

## 執行方式

```bash
# 啟動 REPL
./build/ailisp repl

# 執行程式
./build/ailisp run examples/calculator.al

# 型別檢查
./build/ailisp check examples/bootstrap.al

# 展開巨集
./build/ailisp expand examples/macros_advanced.al
```
