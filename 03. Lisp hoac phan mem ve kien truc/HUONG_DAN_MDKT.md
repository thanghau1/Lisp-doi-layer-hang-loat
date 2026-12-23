# MDKT - vẽ mặt đứng từ mặt bằng (không cần SketchUp)

**Nạp:** mở bản vẽ có mặt bằng + khung/block mẫu → APPLOAD (hoặc kéo thả) `MDKT.lsp` → gõ `MDKT`.
Chỉ cần 1 file `MDKT.lsp` (đã nhúng sẵn helpers). Chưa chạy thử trong CAD (viết/kiểm ngoặc ngoài CAD) — nếu lỗi, gửi lại `MDKT.log` (nằm cạnh file DWG).

## Các bước (mỗi câu hỏi có giá trị đề xuất, Enter = nhận, số làm tròn 10 mm)
1. Số tầng cần vẽ. Với mỗi tầng: window chọn mặt bằng tầng đó, pick 2 góc mép nhà (TRÁI rồi PHẢI, đứng ngoài nhà nhìn vào; nên bắt đúng góc cột, cùng vị trí ở mọi tầng).
2. Cao độ: sân/vỉa hè, sàn từng tầng, sàn mái, dày khối đua K, dày bản ban công B, cao lan can, cao bậc tam cấp.
3. Phần đưa ra nhận diện được (K = khối đua có tường/loggia, B = ban công, T = thềm/bậc): sửa theo STT nếu sai.
4. Cửa: cao cửa đi, bệ cửa sổ, cao cửa sổ, cao lỗ loggia, độ cao cung vòm, **bề rộng phào cửa**, **chiều dày đắp phào** (luôn hỏi). Bảng ô cửa nhận diện (D/S/L, thêm V nếu vòm): sửa theo STT hoặc 0 để thêm.
5. Mái (bằng+tường chắn / dốc nhìn hồi / dốc nhìn phía dốc / không), phào đỉnh, phào ngang tại sàn.
6. Tên mặt đứng, tỉ lệ, số tờ, tên trục, cao độ ghi 2 bên, cột chia dim → pick điểm ±0.000 → vẽ.

Kết quả: layer G-*, mọi đối tượng ByLayer; cửa chỉ vẽ nét bao + phào chỉ (cửa vòm dùng ARC); dim 3 lớp A3-N, leader/dim trên G-Dim; mốc cao độ dạng tam giác; phần đưa ra có nét chân (đáy). Sau đó bạn sửa chi tiết, rồi chạy MCKT (đợt sau) đọc mặt bằng + mặt đứng đã sửa.
Dữ liệu lưu cho MCKT: `MDKT_du_lieu.lsp` cạnh file DWG.
