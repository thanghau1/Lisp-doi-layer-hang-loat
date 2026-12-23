# Bộ lệnh THANG – mặt bằng / mặt đứng / mặt cắt (V1, 15-12-2026)

**Nạp:** mở bản vẽ làm từ Form_cad → `APPLOAD` → chọn `THANG_MBMDMC.lsp` (nên thêm vào Startup Suite). Thiếu block thì lệnh tự nạp từ `Form_cad.dwg` (đặt cùng thư mục bản vẽ, hoặc khai báo đường dẫn ở SETUPMBMDMC > Chung).

| Lệnh | Tắt (đổi được) | Việc |
|---|---|---|
| SETUPMBMDMC | STH | Bảng thông số 7 tab: Chung, Text, Dim, Layer, Block, Lệnh tắt, Hướng dẫn. Lưu tự động, có nút Mặc định |
| VLTTHANG | LTT | Lưới trục + bóng `ky hieu truc` + dim lớp 2 (trục), lớp 3 (tổng) |
| VCOTTHANG | COTT | Cột tại mọi giao trục hoặc tại điểm chọn (G-Betong + hatch SOLID) |
| VTTHANG | TGT | Tường theo điểm hoặc theo trục: tự hợp góc L/T, trừ cột, hatch ANSI31 |
| CDTHANG | CDT | Cửa đi 1 hoặc 2 cánh: tự cắt lỗ tường, vẽ cánh + cung, ghi D1, D2… |
| CSTHANG | CST | Cửa sổ: cắt lỗ, nét kính, ghi S1, S2… |
| DTTHANG | DTT | Dim mặt bằng 3 lớp (chi tiết, trục, tổng), 1 hoặc 4 phía |
| CAOTHANG | CDOT | Cao độ: Coskhac trạng thái "Mat bang" (gõ số) hoặc "Mat dung, Mat cat" (pick ±0.000 rồi tự tính) |
| VMDTHANG, VMCTHANG, VMMTHANG, VCTTHANG | MDT, MCT, MMT, CTT | Mặt đứng, mặt cắt, mái, cầu thang: bản V2, V3 |

- Mọi chiều dài ký hiệu, text, dim nhập ở tỉ lệ 1:100; lệnh tự nhân theo tỉ lệ ở tab Chung (dim style tự chọn A3-N).
- Kích thước công trình làm tròn 10 mm. Đối tượng ByLayer, không đổi màu layer có sẵn.
- Thông số lưu ở `%APPDATA%\THANG_MBMDMC.cfg`.
- Chưa chạy thử trong CAD (mới kiểm tra ngoặc và logic). Lỗi gì anh chụp dòng lệnh gửi em.
