# doi-layer-hang-loat – LISP đổi layer hàng loạt

Lệnh: **`DLEHL`** hoặc **`DOILAYERHANGLOAT`**. Chạy trên AutoCAD và ZWCAD, bản vẽ đang mở.

## Cách nạp
1. Gõ `APPLOAD`, chọn `doi-layer-hang-loat.lsp` (muốn tự nạp mỗi lần mở CAD thì thêm vào *Startup Suite*).
2. Gõ `DLEHL`.

## Cách dùng
1. Ô **Mẫu layer đích** (mặc định `G-*`): danh sách bên phải chỉ hiện layer khớp mẫu; bên trái hiện các layer còn lại (layer "rác" cần đổi). Tick *Hiện tất cả layer* nếu muốn gom cả giữa các layer `G-` với nhau.
2. Chọn một hoặc nhiều layer nguồn, chọn **Layer đích** (hoặc gõ **tên layer mới**), bấm **Thêm vào danh sách**. Lặp lại cho các nhóm khác.
   - Gõ tên mới chưa có + chỉ 1 layer nguồn → **đổi tên** layer.
   - Gõ tên mới chưa có + nhiều layer nguồn → tạo layer mới (thuộc tính lấy từ layer nguồn đầu tiên) rồi gom.
3. (Tùy chọn) **Nạp CSV...**: bảng `layer cu,layer moi` (dấu `,` `;` hoặc Tab). Xem `bang-doi-chieu-mau.csv`.
4. Chọn chế độ thuộc tính đối tượng:
   - **Theo layer đích, giữ thuộc tính riêng**: đối tượng ByLayer sẽ theo layer đích; đối tượng đã gán màu/nét riêng giữ nguyên.
   - **Toàn bộ theo layer đích**: đưa màu, linetype, lineweight của đối tượng về ByLayer.
   - **Giữ lại thuộc tính của layer cũ** (chọn Màu / Linetype / Lineweight): đối tượng đang ByLayer được gán cứng giá trị của layer cũ để nhìn không đổi.
5. **Xóa layer thừa**: chạy `-PURGE` layer sau khi đổi. Tick *Giữ lại layer theo mẫu đích* để không xóa các layer `G-*` đang rỗng. Tick *Purge cả block không dùng* nếu còn layer bị giữ bởi block không dùng.
6. OK. Kết quả và các layer chưa xóa được in ra dòng lệnh. Toàn bộ thao tác là **1 lần UNDO**.

## Phạm vi xử lý
Model, mọi Layout, bên trong mọi định nghĩa block (cả block lồng nhau, block dim), attribute của block. Bỏ qua xref và layer phụ thuộc xref (`xref|layer`). Layer bị khóa được mở tạm rồi khóa lại.

## Trạng thái
- 2026-12-13: bản đầu, chưa chạy thử trên CAD thật. Cần người dùng thử trên bản vẽ mẫu ở AutoCAD và ZWCAD.
