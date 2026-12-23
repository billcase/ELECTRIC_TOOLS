# ELECTRIC TOOLS PRO
  ```
         BO LISP DIEN & THANG MANG CAP - ELECTRIC TOOLS PRO
         BAN DANH CHO: AutoCAD/ZWCAD (2013 - 2026+)
         File khoi dong duy nhat: electric_tools.lsp
	     Tel/ Email: 0985600078/ Ngocbach@gmail.com
------------------------------------------------------------------------
0. CAU TRUC THU MUC
------------------------------------------------------------------------
  ELECTRIC_TOOLS\
     startup_electric_autocad.lsp    <- file khoi dong cho autocad
	 startup_electric_ZWcad.lsp      <- file khoi dong cho zwcad
	 electric_tools.lsp              <- file load cac lenh chinh cua tools
	 GO_BO_KHOI_AUTOCAD.lsp          <- go bo tu dong cho autocad
	 GO_BO_KHOI_ZWCAD.lsp            <- go bo tu dong cho zwcad
     ELECTRIC_TOOLS.cuix             <- menu + toolbar (co san icon ben trong)
     CAI_DAT_AUTOCAD.bat             <- cai dat tu dong cho autocad
	 CAI_DAT_ZWCAD.bat               <- cai dat tu dong cho zwcad
     GO_CAI_DAT.bat                  <- go bo TOOLS khoi autocad va zwcad
	 PackageContents.xml             <- file chuẩn cho autocad
     icon\                           <- icon PNG (tu tao / tu giai nen neu thieu)
     lisp\                           <- electric.lsp, dtray.lsp, support_tray.lsp, H000097..99, LXX ...
     ELECTRIC\                       <- cac block .dwg
------------------------------------------------------------------------
*. INNO_ELECTRIC_TOOLS\              <- Cấu hình đóng gói thành bộ cài bằng inno setup.
     SOURCE                           <- chép mã nguồn vào đây (tất cả file nằm trong thư mục ELECTRIC_TOOLS\)

1. CAI DAT
------------------------------------------------------------------------
  CACH 1 (KHUYEN DUNG) - Click dup CAI_DAT_AUTOCAD.bat Hoạc CAI_DAT_ZWCAD.bat
     + Mo lai AutoCAD: tu chay startup_electric_ZWCAD/AUTOCAD.lsp (khong can APPLOAD).
  CACH 2 Nếu cách 1 không được dùng cách này: Khong dung bat: keo tha "startup_electric_autocad/ZWcad.lsp" vao ban ve 1 lan.
     File se tu dang ky Startup (khong can go ELEC_STARTUP).

  startup_electric_autocad/zwcad.lsp se TU DONG (khong can thao tac tay):
     + Them vao Support Path CHI 2 thu muc: ELECTRIC_TOOLS va ELECTRIC_TOOLS\icon
     + Them ELECTRIC_TOOLS\... vao Trusted Path
     + Tao thu muc icon\ va giai nen icon tu cuix neu thieu
     + Kiem tra menu: neu may chua co menu ELECTRIC_TOOLS thi tu nap:
          (a) ELECTRIC_TOOLS.cuix
          ->  (b) tu dung Menu [ELECTRIC] + Toolbar [ELECTRIC TOOLS] bang ActiveX
     + Dang ky Lazy-Load toan bo lenh

  Luu y: neu menu chua hien ngay, go ELEC_RELOAD hoac khoi dong lai CAD 1 lan
  (Support Path moi chi co hieu luc day du o phien lam viec ke tiep).

2. DANH SACH LENH TAT TRONG ELECTRIC TOOLS PRO
------------------------------------------------------------------------
Toàn bộ lệnh được tích hợp sẵn trên Menu Bar [ELECTRIC], Toolbar và Ribbon (AutoCAD)

I. Nhóm Thang Máng Cáp & Giá Đỡ (dtray.lsp, support_tray.lsp)

T4    : Vẽ thang / máng / trunking tự động (tự sinh cút 45/90, tê, chữ thập, côn thu)
T4E   : Chỉnh sửa tổng hợp phụ kiện & máng (Move / Size / Rotate / Flip)
T4M   : Di chuyển nhanh phụ kiện hoặc tuyến máng (tự động co giãn máng nối)
T4S   : Đổi kích thước nhanh máng / phụ kiện (tự động cập nhật phụ kiện 2 đầu)
T4P   : Rải giá đỡ thang máng cáp tự động theo khoảng cách & đầu mút
T4X   : Xem data thang máng cáp
T4Z   : Thay đổi data thang máng cáp (thay đổi cao độ)
T4TK  : Tính khối lượng thang máng và phụ kiện

II. Nhóm Ống Điện 1 Nét, Hộp Chia & Đèn (H000097 – H000099, LXX)

EE    : Vẽ hoặc gán dữ liệu XDATA ống điện 1 nét (D16 / D20 / D25 / D32 / D40...)
FM    : Nối 2 đường ống điện vuông góc (R=0), tự bắc cầu nếu 2 ống song song
FMR   : Nối 2 đường ống điện bo tròn góc theo bán kính R
CHB   : Tự động chèn hộp chia tại các nút giao & chia đoạn tuyến dài >= 15 m
TKDIEN: Thống kê khối lượng ống luồn dây & hộp chia ra bảng AutoCAD Table
LXX   : Tự động rải đèn chiếu sáng

III. Nhóm Chèn Block Điện Nhanh (electric.lsp)

T1    : Chèn hộp chia D20/D25, hộp chia lớn 80–235, đế âm, khớp nối ren, mặt cắt
T2    : Chèn phụ kiện thang / máng / trunking đơn lẻ
T3    : Chèn ổ cắm điện / mạng / TV / thoại, công tắc đơn & đôi

IV. Nhóm Lệnh Quản Lý Bộ Công Cụ

ELEC_HELP    : Mở hộp thoại xem nhanh bảng lệnh tắt & kiểm tra số lượng Block .dwg
ELEC_STARTUP : Đăng ký lại chế độ tự khởi động siêu nhẹ (electric_tools.lsp)

3. GO BO
------------------------------------------------------------------------
  Keo tha GO_BO_KHOI_AUTOCAD/ZWCAD.lsp vao CAD (go menu, Startup Suite, Support Path).
