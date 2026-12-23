# ELECTRIC_TOOLS
  ```
         BO LISP DIEN & THANG MANG CAP - ELECTRIC TOOLS PRO
         BAN DANH CHO: AutoCAD/ZWCAD (2013 - 2026+)
         File khoi dong duy nhat: startup_electric.lsp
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

2. DANH SACH LENH TAT
------------------------------------------------------------------------
  [THANG MANG CAP]   T4, T4E, T4M, T4S, T4P, T4X, T4Z, T4TK
  [ONG DIEN & DEN]   EE, FM, FMR, CHB, TKDIEN, LXX
  [BLOCK DIEN NHANH] T1, T2, T3
  [QUAN LY GOI]      ELEC_HELP, ELEC_SETPATH, ELEC_STARTUP, ELEC_RELOAD, ELEC_UNLOAD

3. GO BO
------------------------------------------------------------------------
  Keo tha GO_BO_KHOI_AUTOCAD/ZWCAD.lsp vao CAD (go menu, Startup Suite, Support Path).
