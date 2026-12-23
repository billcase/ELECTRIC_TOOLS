; ============================================================================
; INNO SETUP 6 SCRIPT - ELECTRIC TOOLS PRO (AutoCAD & ZWCAD)
; Luong cai dat:
;   - Trang 1: Thong tin bo Lisp (info_gioi_thieu.rtf)
;   - Trang 2: Danh sach cac lenh trong Lisp (info_cac_lenh.rtf)
;   - Trang 3: Chon thu muc cai dat (mac dinh C:\ELECTRIC_TOOLS)
;   - Trang 4: Cai dat file (tu dong loai tru file rac .bak, .mnr, zwcaddoc.lsp)
;   - Trang 5 (Ket thuc): Cho phep chon cai dat tu dong cho AutoCAD / ZWCAD
; ============================================================================

#define MyAppName      "ELECTRIC TOOLS PRO"
#define MyAppVersion   "1.2.0"
#define MyAppPublisher "Bill MEP Tools"
#define SourceDir      "D:\ELECTRIC_TOOLS-main\INNO_ELECTRIC_TOOLS\SOURCE"

[Setup]
AppId={{E4C7A8B1-52F9-4D8E-9A12-7B8C9D0E1F2A}
AppName={#MyAppName}
AppVersion={#MyAppVersion}
AppVerName={#MyAppName} {#MyAppVersion}
AppPublisher={#MyAppPublisher}
AppSupportPhone=0985600078
AppComments=Tel/Email: 0985600078 / Ngocbach@gmail.com
AppCopyright=Tel/Email: 0985600078 / Ngocbach@gmail.com
DefaultDirName=C:\ELECTRIC_TOOLS
DefaultGroupName={#MyAppName}
DisableProgramGroupPage=yes
; Tat WelcomePage de Trang 1 hien ngay Thong tin bo Lisp (wpInfoBefore), Trang 2 hien Cac lenh
DisableWelcomePage=yes
DisableDirPage=no
DirExistsWarning=no
InfoBeforeFile=info_gioi_thieu.rtf
OutputDir=Output
OutputBaseFilename=ELECTRIC_TOOLS_PRO_Setup_v{#MyAppVersion}
SetupIconFile=setup_icon.ico
UninstallDisplayIcon={app}\setup_icon.ico
WizardStyle=modern
WizardResizable=yes
WizardImageFile=wizard_sidebar.bmp
WizardSmallImageFile=wizard_header.bmp
Compression=lzma2/max
SolidCompression=yes
PrivilegesRequired=lowest
PrivilegesRequiredOverridesAllowed=dialog

[Languages]
; Mac dinh dung English cua Inno Setup (ho tro 100% moi may) + Viet hoa toan bo tieu de & nut nhan o [Messages]
Name: "english"; MessagesFile: "compiler:Default.isl"

[Messages]
SetupWindowTitle=Cài đặt %1
ButtonBack=< Quay lại
ButtonNext=Tiếp tục >
ButtonInstall=Cài đặt
ButtonCancel=Hủy
ButtonFinish=Hoàn tất
WizardInfoBefore=Thông tin bộ Lisp
InfoBeforeLabel=Giới thiệu bộ công cụ ELECTRIC TOOLS PRO (AutoCAD & ZWCAD)
InfoBeforeClickLabel=Nhấn "Tiếp tục" để xem danh sách các lệnh trong bộ Lisp.
WizardSelectDir=Chọn thư mục cài đặt
SelectDirLabel3=Chương trình sẽ cài đặt [name] vào thư mục bên dưới (khuyến nghị giữ mặc định C:\ELECTRIC_TOOLS).
SelectDirBrowseLabel=Nhấn "Tiếp tục" để chuyển sang bước cài đặt, hoặc bấm "Chọn thư mục..." để đổi vị trí.
ButtonBrowse=Chọn thư mục...
WizardReady=Sẵn sàng cài đặt
ReadyLabel1=Chương trình đã sẵn sàng cài đặt [name] lên máy tính của bạn.
ReadyLabel2a=Nhấn "Cài đặt" để bắt đầu, hoặc "Quay lại" để xem lại thông tin.
WizardInstalling=Đang cài đặt
InstallingLabel=Vui lòng chờ trong khi chương trình sao chép bộ Lisp, Icon, Menu và thư viện Block...
WizardFinished=Hoàn tất cài đặt
FinishedHeadingLabel=Cài đặt [name] thành công!
FinishedLabelNoIcons=Bộ Lisp đã được sao chép vào máy tính. Hãy chọn phiên bản CAD bên dưới để tự động cấu hình Menu, Support Path và Auto-Load:
FinishedLabel=Bộ Lisp đã được sao chép vào máy tính. Hãy chọn phiên bản CAD bên dưới để tự động cấu hình Menu, Support Path và Auto-Load:
ClickFinish=Nhấn "Hoàn tất" để thực hiện cấu hình đã chọn và đóng trình cài đặt.

[Files]
; File RTF dung hien thi Trang 2 (khong copy vao thu muc cai)
Source: "info_cac_lenh.rtf"; Flags: dontcopy
; Icon hien thi trong Programs & Features
Source: "setup_icon.ico"; DestDir: "{app}"; Flags: ignoreversion
; Dong goi toan bo thu muc C:\ELECTRIC_TOOLS (tu dong loai tru file rac/tam/bo build)
Source: "{#SourceDir}\*"; DestDir: "{app}"; \
  Excludes: "*.bak,*.mnr,*.mnc,*.mns,*.log,zwcaddoc.lsp,zwcaddoc_electric.lsp,*.iss,*.exe,Output\*,INNO_ELECTRIC_TOOLS\*"; \
  Flags: ignoreversion recursesubdirs createallsubdirs

[Icons]
Name: "{group}\Cài đặt cho AutoCAD"; Filename: "{app}\CAI_DAT_AUTOCAD.bat"; WorkingDir: "{app}"; IconFilename: "{app}\setup_icon.ico"
Name: "{group}\Cài đặt cho ZWCAD"; Filename: "{app}\CAI_DAT_ZWCAD.bat"; WorkingDir: "{app}"; IconFilename: "{app}\setup_icon.ico"
Name: "{group}\Gỡ cài đặt khỏi CAD"; Filename: "{app}\GO_CAI_DAT.bat"; WorkingDir: "{app}"; IconFilename: "{app}\setup_icon.ico"
Name: "{group}\Hướng dẫn sử dụng"; Filename: "{app}\HUONG_DAN_SU_DUNG.txt"; WorkingDir: "{app}"
Name: "{group}\Gỡ bỏ {#MyAppName}"; Filename: "{uninstallexe}"

[Run]
; Trang ket thuc: cho phep chon cai dat AutoCAD va/hoac ZWCAD (tu dong tich san CAD phat hien tren may)
Filename: "{app}\CAI_DAT_AUTOCAD.bat"; WorkingDir: "{app}"; \
  Description: "Cài đặt tự động cho AutoCAD (Menu, Ribbon, Toolbar & Auto-Load)"; \
  Flags: postinstall shellexec waituntilterminated skipifsilent unchecked
Filename: "{app}\CAI_DAT_ZWCAD.bat"; WorkingDir: "{app}"; \
  Description: "Cài đặt tự động cho ZWCAD (Menu, Toolbar, zwcaddoc & Auto-Load)"; \
  Flags: postinstall shellexec waituntilterminated skipifsilent unchecked
Filename: "{app}\HUONG_DAN_SU_DUNG.txt"; WorkingDir: "{app}"; \
  Description: "Mở file Hướng dẫn sử dụng (HUONG_DAN_SU_DUNG.txt)"; \
  Flags: postinstall shellexec skipifsilent unchecked

[UninstallRun]
; Chay GO_CAI_DAT.bat truoc khi xoa thu muc khi nguoi dung go bo tu Control Panel
Filename: "{app}\GO_CAI_DAT.bat"; WorkingDir: "{app}"; RunOnceId: "CleanElecCAD"; Flags: shellexec waituntilterminated skipifdoesntexist

[Code]
var
  CommandsPage: TOutputMsgMemoWizardPage;

procedure InitializeWizard;
var
  RtfPath: String;
  RtfContent: AnsiString;
begin
  { Tao Trang 2 ngay sau Trang 1 (wpInfoBefore) de hien thi danh sach cac lenh }
  CommandsPage := CreateOutputMsgMemoPage(
    wpInfoBefore,
    'Thông tin các lệnh trong bộ Lisp',
    'Danh sách lệnh tắt & chức năng chính của ELECTRIC TOOLS PRO',
    'Toàn bộ lệnh bên dưới đều có sẵn nút bấm trên Menu [ELECTRIC], Toolbar và Ribbon. Nhấn "Tiếp tục" để chọn thư mục cài đặt:',
    ''
  );

  ExtractTemporaryFile('info_cac_lenh.rtf');
  RtfPath := ExpandConstant('{tmp}\info_cac_lenh.rtf');
  if LoadStringFromFile(RtfPath, RtfContent) then
  begin
    CommandsPage.RichEditViewer.UseRichEdit := True;
    CommandsPage.RichEditViewer.RTFText := RtfContent;
  end;
end;

procedure CurPageChanged(CurPageID: Integer);
var
  HasAutoCAD, HasZWCAD: Boolean;
begin
  { Tai trang Ket thuc: tu dong tich san AutoCAD / ZWCAD neu may da cai san phan mem do }
  if CurPageID = wpFinished then
  begin
    HasAutoCAD := RegKeyExists(HKCU, 'Software\Autodesk\AutoCAD');
    HasZWCAD   := RegKeyExists(HKCU, 'Software\ZWSOFT\ZWCAD');

    if WizardForm.RunList.Items.Count >= 2 then
    begin
      { Neu tim thay CAD nao thi tich san CAD do; neu chua tim thay ca 2 thi mac dinh tich AutoCAD }
      if HasAutoCAD or HasZWCAD then
      begin
        WizardForm.RunList.Checked[0] := HasAutoCAD;
        WizardForm.RunList.Checked[1] := HasZWCAD;
      end
      else
      begin
        WizardForm.RunList.Checked[0] := True;
        WizardForm.RunList.Checked[1] := False;
      end;
    end;
  end;
end;
