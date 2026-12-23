;=============================================================================
; Email: ngocbach@gmail.com
; Tel: 0985600078
; STARTUP_ELECTRIC_ZWCAD.LSP - CAI DAT MENU & SUPPORT PATH (ZWCAD)
; Chi lam nhiem vu cai dat ban dau / sua loi giao dien:
;   - Them Support Path (ELECTRIC_TOOLS, icon, menu) & Trusted Path
;   - Giai nen icon tu ELECTRIC_TOOLS.cuix neu thu muc icon chua co .png
;   - Nap Menu Bar [ELECTRIC] + Toolbar [ELECTRIC TOOLS] (+ Ribbon tren AutoCAD)
;   - Dang ky file nhe electric_tools.lsp vao Startup de lan sau mo CAD cuc nhanh
;=============================================================================
(vl-load-com)

(setq *bill_elec_app*  "ZWCAD")
(setq *bill_elec_reg*  "HKEY_CURRENT_USER\\Software\\BillElectricTools_ZW")
(setq *bill_elec_reg2* "HKEY_CURRENT_USER\\Software\\BillElectricTools")
(setq *bill_elec_menu* "ELECTRIC_TOOLS")

;; --- 1. TIEN ICH DUONG DAN ---
(defun bill:elec-norm-win (p / s)
  (if (and p (= (type p) 'STR) (/= p ""))
    (progn
      (setq s (vl-string-translate "/" "\\" p)
            s (vl-string-right-trim "\\" s))
      (strcat s "\\")
    )
    nil
  )
)

(defun bill:elec-norm-slash (p / s)
  (if (and p (= (type p) 'STR) (/= p ""))
    (progn
      (setq s (vl-string-translate "\\" "/" p)
            s (vl-string-right-trim "/" s))
      (strcat s "/")
    )
    nil
  )
)

(defun bill:elec-setup-dir-valid-p (dir / d)
  (if (and dir (= (type dir) 'STR) (/= dir ""))
    (progn
      (setq d (bill:elec-norm-slash dir))
      (or (findfile (strcat d "startup_electric_zwcad.zelx"))
          (findfile (strcat d "startup_electric_zwcad.vls"))
          (findfile (strcat d "startup_electric_zwcad.fas"))
          (findfile (strcat d "startup_electric_zwcad.lsp"))
          (findfile (strcat d "electric_tools.zelx"))
          (findfile (strcat d "ELECTRIC_TOOLS.cuix")))
    )
    nil
  )
)

(defun bill:elec-setup-resolve-root ( / f reg_p reg_p2 appdata cand found sel)
  (setq reg_p   (vl-registry-read *bill_elec_reg* "RootPath")
        reg_p2  (vl-registry-read *bill_elec_reg2* "RootPath")
        appdata (getenv "APPDATA")
        found   nil)
  (cond
    ((setq f (cond
               ((findfile "startup_electric_zwcad.zelx"))
               ((findfile "startup_electric_zwcad.fas"))
               ((findfile "startup_electric_zwcad.vls"))
               ((findfile "startup_electric_zwcad.lsp"))
               ((findfile "electric_tools.zelx"))
             ))
     (bill:elec-norm-slash (vl-filename-directory f))
    )
    ((and (boundp 'e_env_var) (bill:elec-setup-dir-valid-p e_env_var))
     (bill:elec-norm-slash e_env_var)
    )
    ((and reg_p (bill:elec-setup-dir-valid-p reg_p))
     (bill:elec-norm-slash reg_p)
    )
    ((and reg_p2 (bill:elec-setup-dir-valid-p reg_p2))
     (bill:elec-norm-slash reg_p2)
    )
    ((progn
       (foreach cand (list "C:/ELECTRIC_TOOLS/"
                           "D:/ELECTRIC_TOOLS/"
                           (if appdata (strcat appdata "\\ZWSOFT\\ELECTRIC_TOOLS\\") ""))
         (if (and (not found) (/= cand "") (bill:elec-setup-dir-valid-p cand))
           (setq found (bill:elec-norm-slash cand))
         )
       )
       found
     )
     found
    )
    (t
     (setq sel (getfiled "Chon file startup_electric_zwcad.zelx trong thu muc ELECTRIC_TOOLS"
                         "" "lsp;fas;vlx;zelx" 0))
     (if sel
       (bill:elec-norm-slash (vl-filename-directory sel))
       "C:/ELECTRIC_TOOLS/"
     )
    )
  )
)

;; --- 2. SUPPORT PATH, TRUSTED PATH & ICON ---
(defun bill:elec-key (p)
  (strcase (vl-string-right-trim "\\/" (vl-string-translate "/" "\\" p)))
)

(defun bill:elec-split-path (s / pos lst)
  (setq lst nil)
  (while (setq pos (vl-string-search ";" s))
    (setq lst (cons (substr s 1 pos) lst)
          s   (substr s (+ pos 2)))
  )
  (if (/= s "") (setq lst (cons s lst)))
  (reverse lst)
)

(defun bill:elec-join (lst / out it)
  (setq out "")
  (foreach it lst
    (setq out (if (= out "") it (strcat out ";" it)))
  )
  out
)

(defun bill:elec-add-support-list (dirs / files cur parts add d k)
  (setq files (vla-get-Files (vla-get-Preferences (vlax-get-acad-object)))
        cur   (vla-get-SupportPath files)
        parts (mapcar 'bill:elec-key (bill:elec-split-path cur))
        add   nil)
  (foreach d dirs
    (if (and d (/= d ""))
      (progn
        (setq k (bill:elec-key d))
        (if (not (member k parts))
          (setq add   (append add (list (vl-string-right-trim "\\/" (vl-string-translate "/" "\\" d))))
                parts (cons k parts))
        )
      )
    )
  )
  (if add
    (vl-catch-all-apply 'vla-put-SupportPath
      (list files (bill:elec-join (if (= cur "") add (cons cur add)))))
  )
  add
)

(defun bill:elec-icon-dir ( / res d)
  (setq res nil)
  (foreach d '("icon" "icons")
    (if (and (not res) (vl-file-directory-p (strcat *bill_elec_root* d)))
      (setq res (strcat *bill_elec_root* d))
    )
  )
  res
)

(defun bill:elec-support-dirs ( / lst ic mdir)
  (setq lst  (list *bill_elec_root*)
        ic   (bill:elec-icon-dir)
        mdir (strcat *bill_elec_root* "menu"))
  (if ic (setq lst (append lst (list ic))))
  (if (vl-file-directory-p mdir) (setq lst (append lst (list mdir))))
  lst
)

(defun bill:elec-add-trusted (dir / cur norm)
  (if (and dir (= (type dir) 'STR) (/= dir "")
           (setq cur (vl-catch-all-apply 'getvar (list "TRUSTEDPATHS")))
           (not (vl-catch-all-error-p cur))
           (= (type cur) 'STR))
    (progn
      (setq norm (strcat (vl-string-right-trim "\\/" (vl-string-translate "/" "\\" dir)) "\\..."))
      (if (not (vl-string-search (strcase norm) (strcase cur)))
        (vl-catch-all-apply 'setvar
          (list "TRUSTEDPATHS" (if (= cur "") norm (strcat cur ";" norm))))
      )
    )
  )
)

(defun bill:elec-find (name / res d f)
  (setq res nil)
  (foreach d (list "" "menu\\")
    (if (and (not res) (setq f (findfile (strcat *bill_elec_root* d name))))
      (setq res f)
    )
  )
  (if (not res) (setq res (findfile name)))
  res
)

(defun bill:elec-ensure-icons ( / dir cuix sh cmd)
  (setq dir (bill:elec-icon-dir))
  (if (not dir)
    (if (vl-mkdir (strcat *bill_elec_root* "icon"))
      (setq dir (strcat *bill_elec_root* "icon"))
    )
  )
  (if (and dir
           (not (vl-directory-files dir "*.png" 1))
           (setq cuix (bill:elec-find "ELECTRIC_TOOLS.cuix")))
    (progn
      (setq cmd (strcat "powershell -NoProfile -ExecutionPolicy Bypass -Command \""
                        "$t=Join-Path $env:TEMP 'elec_cuix'; "
                        "Remove-Item $t -Recurse -Force -ErrorAction SilentlyContinue; "
                        "Copy-Item -LiteralPath '" cuix "' -Destination ($t+'.zip') -Force; "
                        "Expand-Archive -LiteralPath ($t+'.zip') -DestinationPath $t -Force; "
                        "Copy-Item (Join-Path $t '*.png') '" dir "' -Force; "
                        "Remove-Item $t,($t+'.zip') -Recurse -Force -ErrorAction SilentlyContinue\""))
      (vl-catch-all-apply
        '(lambda ( / )
           (setq sh (vlax-create-object "WScript.Shell"))
           (vlax-invoke-method sh 'Run cmd 0 :vlax-true)
           (vlax-release-object sh)
         )
        nil
      )
    )
  )
  dir
)

(defun bill:elec-cmd (args / old_cmd old_fia)
  (setq old_cmd (getvar "CMDECHO")
        old_fia (getvar "FILEDIA"))
  (setvar "CMDECHO" 0)
  (setvar "FILEDIA" 0)
  (vl-catch-all-apply 'vl-cmdf args)
  (setvar "FILEDIA" old_fia)
  (setvar "CMDECHO" old_cmd)
  (princ)
)

;; --- 3. NAP / GO MENU BAR & TOOLBAR ---
(defun bill:elec-menu-data ()
  '(("Thang Mang Cap (T4)"
      (("Ve thang mang cap tu dong (T4)" "T4")
       ("Chinh sua phu kien && mang (T4E)" "T4E")
       ("Di chuyen phu kien / mang (T4M)" "T4M")
       ("Doi kich thuoc mang / phu kien (T4S)" "T4S")
       ("Rai gia do thang mang tu dong (T4P)" "T4P")
       ("Xem thong tin XDATA thang mang (T4X)" "T4X")
       ("Sua hoac ghi de cao do XDATA thang mang (T4Z)" "T4Z")	   
       ("Thong ke khoi luong mang thang, mang dung Riser va phu kien (T4TK)" "T4TK")))
    ("Ong Dien 1 Net && Hop Chia"
      (("Ve / Gan du lieu ong dien (EE)" "EE")
       ("Noi ong dien vuong goc / bac cau (FM)" "FM")
       ("Noi ong dien bo tron goc R (FMR)" "FMR")
       ("Tu dong chen hop chia (CHB)" "CHB")
       ("Thong ke ong dien && hop chia (TKDIEN)" "TKDIEN")))
    ("Chen Block Dien && Rai Den"
      (("Hop chia, de am, phu kien ong (T1)" "T1")
       ("Phu kien thang mang don le (T2)" "T2")
       ("O cam, cong tac, thiet bi (T3)" "T3")
       ("Tu dong rai den chieu sang (LXX)" "LXX")))
    ("Quan ly Bo Cong Cu"
      (("Chon thu muc Block ELECTRIC (ELEC_SETPATH)" "ELEC_SETPATH")
       ("Tu dong khoi dong cung CAD (ELEC_STARTUP)" "ELEC_STARTUP")
       ("Nap lai Menu && Toolbar (ELEC_RELOAD)" "ELEC_RELOAD")
       ("An Menu khoi CAD (ELEC_UNLOAD)" "ELEC_UNLOAD")
       ("Huong dan && Bang lenh tat (ELEC_HELP)" "ELEC_HELP")))
   )
)

(defun bill:elec-tb-data ()
  '(("T4"    "Ve thang mang cap tu dong (T4)" "T4")
    ("T4E"   "Chinh sua phu kien & mang (T4E)" "T4E")
    ("T4M"   "Di chuyen phu kien / mang (T4M)" "T4M")
    ("T4S"   "Doi kich thuoc mang / phu kien (T4S)" "T4S")
    ("T4P"   "Rai gia do thang mang tu dong (T4P)" "T4P")
    ("Xem thong tin XDATA thang mang (T4X)" "T4X")
    ("Sua hoac ghi de cao do XDATA thang mang (T4Z)" "T4Z")	   
    ("Thong ke khoi luong mang thang, mang dung Riser va phu kien (T4TK)" "T4TK")	
    ("-")
    ("EE"    "Ve / Gan du lieu ong dien 1 net (EE)" "EE")
    ("FM"    "Noi ong dien vuong goc / bac cau (FM)" "FM")
    ("FMR"   "Noi ong dien bo tron goc R (FMR)" "FMR")
    ("CHB"   "Tu dong chen hop chia (CHB)" "CHB")
    ("TKDIEN" "Thong ke ong dien & hop chia (TKDIEN)" "TKDIEN")
    ("-")
    ("T1"    "Chen hop chia, de am, phu kien ong (T1)" "T1")
    ("T2"    "Chen phu kien thang mang don le (T2)" "T2")
    ("T3"    "Chen o cam, cong tac, thiet bi (T3)" "T3")
    ("LXX"   "Tu dong rai den chieu sang (LXX)" "LXX")
    ("-")
    ("ELEC_HELP" "Huong dan & Quan ly bo cong cu (ELEC_HELP)" "HELP"))
)

(defun bill:elec-menubar-has-p ( / res)
  (setq res
    (vl-catch-all-apply
      '(lambda ( / mb n i nm found)
         (setq mb    (vla-get-MenuBar (vlax-get-acad-object))
               n     (vla-get-Count mb)
               i     0
               found nil)
         (while (and (< i n) (not found))
           (setq nm (vla-get-Name (vla-Item mb i)))
           (if (= (vl-string-subst "" "&" (strcase nm)) "ELECTRIC") (setq found T))
           (setq i (1+ i))
         )
         found
       )
      nil
    )
  )
  (if (vl-catch-all-error-p res) nil res)
)

(defun bill:elec-build-menu-vla ( / res)
  (setq res
    (vl-catch-all-apply
      '(lambda ( / acad mg menus pm grp sub it tbs tb btn)
         (setq acad  (vlax-get-acad-object)
               mg    (vla-Item (vla-get-MenuGroups acad) 0)
               menus (vla-get-Menus mg))
         (setq pm (vl-catch-all-apply 'vla-Item (list menus "ELECTRIC")))
         (if (vl-catch-all-error-p pm)
           (setq pm (vla-Add menus "ELECTRIC"))
         )
         (if (= (vla-get-Count pm) 0)
           (foreach grp (bill:elec-menu-data)
             (setq sub (vla-AddSubMenu pm (vla-get-Count pm) (car grp)))
             (foreach it (cadr grp)
               (vla-AddMenuItem sub (vla-get-Count sub) (car it) (strcat "^C^C" (cadr it) " "))
             )
           )
         )
         (if (not (bill:elec-menubar-has-p))
           (vla-InsertInMenuBar pm (vla-get-Count (vla-get-MenuBar acad)))
         )
         (setq tbs (vla-get-Toolbars mg)
               tb  (vl-catch-all-apply 'vla-Item (list tbs "ELECTRIC TOOLS")))
         (if (vl-catch-all-error-p tb)
           (progn
             (setq tb (vla-Add tbs "ELECTRIC TOOLS"))
             (foreach it (bill:elec-tb-data)
               (if (= (car it) "-")
                 (vla-AddSeparator tb (vla-get-Count tb))
                 (progn
                   (setq btn (vla-AddToolbarButton tb (vla-get-Count tb) (cadr it) (cadr it)
                                                   (strcat "^C^C" (car it) " ")))
                   (vl-catch-all-apply 'vla-SetBitmaps
                     (list btn (strcat "ICON_" (caddr it) "_16.png")
                               (strcat "ICON_" (caddr it) "_32.png")))
                 )
               )
             )
           )
         )
         (vla-put-Visible tb :vlax-true)
         T
       )
      nil
    )
  )
  (if (vl-catch-all-error-p res) nil res)
)

(defun bill:elec-show-toolbar ( / )
  (vl-catch-all-apply
    '(lambda ( / mgs mg tb)
       (setq mgs (vla-get-MenuGroups (vlax-get-acad-object))
             mg  (vl-catch-all-apply 'vla-Item (list mgs *bill_elec_menu*)))
       (if (not (vl-catch-all-error-p mg))
         (vlax-for tb (vla-get-Toolbars mg)
           (vla-put-Visible tb :vlax-true)
         )
         (progn
           (setq tb (vl-catch-all-apply 'vla-Item
                      (list (vla-get-Toolbars (vla-Item mgs 0)) "ELECTRIC TOOLS")))
           (if (not (vl-catch-all-error-p tb)) (vla-put-Visible tb :vlax-true))
         )
       )
     )
    nil
  )
  (princ)
)

(defun bill:elec-attach-menubar ( / mgs)
  (setq mgs (vla-get-MenuGroups (vlax-get-acad-object)))
  (if (and (menugroup *bill_elec_menu*) (not (bill:elec-menubar-has-p)))
    (vl-catch-all-apply
      '(lambda ( / mg pm it pos)
         (setq mg (vla-Item mgs *bill_elec_menu*)
               pm nil)
         (vlax-for it (vla-get-Menus mg)
           (if (and (not pm) (vl-string-search "ELECTRIC" (strcase (vla-get-Name it))))
             (setq pm it)
           )
         )
         (if (and (not pm) (> (vla-get-Count (vla-get-Menus mg)) 0))
           (setq pm (vla-Item (vla-get-Menus mg) 0))
         )
         (if pm
           (progn
             (setq pos (vla-get-Count (vla-get-MenuBar (vlax-get-acad-object))))
             (vla-InsertInMenuBar pm pos)
           )
         )
       )
      nil
    )
  )
  (vl-catch-all-apply 'setvar (list "MENUBAR" 1))
  (bill:elec-show-toolbar)
  (princ)
)

(defun bill:elec-unload-menu ( / )
  (if (menugroup *bill_elec_menu*)
    (vl-catch-all-apply
      '(lambda ( / )
         (vla-Unload (vla-Item (vla-get-MenuGroups (vlax-get-acad-object)) *bill_elec_menu*))
       )
      nil
    )
  )
  (if (menugroup *bill_elec_menu*) (bill:elec-cmd (list "_.MENUUNLOAD" *bill_elec_menu*)))
  (vl-catch-all-apply
    '(lambda ( / mg menus pm tb)
       (setq mg    (vla-Item (vla-get-MenuGroups (vlax-get-acad-object)) 0)
             menus (vla-get-Menus mg)
             pm    (vl-catch-all-apply 'vla-Item (list menus "ELECTRIC")))
       (if (not (vl-catch-all-error-p pm))
         (progn
           (vl-catch-all-apply 'vla-RemoveFromMenuBar (list pm))
           (vl-catch-all-apply 'vla-RemoveMenu (list menus "ELECTRIC"))
         )
       )
       (setq tb (vl-catch-all-apply 'vla-Item (list (vla-get-Toolbars mg) "ELECTRIC TOOLS")))
       (if (not (vl-catch-all-error-p tb)) (vl-catch-all-apply 'vla-Delete (list tb)))
     )
    nil
  )
  (not (menugroup *bill_elec_menu*))
)

(defun bill:elec-load-menu (force_reload / mgs cuix mnu ext fdel)
  (setq mgs  (vla-get-MenuGroups (vlax-get-acad-object))
        cuix (bill:elec-find "ELECTRIC_TOOLS.cuix")
        mnu  (bill:elec-find "ELECTRIC_TOOLS.mnu"))
  (if force_reload
    (progn
      (bill:elec-unload-menu)
      (if cuix
        (foreach ext '(".mnc" ".mnr" ".mns")
          (setq fdel (strcat (vl-filename-directory cuix) "\\ELECTRIC_TOOLS" ext))
          (if (findfile fdel) (vl-file-delete fdel))
        )
      )
    )
  )
  (if (not (menugroup *bill_elec_menu*))
    (progn
      ;; ZWCAD: uu tien .cuix (file .cuix tao tu AutoCAD 2026 khong tuong thich ZWCAD)
      (if cuix
        (progn
          (vl-catch-all-apply 'vla-Load (list mgs cuix))
          (if (not (menugroup *bill_elec_menu*))
            (bill:elec-cmd (list "_.MENULOAD" cuix))
          )
        )
      )
      ;; Du phong: tu dung bang ActiveX
      (if (not (menugroup *bill_elec_menu*))
        (if (bill:elec-build-menu-vla)
          (princ "\n[ELECTRIC] Da tu dung Menu & Toolbar bang ActiveX.")
          (princ "\n[ELECTRIC] CANH BAO: khong tao duoc Menu. Kiem tra file ELECTRIC_TOOLS.mnu.")
        )
      )
    )
  )
  (bill:elec-attach-menubar)
  (if (or (menugroup *bill_elec_menu*) (bill:elec-menubar-has-p))
    (vl-registry-write *bill_elec_reg* "MenuInstalled" "1")
  )
  (princ)
)

;; --- 4. DANG KY FILE CHAY NHE (electric_tools.lsp) VAO STARTUP ---
(defun bill:elec-runtime-file ( / r)
  (setq r *bill_elec_root*)
  (vl-string-translate "/" "\\"
    (cond
      ((findfile (strcat r "electric_tools.zelx")))
      ((findfile (strcat r "electric_tools.vls")))
      ((findfile (strcat r "electric_tools.lsp")))
      (t (strcat r "electric_tools.lsp"))
    )
  )
)

;; Ghi electric_tools.lsp vao Startup Suite (thay the moi muc startup_electric/elec_loader cu)
(defun bill:elec-add-startup-reg ( / run_file pk reg_key num i val kept k upv)
  (setq run_file (bill:elec-runtime-file)
        pk       (vl-catch-all-apply 'vlax-product-key nil))
  (if (or (vl-catch-all-error-p pk) (not pk))
    nil
    (progn
      (setq reg_key (strcat "HKEY_CURRENT_USER\\" pk "\\Profiles\\" (getvar "CPROFILE")
                            "\\Dialogs\\Appload\\Startup")
            num     (vl-registry-read reg_key "NumStartup")
            num     (if (and num (= (type num) 'STR)) (atoi num) 0)
            i       1
            kept    nil)
      (while (<= i num)
        (setq val (vl-registry-read reg_key (strcat (itoa i) "Startup")))
        (if (and val (= (type val) 'STR))
          (progn
            (setq upv (strcase val))
            (if (and (not (vl-string-search "STARTUP_ELECTRIC" upv))
                     (not (vl-string-search "ELECTRIC_TOOLS" upv))
                     (not (vl-string-search "ELEC_LOADER" upv)))
              (setq kept (append kept (list val)))
            )
          )
        )
        (vl-registry-delete reg_key (strcat (itoa i) "Startup"))
        (setq i (1+ i))
      )
      (setq kept (append kept (list run_file))
            k    1)
      (foreach val kept
        (vl-registry-write reg_key (strcat (itoa k) "Startup") val)
        (setq k (1+ k))
      )
      (vl-registry-write reg_key "NumStartup" (itoa (length kept)))
      run_file
    )
  )
)

;; Cach 2 (ZWCAD): ghi khoi tu dong nap electric_tools.lsp vao zwcaddoc.lsp
;; (Giu nguyen noi dung cu cua HVAC23 / Lisp khac)
(defun bill:elec-add-startup-doc ( / doc_file f ln lines skip done)
  (setq doc_file (findfile "zwcaddoc.lsp")
        done     nil)
  (if (and doc_file (findfile doc_file))
    (progn
      (setq lines nil skip nil)
      (if (setq f (open doc_file "r"))
        (progn
          (while (setq ln (read-line f))
            (cond
              ((vl-string-search ";; [ELECTRIC_TOOLS_BEGIN]" ln) (setq skip T))
              ((vl-string-search ";; [ELECTRIC_TOOLS_END]" ln)   (setq skip nil))
              ((not skip) (setq lines (cons ln lines)))
            )
          )
          (close f)
          (if (setq f (open doc_file "w"))
            (progn
              (foreach ln (reverse lines) (write-line ln f))
              (write-line "" f)
              (write-line ";; [ELECTRIC_TOOLS_BEGIN]" f)
              (write-line "(vl-load-com)" f)
              (write-line "(if (not (boundp 'bill:elec-runtime-init))" f)
              (write-line "  (progn" f)
              (write-line "    (vl-catch-all-apply 'setvar (list \"SECURELOAD\" 0))" f)
              (write-line "    (cond" f)
              (write-line "      ((findfile \"electric_tools.zelx\") (load (findfile \"electric_tools.zelx\")))" f)
              (write-line "      ((findfile \"electric_tools.vls\")  (load (findfile \"electric_tools.vls\")))" f)
              (write-line "      ((findfile \"electric_tools.lsp\")  (load (findfile \"electric_tools.lsp\")))" f)
              (write-line "    )" f)
              (write-line "  )" f)
              (write-line ")" f)
              (write-line "(princ)" f)
              (write-line ";; [ELECTRIC_TOOLS_END]" f)
              (close f)
              (setq done doc_file)
            )
          )
        )
      )
    )
  )
  done
)

(defun bill:elec-do-startup ( / r1 r2)
  (setq r1 (vl-catch-all-apply 'bill:elec-add-startup-reg nil))
  (if (vl-catch-all-error-p r1) (setq r1 nil))
  (setq r2 (vl-catch-all-apply 'bill:elec-add-startup-doc nil))
  (if (vl-catch-all-error-p r2) (setq r2 nil))
  (list r1 r2)
)

(defun bill:elec-auto-register ( / stored r)
  (setq stored (vl-registry-read *bill_elec_reg* "StartupRoot"))
  (if (and *bill_elec_root*
           (not (and stored (= (type stored) 'STR) (= (strcase stored) (strcase *bill_elec_root*))))
           T)
    (progn
      (setq r (bill:elec-do-startup))
      (if (or (car r) (cadr r))
        (progn
          (vl-registry-write *bill_elec_reg* "StartupRoot" *bill_elec_root*)
          (princ "\n[ELECTRIC] Da dang ky electric_tools.lsp vao Startup (tu lan sau mo CAD sieu nhe).")
        )
      )
    )
  )
)

;; --- 5. CAC LENH QUAN LY MENU / PATH / STARTUP ---
(defun c:ELEC_SETUP ( / )
  (bill:elec-setup-init)
  (princ)
)
(defun c:ELEC_STARTUP ( / r)
  (if (not *bill_elec_root*)
    (setq e_env_var        (bill:elec-setup-resolve-root)
          *bill_elec_root* (bill:elec-norm-win e_env_var))
  )
  (setq r (bill:elec-do-startup))
  (if (or (car r) (cadr r))
    (progn
      (vl-registry-write *bill_elec_reg* "StartupRoot" *bill_elec_root*)
      (alert (strcat "Da dang ky tu dong khoi dong cung CAD (che do sieu nhe) thanh cong!"
                     (if (car r)  (strcat "\n\nStartup Suite:\n  " (car r)) "")
                     (if (cadr r) (strcat "\n\nzwcaddoc.lsp:\n  " (cadr r)) "")
                     "\n\nTu lan mo CAD sau, chi nap file electric_tools.lsp cho nhe may."))
    )
    (alert (strcat "Khong the ghi Startup tu dong.\n"
                   "Ban co the vao lenh APPLOAD -> Startup Suite -> Add file electric_tools.lsp thu cong."))
  )
  (princ)
)

;; --- 6. KHOI CHAY CAI DAT MENU & SUPPORT PATH ---
(defun bill:elec-setup-init ( / root_slash root_win added icon_dir run_f)
  (setq *bill_elec_setup_ran* T
        root_slash            (bill:elec-setup-resolve-root)
        root_win              (bill:elec-norm-win root_slash)
        e_env_var             root_slash
        *bill_elec_root*      root_win)

  ;; Luu RootPath vao Registry
  (if (bill:elec-setup-dir-valid-p root_slash)
    (vl-registry-write *bill_elec_reg* "RootPath" root_win)
  )

  ;; Giai nen icon neu thieu + them Support Path + Trusted Path
  (setq icon_dir (vl-catch-all-apply 'bill:elec-ensure-icons nil))
  (if (vl-catch-all-error-p icon_dir) (setq icon_dir nil))
  (setq added (vl-catch-all-apply 'bill:elec-add-support-list (list (bill:elec-support-dirs))))
  (if (vl-catch-all-error-p added) (setq added nil))
  (vl-catch-all-apply 'bill:elec-add-trusted (list root_win))

  ;; Nap Menu Bar + Toolbar (+ gan S::STARTUP neu UI chua san sang)
  (vl-catch-all-apply 'bill:elec-load-menu (list nil))
  (if (not *bill_elec_late_set*)
    (progn
      (setq *bill_elec_late_set* T
            *bill_old_s_startup* (if (boundp 'S::STARTUP) S::STARTUP nil))
      (defun S::STARTUP ( / )
        (if *bill_old_s_startup* (vl-catch-all-apply 'apply (list *bill_old_s_startup* nil)))
        (if (not (menugroup *bill_elec_menu*))
          (vl-catch-all-apply 'bill:elec-load-menu (list nil))
          (vl-catch-all-apply 'bill:elec-attach-menubar nil)
        )
        (princ)
      )
    )
  )

  ;; Dang ky file nhe electric_tools.lsp vao Startup (lan sau khong can nap lai file setup nay)
  (vl-catch-all-apply 'bill:elec-auto-register nil)

  ;; Neu chua nap electric_tools.lsp trong phien nay -> nap ngay de dung lenh luon
  (if (not (boundp 'bill:elec-runtime-init))
    (progn
      (setq run_f (bill:elec-runtime-file))
      (if (and run_f (findfile run_f))
        (vl-catch-all-apply 'load (list run_f))
      )
    )
  )

  (princ (strcat "\n[ELECTRIC SETUP - " *bill_elec_app* "] Da cai dat Support Path & Menu ("
                 (if (menugroup *bill_elec_menu*) "da nap" (if (bill:elec-menubar-has-p) "ActiveX" "cho S::STARTUP"))
                 "). Tu lan sau CAD chi can nap electric_tools.lsp."))
  (princ)
)

(if (not *bill_elec_skip_auto_init*)
  (bill:elec-setup-init)
)
(princ)
