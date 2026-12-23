;=============================================================================
; ELECTRIC_TOOLS.LSP - FILE CHAY CHUNG SIEU NHE CHO AUTOCAD & ZWCAD
; Thu muc Block mac dinh: <goc>\ELECTRIC\
; Email: ngocbach@gmail.com
; Tel: 0985600078
;=============================================================================
(vl-load-com)

;; --- 1. NHAN DIEN NEN TANG & KHAI BAO ---
(defun bill:elec-zw-p ( / p k)
  (setq p (vl-catch-all-apply 'getvar '("PRODUCT"))
        k (vl-catch-all-apply 'vlax-product-key nil))
  (or (and (= (type p) 'STR) (vl-string-search "ZW" (strcase p)))
      (and (= (type k) 'STR) (vl-string-search "ZW" (strcase k))))
)

(setq *bill_elec_is_zw* (bill:elec-zw-p)
      *bill_elec_app*   (if *bill_elec_is_zw* "ZWCAD" "AUTOCAD")
      *bill_elec_reg*   (if *bill_elec_is_zw*
                          "HKEY_CURRENT_USER\\Software\\BillElectricTools_ZW"
                          "HKEY_CURRENT_USER\\Software\\BillElectricTools")
      *bill_elec_reg2*  (if *bill_elec_is_zw*
                          "HKEY_CURRENT_USER\\Software\\BillElectricTools"
                          "HKEY_CURRENT_USER\\Software\\BillElectricTools_ZW")
      *bill_elec_menu*  "ELECTRIC_TOOLS")

;; --- 2. XU LY DUONG DAN GOC & BLOCK ---
(defun bill:elec-norm (p sep / s)
  (if (and p (= (type p) 'STR) (/= p ""))
    (strcat (vl-string-right-trim "\\/" (vl-string-translate (if (= sep "/") "\\" "/") sep p)) sep)
  )
)

(defun bill:elec-valid-dir-p (d)
  (and d (= (type d) 'STR) (/= d "")
       (setq d (bill:elec-norm d "/"))
       (or (findfile (strcat d "electric_tools.lsp"))
           (findfile (strcat d "electric_tools.fas"))
           (findfile (strcat d "electric_tools.vlx"))
           (findfile (strcat d "electric_tools.zelx"))))
)

(defun bill:elec-resolve-root ( / f r1 r2)
  (cond
    ((setq f (vl-some 'findfile '("electric_tools.lsp" "electric_tools.fas" "electric_tools.vlx" "electric_tools.zelx")))
     (bill:elec-norm (vl-filename-directory f) "/"))
    ((and (boundp 'e_env_var) (bill:elec-valid-dir-p e_env_var))
     (bill:elec-norm e_env_var "/"))
    ((and (setq r1 (vl-registry-read *bill_elec_reg* "RootPath")) (bill:elec-valid-dir-p r1))
     (bill:elec-norm r1 "/"))
    ((and (setq r2 (vl-registry-read *bill_elec_reg2* "RootPath")) (bill:elec-valid-dir-p r2))
     (bill:elec-norm r2 "/"))
    ((bill:elec-valid-dir-p "C:/ELECTRIC_TOOLS/") "C:/ELECTRIC_TOOLS/")
    ((bill:elec-valid-dir-p "D:/ELECTRIC_TOOLS/") "D:/ELECTRIC_TOOLS/")
    (t "C:/ELECTRIC_TOOLS/")
  )
)

(defun bill:elec-set-blk-dir (dir)
  (setq *bill_elec_blk* dir
        *tray_folder*   dir
        *ELEC-PATH*     dir
        *chb-dir*       dir)
)

;; --- 3. LAZY-LOAD LENH CON & FILE SETUP MENU ---
(defun bill:elec-lazy-load (file cmds / cmd sym exts)
  (setq exts (if *bill_elec_is_zw*
               (list (strcat file ".lsp") (strcat file ".zelx") (strcat file ".vls") file)
               (list (strcat file ".lsp")  (strcat file ".fas") (strcat file ".vlx") file)))
  (foreach cmd cmds
    (setq sym (read (strcase (strcat "C:" cmd))))
    (eval
      (list 'defun sym '( / fn old res)
        (list 'if
          (list 'setq 'fn
            (list 'vl-some (list 'quote 'findfile) (list 'quote exts)))
          (list 'progn
            (list 'setq 'old (list 'vl-symbol-value (list 'quote sym)))
            (list 'set (list 'quote sym) nil)
            '(setq res (vl-catch-all-apply 'load (list fn)))
            (list 'cond
              (list '(vl-catch-all-error-p res)
                (list 'set (list 'quote sym) 'old)
                '(princ (strcat "\n[ELECTRIC] Loi nap " fn ": " (vl-catch-all-error-message res))))
              (list (list 'vl-symbol-value (list 'quote sym))
                (list sym))
              (list 't
                (list 'set (list 'quote sym) 'old)
                (list 'princ (strcat "\n[ELECTRIC] Khong thay lenh " (vl-symbol-name sym) " trong: " file)))))
          (list 'princ (strcat "\n[ELECTRIC] Khong tim thay file: " file)))
        '(princ)
      )
    )
  )
)

(defun bill:elec-load-setup (skip_auto / base fn res)
  (setq base (strcat e_env_var (if *bill_elec_is_zw* "startup_electric_zwcad" "startup_electric_autocad"))
        fn   (vl-some 'findfile
               (if *bill_elec_is_zw*
                 (list (strcat base ".lsp") (strcat base ".zelx") (strcat base ".vls"))
                 (list (strcat base ".lsp")  (strcat base ".fas") (strcat base ".vlx")))))
  (if fn
    (progn
      (setq *bill_elec_skip_auto_init* skip_auto
            res (vl-catch-all-apply 'load (list fn))
            *bill_elec_skip_auto_init* nil)
      (not (vl-catch-all-error-p res))
    )
    (progn (princ (strcat "\n[ELECTRIC] Khong tim thay: " base ".lsp")) nil)
  )
)

(defun bill:elec-register-cmds ( / cmd sym)
  (bill:elec-lazy-load (strcat e_env_var "lisp/electric")     '("T1" "T2" "T3"))
  (bill:elec-lazy-load (strcat e_env_var "lisp/dtray")        '("T4" "T4E" "T4M" "T4S" "T4X" "T4Z" "T4TK"))
  (bill:elec-lazy-load (strcat e_env_var "lisp/support_tray") '("T4P"))
  (bill:elec-lazy-load (strcat e_env_var "lisp/H000097")      '("EE"))
  (bill:elec-lazy-load (strcat e_env_var "lisp/H000098")      '("CHB"))
  (bill:elec-lazy-load (strcat e_env_var "lisp/H000099")      '("FM" "FMR" "TKDIEN"))
  (bill:elec-lazy-load (strcat e_env_var "lisp/LXX")          '("LXX"))
  ;; Stub nhe cho lenh quan ly Menu/Path (chi goi file startup_electric_* khi bam)
  (if (not (boundp 'bill:elec-load-menu))
    (foreach cmd '("ELEC_RELOAD" "ELEC_UNLOAD" "ELEC_STARTUP" "ELEC_SETUP")
      (setq sym (read (strcat "C:" cmd)))
      (eval
        (list 'defun sym '( / old)
          (list 'setq 'old (list 'vl-symbol-value (list 'quote sym)))
          (list 'set (list 'quote sym) nil)
          (list 'if '(bill:elec-load-setup T)
            (list 'if (list 'vl-symbol-value (list 'quote sym)) (list sym) (list 'set (list 'quote sym) 'old))
            (list 'set (list 'quote sym) 'old))
          '(princ)
        )
      )
    )
  )
)

;; --- 4. LENH QUAN LY BLOCK & HUONG DAN ---
(defun c:ELEC_SETPATH ( / sel dir)
  (if (setq sel (getfiled "Chon 1 file .dwg trong thu muc Block ELECTRIC" (if *bill_elec_blk* *bill_elec_blk* "") "dwg" 0))
    (progn
      (setq dir (bill:elec-norm (vl-filename-directory sel) "\\"))
      (bill:elec-set-blk-dir dir)
      (vl-registry-write *bill_elec_reg* "BlockPath" dir)
      (alert (strcat "Da cap nhat thu muc Block ELECTRIC:\n\n" dir))
    )
  )
  (princ)
)

(defun c:ELEC_HELP ( / dcl f id res cnt)
  (setq cnt (length (vl-directory-files *bill_elec_blk* "*.dwg" 1))
        dcl (vl-filename-mktemp "elec_help.dcl")
        f   (open dcl "w"))
  (foreach ln '(
    "elecHelp : dialog { label = \"ELECTRIC TOOLS PRO - Bang Lenh Tat\";"
    "  : boxed_column { label = \"1. Thang Mang Cap\";"
    "    : text { label = \"T4  : Ve thang / mang / trunking tu dong\"; }"
    "    : text { label = \"T4E : Sua phu kien & mang (Move / Size / Rotate / Flip)\"; }"
    "    : text { label = \"T4M : Di chuyen nhanh | T4S : Doi size | T4P : Rai gia do\"; }"
    "    : text { label = \"T4X : Xem data thang / mang / trunking\"; }"
    "    : text { label = \"T4Z : Sua data thang / mang / trunking\"; }"
    "    : text { label = \"T4TK: Thong ke thang / mang / trunking\"; }"	
    "  }"
    "  : boxed_column { label = \"2. Ong Dien 1 Net, Hop Chia & Den\";"
    "    : text { label = \"EE  : Ve / gan ong dien | FM : Noi vuong | FMR : Noi bo R\"; }"
    "    : text { label = \"CHB : Tu chen hop chia | TKDIEN : Thong ke | LXX : Rai den\"; }"
    "  }"
    "  : boxed_column { label = \"3. Chen Block Dien Nhanh\";"
    "    : text { label = \"T1 : Hop chia, de am | T2 : Phu kien mang | T3 : O cam, cong tac\"; }"
    "  }"
    "  : boxed_column { label = \"Thu muc Block .dwg\"; : text { key = \"blk\"; width = 66; } }"
    "  : row {"
    "    : button { label = \"Chon thu muc Block...\"; key = \"p\"; }"
    "    : button { label = \"Nap lai Menu\"; key = \"r\"; }"
    "    : button { label = \"Dong\"; key = \"accept\"; is_default = true; is_cancel = true; }"
    "  }"
    "}"
  ) (write-line ln f))
  (close f)
  (if (and (setq id (load_dialog dcl)) (new_dialog "elecHelp" id))
    (progn
      (set_tile "blk" (strcat *bill_elec_blk* "  [" (itoa cnt) " file .dwg]"))
      (action_tile "p" "(done_dialog 2)")
      (action_tile "r" "(done_dialog 3)")
      (setq res (start_dialog))
      (unload_dialog id)
    )
  )
  (if (findfile dcl) (vl-file-delete dcl))
  (cond ((= res 2) (c:ELEC_SETPATH)) ((= res 3) (c:ELEC_RELOAD)))
  (princ)
)

;; --- 5. KHOI CHAY SIEU NHE ---
(defun bill:elec-runtime-init ( / reg_blk)
  (setq e_env_var        (bill:elec-resolve-root)
        *bill_elec_root* (bill:elec-norm e_env_var "\\")
        reg_blk          (vl-registry-read *bill_elec_reg* "BlockPath"))
  (bill:elec-set-blk-dir
    (if (and (= (type reg_blk) 'STR) (/= reg_blk "") (vl-file-directory-p reg_blk))
      (bill:elec-norm reg_blk "\\")
      (strcat *bill_elec_root* "ELECTRIC\\")))
  (bill:elec-register-cmds)
  (if (and (not *bill_elec_setup_ran*) (/= (vl-registry-read *bill_elec_reg* "MenuInstalled") "1"))
    (bill:elec-load-setup nil)
  )
  (princ (strcat "\n[ELECTRIC TOOLS PRO - " *bill_elec_app* "] San sang (e_env_var = " e_env_var " | ELEC_HELP)."))
  (princ)
)

(bill:elec-runtime-init)
(princ)
