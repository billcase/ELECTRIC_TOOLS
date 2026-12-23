;;; ====================================================================
;;; TEN LENH : BM (Block Menu + SLD Preview)
;;; CHUC NANG: Tu dong quet file .dwg trong thu muc, xem truoc anh .sld
;;;            va tao Menu chen Block
;;; EMail: ngocbach@gmail.com
;;; TUONG THICH: AutoCAD & ZWCAD
;;; ====================================================================

(vl-load-com)

;; --- CAU HINH THU MUC MAC DINH ---
(if (null *bmenu:default-dir*)
  (setq *bmenu:default-dir* "D:\\ELECTRIC_TOOLS-main\\INNO_ELECTRIC_TOOLS\\SOURCE\\ELECTRIC")
)

;; --- BIEN LUU TRANG THAI TRONG PHIEN LAM VIEC ---
(if (null *bmenu:scale*)      (setq *bmenu:scale* "1"))
(if (null *bmenu:rot*)        (setq *bmenu:rot* "0"))
(if (null *bmenu:rot-screen*) (setq *bmenu:rot-screen* "0"))
(if (null *bmenu:multi*)      (setq *bmenu:multi* "0"))
(if (null *bmenu:reopen*)     (setq *bmenu:reopen* "0"))
(if (null *bmenu:explode*)    (setq *bmenu:explode* "0"))
(if (null *bmenu:search*)     (setq *bmenu:search* ""))
(if (null *bmenu:last-idx*)   (setq *bmenu:last-idx* 0))

;; --- HAM LUU / DOC THU MUC TU REGISTRY ---
(defun bmenu:reg-key () "HKEY_CURRENT_USER\\Software\\AutoLISP_BlockMenu")

(defun bmenu:load-dir ( / reg_dir)
  (setq reg_dir (vl-catch-all-apply 'vl-registry-read (list (bmenu:reg-key) "LastFolder")))
  (cond
    ((and *bmenu:dir* (vl-file-directory-p *bmenu:dir*)) *bmenu:dir*)
    ((and (not (vl-catch-all-error-p reg_dir)) (= (type reg_dir) 'STR) (vl-file-directory-p reg_dir)) reg_dir)
    ((vl-file-directory-p *bmenu:default-dir*) *bmenu:default-dir*)
    (T *bmenu:default-dir*)
  )
)

(defun bmenu:save-dir (dir)
  (vl-catch-all-apply 'vl-registry-write (list (bmenu:reg-key) "LastFolder" dir))
)

;; --- HAM QUET FILE .DWG TRONG THU MUC ---
(defun bmenu:get-dwgs (dir / files names)
  (if (and dir (/= dir "") (vl-file-directory-p dir))
    (if (setq files (vl-directory-files dir "*.dwg" 1))
      (progn
        (setq names (mapcar 'vl-filename-base files))
        (acad_strlsort names)
      )
    )
  )
)

;; --- HAM TIM FILE ANH .SLD TUONG UNG ---
;; Uu tien tim: cung thu muc -> thu muc con \SLD\ -> thu muc con \SLIDES\
(defun bmenu:find-sld (dir blk_name / base p1 p2 p3)
  (if (and dir blk_name (/= dir "") (/= blk_name ""))
    (progn
      (setq base (vl-string-right-trim "\\/" dir))
      (setq p1 (strcat base "\\" blk_name ".sld")
            p2 (strcat base "\\SLD\\" blk_name ".sld")
            p3 (strcat base "\\SLIDES\\" blk_name ".sld"))
      (cond
        ((findfile p1) (findfile p1))
        ((findfile p2) (findfile p2))
        ((findfile p3) (findfile p3))
        (T nil)
      )
    )
    nil
  )
)

;; --- HAM HIEN THI ANH .SLD LEN KHUNG PREVIEW ---
(defun bmenu:show-slide (sld_path / w h)
  (setq w (dimx_tile "img_preview")
        h (dimy_tile "img_preview"))
  (start_image "img_preview")
  (fill_image 0 0 w h 0) ; To nen den (mau 0)
  (if (and sld_path (findfile sld_path) (> w 2) (> h 2))
    (slide_image 1 1 (- w 2) (- h 2) sld_path)
  )
  (end_image)
)

;; --- HAM LOC TEN BLOCK KHONG PHAN BIET HOA/THUONG ---
(defun bmenu:filter (lst kw / ukw)
  (if (or (null kw) (= (vl-string-trim " " kw) ""))
    lst
    (progn
      (setq ukw (strcase (vl-string-trim " " kw)))
      (vl-remove-if-not
        '(lambda (x) (vl-string-search ukw (strcase x)))
        lst
      )
    )
  )
)

;; --- HAM CHON THU MUC WINDOWS ---
(defun bmenu:browse-folder (msg def_dir / sh fld path f)
  (setq sh (vl-catch-all-apply 'vlax-create-object (list "Shell.Application")))
  (if (and sh (not (vl-catch-all-error-p sh)))
    (progn
      (setq fld (vl-catch-all-apply 'vlax-invoke (list sh 'BrowseForFolder 0 msg 576 "")))
      (if (and fld (not (vl-catch-all-error-p fld)))
        (setq path (vl-catch-all-apply 'vlax-get (list (vlax-get fld 'Self) 'Path)))
      )
      (vl-catch-all-apply 'vlax-release-object (list sh))
      (if (and path (not (vl-catch-all-error-p path)) (= (type path) 'STR))
        path
        nil
      )
    )
    (if (setq f (getfiled "Chon 1 file DWG bat ky trong thu muc Block"
                          (if (and def_dir (vl-file-directory-p def_dir)) (strcat def_dir "\\") "")
                          "dwg" 0))
      (vl-filename-directory f)
      nil
    )
  )
)

;; --- HAM TAO FILE DCL TAM (CO KHUNG PREVIEW .SLD) ---
(defun bmenu:write-dcl ( / fname fp)
  (setq fname (vl-filename-mktemp "bmenu_" nil ".dcl"))
  (if (and fname (setq fp (open fname "w")))
    (progn
      (foreach line
        '(
          "bmenu_dlg : dialog {"
          "  label = \"MENU CHEN BLOCK TU DONG\";"
          "  : boxed_column {"
          "    label = \"Thu muc chua Block (.dwg)\";"
          "    : row {"
          "      : edit_box { key = \"dir_path\"; edit_width = 50; }"
          "      : button { key = \"btn_browse\"; label = \"Chon...\"; width = 10; fixed_width = true; }"
          "      : button { key = \"btn_refresh\"; label = \"Quet lai\"; width = 10; fixed_width = true; }"
          "    }"
          "  }"
          "  : row {"
          "    : edit_box { key = \"search_txt\"; label = \"Tim nhanh:\"; edit_width = 38; }"
          "    : button { key = \"btn_filter\"; label = \"Loc\"; width = 8; fixed_width = true; }"
          "    : button { key = \"btn_clear\"; label = \"Tat ca\"; width = 8; fixed_width = true; }"
          "  }"
          "  : row {"
          "    : column {"
          "      : list_box {"
          "        key = \"blk_list\";"
          "        label = \"Danh sach Block (Double-click de chen):\";"
          "        height = 10;"
          "        width = 36;"
          "        multiple_select = false;"
          "      }"
          "      : text { key = \"lbl_count\"; label = \"Tim thay: 0 block\"; }"
          "    }"
          "    : boxed_column {"
          "      label = \"Xem truoc (.sld)\";"
          "      : image {"
          "        key = \"img_preview\";"
          "        width = 32;"
          "        height = 15;"
          "        fixed_width = true;"
          "        fixed_height = true;"
          "        color = 0;"
          "      }"
          "      : text {"
          "        key = \"lbl_sld\";"
          "        label = \"Chua chon Block\";"
          "        alignment = centered;"
          "        width = 32;"
          "        fixed_width = true;"
          "      }"
          "    }"
          "  }"
          "  : boxed_column {"
          "    label = \"Tuy chon chen\";"
          "    : row {"
          "      : edit_box { key = \"scl_val\"; label = \"Ty le (Scale):\"; edit_width = 8; }"
          "      : edit_box { key = \"rot_val\"; label = \"Goc xoay (do):\"; edit_width = 8; }"
          "      : toggle { key = \"rot_screen\"; label = \"Xoay bang chuot\"; }"
          "    }"
          "    : row {"
          "      : toggle { key = \"chk_multi\"; label = \"Chen lien tuc\"; }"
          "      : toggle { key = \"chk_reopen\"; label = \"Mo lai Menu sau chen\"; }"
          "      : toggle { key = \"chk_explode\"; label = \"Pha Block (Explode)\"; }"
          "    }"
          "  }"
          "  errtile;"
          "  : row {"
          "    fixed_width = true;"
          "    alignment = centered;"
          "    : button { key = \"btn_insert\"; label = \"Chen Block\"; width = 16; fixed_width = true; }"
          "    : button { key = \"btn_close\"; label = \"Dong\"; width = 12; fixed_width = true; is_cancel = true; }"
          "  }"
          "}"
         )
        (write-line line fp)
      )
      (close fp)
      fname
    )
    nil
  )
)

;; --- HAM CHEN BLOCK ---
(defun bmenu:insert-block (target scl rot rot_scr do_exp do_multi / keep_ins last_ent)
  (setq keep_ins T)
  (while keep_ins
    (setq last_ent (entlast))
    (princ (strcat "\nChon diem chen Block [" (vl-filename-base target) "]"
                   (if (= do_multi 1) " (Bam ESC de dung): " ": ")))
    (if (= rot_scr 1)
      (command "._-INSERT" target "_S" scl pause pause)
      (command "._-INSERT" target "_S" scl "_R" rot pause)
    )
    (while (> (getvar "CMDACTIVE") 0)
      (command pause)
    )
    (if (equal last_ent (entlast))
      (setq keep_ins nil)
      (progn
        (if (= do_exp 1)
          (if (and (entlast) (= (cdr (assoc 0 (entget (entlast)))) "INSERT"))
            (command "._EXPLODE" (entlast))
          )
        )
        (if (/= do_multi 1)
          (setq keep_ins nil)
        )
      )
    )
  )
)

;; --- LENH CHINH: BM ---
(defun c:BM ( / *error* old_cmdecho dcl_file dcl_id status
                all_list cur_list sel_idx sel_blk cur_dir _p
                scl_num rot_num rot_scr do_multi do_reopen do_exp
                keep_menu full_path target
                update_preview fill_list reload_dir do_filter validate_inputs )

  (defun *error* (msg)
    (if (and dcl_file (findfile dcl_file)) (vl-file-delete dcl_file))
    (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nLoi BM: " msg))
      (princ "\nDa ket thuc chen Block.")
    )
    (princ)
  )

  ;; Cap nhat anh .sld khi chon block
  (defun update_preview ( / blk sld)
    (if (and cur_list sel_idx (>= sel_idx 0) (< sel_idx (length cur_list)))
      (progn
        (setq blk (nth sel_idx cur_list))
        (setq sld (bmenu:find-sld cur_dir blk))
        (bmenu:show-slide sld)
        (if sld
          (set_tile "lbl_sld" (strcat blk ".sld"))
          (set_tile "lbl_sld" "Khong co anh .sld")
        )
      )
      (progn
        (bmenu:show-slide nil)
        (set_tile "lbl_sld" "Chua chon Block")
      )
    )
  )

  (defun fill_list (lst / idx)
    (start_list "blk_list")
    (mapcar 'add_list lst)
    (end_list)
    (set_tile "lbl_count" (strcat "Tim thay: " (itoa (length lst)) " block"))
    (if lst
      (progn
        (setq idx (if (and *bmenu:last-idx* (< *bmenu:last-idx* (length lst))) *bmenu:last-idx* 0))
        (setq sel_idx idx)
        (set_tile "blk_list" (itoa idx))
      )
      (setq sel_idx nil)
    )
    (update_preview)
  )

  (defun do_filter ( / kw)
    (setq kw (get_tile "search_txt"))
    (setq *bmenu:search* kw)
    (setq cur_list (bmenu:filter all_list kw))
    (setq *bmenu:last-idx* 0)
    (fill_list cur_list)
    (set_tile "error" "")
  )

  (defun reload_dir (new_dir / clean_dir)
    (setq clean_dir (vl-string-right-trim "\\/ " (vl-string-left-trim " " new_dir)))
    (if (and (/= clean_dir "") (vl-file-directory-p clean_dir))
      (progn
        (setq cur_dir clean_dir)
        (setq *bmenu:dir* cur_dir)
        (bmenu:save-dir cur_dir)
        (set_tile "dir_path" cur_dir)
        (setq all_list (bmenu:get-dwgs cur_dir))
        (setq cur_list (bmenu:filter all_list (get_tile "search_txt")))
        (setq *bmenu:last-idx* 0)
        (fill_list cur_list)
        (set_tile "error" "")
      )
      (set_tile "error" "Thu muc khong ton tai! Vui long kiem tra hoac bam 'Chon...'.")
    )
  )

  (defun validate_inputs ( / s_str r_str rs_str)
    (cond
      ((or (null cur_list) (null sel_idx) (< sel_idx 0) (>= sel_idx (length cur_list)))
       (set_tile "error" "Vui long chon 1 Block trong danh sach!")
       nil
      )
      ((<= (atof (setq s_str (get_tile "scl_val"))) 0.0)
       (set_tile "error" "Ty le (Scale) phai la so lon hon 0!")
       (mode_tile "scl_val" 2)
       nil
      )
      ((and (= (setq rs_str (get_tile "rot_screen")) "0")
            (null (distof (setq r_str (get_tile "rot_val")))))
       (set_tile "error" "Goc xoay phai la gia tri so hop le!")
       (mode_tile "rot_val" 2)
       nil
      )
      (T
       (setq sel_blk            (nth sel_idx cur_list)
             scl_num            (atof s_str)
             rot_scr            (atoi rs_str)
             rot_num            (if (= rot_scr 0) (atof r_str) 0.0)
             do_multi           (atoi (get_tile "chk_multi"))
             do_reopen          (atoi (get_tile "chk_reopen"))
             do_exp             (atoi (get_tile "chk_explode"))
             *bmenu:scale*      s_str
             *bmenu:rot*        (get_tile "rot_val")
             *bmenu:rot-screen* rs_str
             *bmenu:multi*      (get_tile "chk_multi")
             *bmenu:reopen*     (get_tile "chk_reopen")
             *bmenu:explode*    (get_tile "chk_explode")
             *bmenu:last-idx*   sel_idx
       )
       T
      )
    )
  )

  (setq old_cmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (setq cur_dir (bmenu:load-dir))
  (setq keep_menu T)

  (while keep_menu
    (setq dcl_file (bmenu:write-dcl))
    (if (and dcl_file (> (setq dcl_id (load_dialog dcl_file)) 0))
      (progn
        (if (new_dialog "bmenu_dlg" dcl_id)
          (progn
            (set_tile "dir_path" cur_dir)
            (set_tile "search_txt" *bmenu:search*)
            (set_tile "scl_val" *bmenu:scale*)
            (set_tile "rot_val" *bmenu:rot*)
            (set_tile "rot_screen" *bmenu:rot-screen*)
            (mode_tile "rot_val" (atoi *bmenu:rot-screen*))
            (set_tile "chk_multi" *bmenu:multi*)
            (set_tile "chk_reopen" *bmenu:reopen*)
            (set_tile "chk_explode" *bmenu:explode*)

            (setq all_list (bmenu:get-dwgs cur_dir))
            (setq cur_list (bmenu:filter all_list *bmenu:search*))
            (fill_list cur_list)
            (if (not (vl-file-directory-p cur_dir))
              (set_tile "error" "Thu muc mac dinh khong ton tai. Bam 'Chon...' de chon thu muc.")
            )

            (action_tile "dir_path"    "(reload_dir $value)")
            (action_tile "btn_refresh" "(reload_dir (get_tile \"dir_path\"))")
            (action_tile "btn_browse"
              "(if (setq _p (bmenu:browse-folder \"Chon thu muc chua cac file Block (.dwg)\" cur_dir))
                 (progn (set_tile \"search_txt\" \"\") (setq *bmenu:search* \"\") (reload_dir _p)))"
            )
            (action_tile "search_txt"  "(do_filter)")
            (action_tile "btn_filter"  "(do_filter)")
            (action_tile "btn_clear"   "(set_tile \"search_txt\" \"\") (do_filter)")
            (action_tile "blk_list"
              "(setq sel_idx (atoi $value))
               (update_preview)
               (if (= $reason 4) (if (validate_inputs) (done_dialog 1)))"
            )
            (action_tile "rot_screen"  "(mode_tile \"rot_val\" (atoi $value))")
            (action_tile "btn_insert"  "(if (validate_inputs) (done_dialog 1))")
            (action_tile "btn_close"   "(done_dialog 0)")

            (setq status (start_dialog))
          )
          (setq status 0)
        )
        (unload_dialog dcl_id)
        (if (findfile dcl_file) (vl-file-delete dcl_file))
        (setq dcl_file nil)

        (if (= status 1)
          (progn
            (setq full_path (strcat (vl-string-right-trim "\\/" cur_dir) "\\" sel_blk ".dwg"))
            (setq target (if (tblsearch "BLOCK" sel_blk) sel_blk full_path))
            (if (or (tblsearch "BLOCK" sel_blk) (findfile full_path))
              (bmenu:insert-block target scl_num rot_num rot_scr do_exp do_multi)
              (alert (strcat "Khong tim thay file:\n" full_path))
            )
            (if (/= do_reopen 1)
              (setq keep_menu nil)
            )
          )
          (setq keep_menu nil)
        )
      )
      (progn
        (alert "Khong the khoi tao hop thoai DCL!")
        (setq keep_menu nil)
      )
    )
  )

  (setvar "CMDECHO" old_cmdecho)
  (princ)
)

(princ "\nDa tai Lisp Menu Block (+ SLD Preview). Go lenh [BM] de su dung.")
(princ)
