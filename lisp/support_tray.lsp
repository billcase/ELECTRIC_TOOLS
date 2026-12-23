(vl-load-com)

;; =========================================================================
;; T4P - RẢI GIÁ ĐỠ THANG MÁNG CÁP TỰ ĐỘNG (ZWCAD / AUTOCAD)
;; Block mẫu: support_elec_temp.dwg (nằm cùng thư mục thang máng)
;; =========================================================================

;; --- 1. BIẾN TOÀN CỤC LƯU THIẾT LẬP ---
(if (not *tray_folder*)
  (setq *tray_folder*
    (if (and (boundp 'e_env_var) (= (type e_env_var) 'STR))
      (strcat e_env_var "electric\\")
      ""
    )
  )
)
(if (not *sup_src_blk*)  (setq *sup_src_blk*  "support_elec_temp"))
(if (not *sup_spacing*)  (setq *sup_spacing*  "1500"))
(if (not *sup_end_off*)  (setq *sup_end_off*  "300"))
(if (not *sup_extra*)    (setq *sup_extra*    "100"))
(if (not *sup_merge*)    (setq *sup_merge*    "1"))
(if (not *sup_equal*)    (setq *sup_equal*    "1"))
(if (not *sup_del_old*)  (setq *sup_del_old*  "0"))

;; --- 2. HÀM TIỆN ÍCH ĐỘC LẬP ---
(defun _sup_rtd (a) (* 180.0 (/ a pi)))

(defun _sup_norm_ang (a)
  (while (> a pi) (setq a (- a (* 2.0 pi))))
  (while (<= a (- pi)) (setq a (+ a (* 2.0 pi))))
  a
)

(defun _sup_ceil (x / fx)
  (setq fx (fix x))
  (if (> x (+ fx 1e-6)) (1+ fx) fx)
)

(defun _sup_pt_z (pt z)
  (list (float (car pt)) (float (cadr pt)) (if (numberp z) (float z) 0.0))
)

(defun _sup_ent_ang (ed / a)
  (if (setq a (assoc 50 ed)) (cdr a) 0.0)
)

(defun _sup_ent_alive (e / o)
  (and e (= (type e) 'ENAME)
       (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
       (not (vl-catch-all-error-p o))
       (not (vlax-erased-p o)))
)

(defun _sup_get_eff_name (ent / ed bname obj)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)))
    (progn
      (setq bname (cdr (assoc 2 ed)))
      (if (and bname (wcmatch (strcase bname) "`*U*"))
        (progn
          (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
          (if (and (not (vl-catch-all-error-p obj)) (vlax-property-available-p obj 'EffectiveName))
            (setq bname (vla-get-EffectiveName obj))
          )
        )
      )
      (if bname bname "")
    )
    ""
  )
)

;; Nhận diện block máng thẳng: LADDER_W500L3000 / TRAY_W400L2000 / TRUNK_W300L2500
(defun _sup_parse_tray (bname / up typ pos_w pos_l w_val l_val)
  (setq up (strcase bname))
  (cond
    ((wcmatch up "LADDER_W#*L#*") (setq typ "LADDER"))
    ((wcmatch up "TRAY_W#*L#*")   (setq typ "TRAY"))
    ((wcmatch up "TRUNK_W#*L#*")  (setq typ "TRUNK"))
  )
  (if (and typ
           (setq pos_w (vl-string-search "_W" up))
           (setq pos_l (vl-string-search "L" up pos_w)))
    (progn
      (setq w_val (atof (substr up (+ pos_w 3) (- pos_l (+ pos_w 2))))
            l_val (atof (substr up (+ pos_l 2))))
      (if (and (> w_val 0.0) (> l_val 0.0))
        (list w_val l_val typ)
        nil
      )
    )
  )
)

;; Nạp block mẫu support_elec_temp.dwg im lặng
(defun _sup_load_block (blkname / filepath doc ms pt obj res)
  (if (tblsearch "BLOCK" blkname)
    (setq res T)
    (progn
      (setq filepath (findfile (strcat *tray_folder* blkname ".dwg")))
      (if (not filepath) (setq filepath (findfile (strcat blkname ".dwg"))))
      (if filepath
        (progn
          (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
                ms  (vla-get-ModelSpace doc)
                pt  (vlax-3d-point '(0.0 0.0 0.0))
                obj (vl-catch-all-apply 'vla-InsertBlock (list ms pt filepath 1.0 1.0 1.0 0.0)))
          (if (not (vl-catch-all-error-p obj))
            (progn (vla-Delete obj) (setq res T))
          )
        )
      )
    )
  )
  res
)

;; Cập nhật chiều dài Dynamic Block giá đỡ
(defun _sup_set_dyn_len (ent len_val / obj props prop p_name up_name matched fallback_prop ro val)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and (not (vl-catch-all-error-p obj))
               (vlax-property-available-p obj 'IsDynamicBlock)
               (= (vla-get-IsDynamicBlock obj) :vlax-true))
        (progn
          (setq props (vl-catch-all-apply 'vla-GetDynamicBlockProperties (list obj)))
          (if (not (vl-catch-all-error-p props))
            (progn
              (setq props (vl-catch-all-apply 'vlax-safearray->list (list (vlax-variant-value props))))
              (if (and (not (vl-catch-all-error-p props)) (vl-consp props))
                (progn
                  (setq matched nil fallback_prop nil)
                  (foreach prop props
                    (setq p_name (vl-catch-all-apply 'vla-get-PropertyName (list prop)))
                    (if (and (not (vl-catch-all-error-p p_name)) (= (type p_name) 'STR))
                      (progn
                        (setq up_name (strcase p_name))
                        (if (member up_name '("DISTANCE1" "DISTANCE" "LENGTH" "LEN" "L" "WIDTH" "W" "CHIEUDAI"))
                          (progn
                            (vl-catch-all-apply 'vla-put-Value (list prop (vlax-make-variant (float len_val))))
                            (setq matched T)
                          )
                          (if (and (not fallback_prop)
                                   (not (wcmatch up_name "ORIGIN*,VISIBILITY*,FLIP*,ANGLE*,BASE*")))
                            (progn
                              (setq ro  (vl-catch-all-apply 'vla-get-ReadOnly (list prop))
                                    val (vl-catch-all-apply 'vla-get-Value (list prop)))
                              (if (and (not (vl-catch-all-error-p ro)) (= ro :vlax-false)
                                       (not (vl-catch-all-error-p val))
                                       (numberp (vl-catch-all-apply 'vlax-variant-value (list val))))
                                (setq fallback_prop prop)
                              )
                            )
                          )
                        )
                      )
                    )
                  )
                  (if (and (not matched) fallback_prop)
                    (vl-catch-all-apply 'vla-put-Value (list fallback_prop (vlax-make-variant (float len_val))))
                  )
                  (vl-catch-all-apply 'vla-Update (list obj))
                )
              )
            )
          )
        )
      )
    )
  )
)

;; Đo tâm hình học thực tế của giá đỡ sau khi kéo Dynamic Block (tự căn giữa kể cả khi block kéo lệch 1 bên)
(defun _sup_get_bbox_center (ent / obj res pmin pmax)
  (if (and ent (_sup_ent_alive ent))
    (progn
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (not (vl-catch-all-error-p obj))
        (progn
          (vl-catch-all-apply 'vla-Update (list obj))
          (entupd ent)
          (setq res (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'pmin 'pmax)))
          (if (and (not (vl-catch-all-error-p res)) pmin pmax)
            (progn
              (setq pmin (vlax-safearray->list pmin)
                    pmax (vlax-safearray->list pmax))
              (list (/ (+ (car pmin) (car pmax)) 2.0)
                    (/ (+ (cadr pmin) (cadr pmax)) 2.0)
                    0.0)
            )
            '(0.0 0.0 0.0)
          )
        )
        '(0.0 0.0 0.0)
      )
    )
    '(0.0 0.0 0.0)
  )
)

;; Tạo (hoặc cập nhật lại) block tĩnh SUPPORT_ELEC_L<len> với điểm gốc đặt đúng tâm hình học
(defun _sup_ensure_block (sup_len force_redef / bname ent ss base_pt old_cmd old_exp)
  (setq bname (strcat "SUPPORT_ELEC_L" (rtos sup_len 2 0)))
  (if (or force_redef (not (tblsearch "BLOCK" bname)))
    (if (_sup_load_block *sup_src_blk*)
      (if (entmake (list '(0 . "INSERT") (cons 2 *sup_src_blk*) '(10 0.0 0.0 0.0) '(50 . 0.0)))
        (progn
          (setq ent (entlast))
          (_sup_set_dyn_len ent sup_len)
          (setq base_pt (_sup_get_bbox_center ent)
                ss      (ssadd ent)
                old_cmd (getvar "CMDECHO")
                old_exp (getvar "EXPERT"))
          (setvar "CMDECHO" 0)
          (setvar "EXPERT" 0)
          (if (tblsearch "BLOCK" bname)
            (vl-cmdf "._-block" bname "_Y" "_non" (trans base_pt 0 1) ss "")
            (vl-cmdf "._-block" bname "_non" (trans base_pt 0 1) ss "")
          )
          (setvar "EXPERT" old_exp)
          (setvar "CMDECHO" old_cmd)
          (if (_sup_ent_alive ent) (entdel ent))
        )
      )
      (princ (strcat "\nLoi: Khong tim thay file " *tray_folder* *sup_src_blk* ".dwg"))
    )
  )
  (if (tblsearch "BLOCK" bname) bname nil)
)

;; --- 3. GOM TUYẾN MÁNG THẲNG LIÊN TIẾP & TÍNH TỌA ĐỘ RẢI ---
(defun _sup_group_runs (tray_list merge_flag / visited runs it cur_idx p_s p_e run_ang w typ z
                                              keep_go best best_d cand c_idx c0 c1 c_ang
                                              near_p far_p d_gap proj_adv)
  (setq visited (list) runs (list))
  (if (not merge_flag)
    (foreach it tray_list
      (setq runs (cons (list (nth 1 it) (nth 2 it) (nth 3 it) (nth 4 it) (nth 7 it)) runs))
    )
    (foreach it tray_list
      (setq cur_idx (nth 0 it))
      (if (not (member cur_idx visited))
        (progn
          (setq visited (cons cur_idx visited)
                p_s     (nth 1 it)
                p_e     (nth 2 it)
                run_ang (nth 3 it)
                w       (nth 4 it)
                typ     (nth 6 it)
                z       (nth 7 it))

          ;; Mở rộng về phía trước (hướng run_ang)
          (setq keep_go T)
          (while keep_go
            (setq best nil best_d 1e9)
            (foreach cand tray_list
              (setq c_idx (nth 0 cand))
              (if (and (not (member c_idx visited))
                       (= (nth 6 cand) typ)
                       (< (abs (- (nth 4 cand) w)) 1.0)
                       (< (abs (- (nth 7 cand) z)) 5.0))
                (progn
                  (setq c0 (nth 1 cand) c1 (nth 2 cand) c_ang (nth 3 cand)
                        near_p nil far_p nil)
                  (cond
                    ((<= (abs (_sup_rtd (_sup_norm_ang (- c_ang run_ang)))) 2.0)
                     (setq near_p c0 far_p c1))
                    ((<= (abs (_sup_rtd (_sup_norm_ang (- (+ c_ang pi) run_ang)))) 2.0)
                     (setq near_p c1 far_p c0))
                  )
                  (if near_p
                    (progn
                      (setq d_gap (distance p_e near_p)
                            proj_adv (+ (* (- (car far_p) (car p_e)) (cos run_ang))
                                        (* (- (cadr far_p) (cadr p_e)) (sin run_ang))))
                      (if (and (<= d_gap 25.0) (> proj_adv 10.0) (< d_gap best_d))
                        (setq best_d d_gap best (list c_idx far_p))
                      )
                    )
                  )
                )
              )
            )
            (if best
              (setq visited (cons (car best) visited)
                    p_e     (cadr best))
              (setq keep_go nil)
            )
          )

          ;; Mở rộng về phía sau (hướng run_ang + pi)
          (setq keep_go T)
          (while keep_go
            (setq best nil best_d 1e9)
            (foreach cand tray_list
              (setq c_idx (nth 0 cand))
              (if (and (not (member c_idx visited))
                       (= (nth 6 cand) typ)
                       (< (abs (- (nth 4 cand) w)) 1.0)
                       (< (abs (- (nth 7 cand) z)) 5.0))
                (progn
                  (setq c0 (nth 1 cand) c1 (nth 2 cand) c_ang (nth 3 cand)
                        near_p nil far_p nil)
                  (cond
                    ((<= (abs (_sup_rtd (_sup_norm_ang (- c_ang run_ang)))) 2.0)
                     (setq near_p c1 far_p c0))
                    ((<= (abs (_sup_rtd (_sup_norm_ang (- (+ c_ang pi) run_ang)))) 2.0)
                     (setq near_p c0 far_p c1))
                  )
                  (if near_p
                    (progn
                      (setq d_gap (distance p_s near_p)
                            proj_adv (+ (* (- (car p_s) (car far_p)) (cos run_ang))
                                        (* (- (cadr p_s) (cadr far_p)) (sin run_ang))))
                      (if (and (<= d_gap 25.0) (> proj_adv 10.0) (< d_gap best_d))
                        (setq best_d d_gap best (list c_idx far_p))
                      )
                    )
                  )
                )
              )
            )
            (if best
              (setq visited (cons (car best) visited)
                    p_s     (cadr best))
              (setq keep_go nil)
            )
          )

          (setq runs (cons (list p_s p_e run_ang w z) runs))
        )
      )
    )
  )
  runs
)

;; Tính danh sách khoảng cách đặt giá đỡ dọc theo 1 tuyến có tổng chiều dài total_len
(defun _sup_calc_positions (total_len spacing end_off equal_flag / pos_list span n_seg step i d last_d)
  (setq pos_list (list))
  (cond
    ((< total_len 100.0)
     nil
    )
    ((<= total_len (+ (* 2.0 end_off) 1.0))
     (setq pos_list (list (/ total_len 2.0)))
    )
    (t
     (setq span (- total_len (* 2.0 end_off)))
     (if equal_flag
       (progn
         (setq n_seg (max 1 (_sup_ceil (/ span spacing)))
               step  (/ span (float n_seg))
               i     0)
         (while (<= i n_seg)
           (setq pos_list (cons (+ end_off (* i step)) pos_list)
                 i (1+ i))
         )
       )
       (progn
         (setq d end_off last_d (- total_len end_off))
         (while (< d (- last_d 50.0))
           (setq pos_list (cons d pos_list)
                 d (+ d spacing))
         )
         (setq pos_list (cons last_d pos_list))
       )
     )
    )
  )
  (reverse pos_list)
)

;; --- 4. LỆNH CHÍNH T4SP ---
(defun c:t4p ( / *error* acapp acdoc old_cmd old_os old_att old_exp undo_mark dcl_file dcl_id f
                  dlg_res spacing end_off extra_len merge_flag equal_flag del_old_flag
                  ss i e ed bname info e_w e_len ep0 e_ang z c0 c1
                  tray_list old_sups runs run p_s p_e run_ang total_len sup_len sup_key built_blks b_sup
                  dists d pt_ins cnt_sup cnt_del)
  (setq acapp (vlax-get-acad-object)
        acdoc (vla-get-ActiveDocument acapp)
        old_cmd (getvar "CMDECHO")
        old_os  (getvar "OSMODE")
        old_att (getvar "ATTREQ")
        old_exp (getvar "EXPERT")
        undo_mark nil dcl_file nil dcl_id nil)

  (defun *error* (msg)
    (if dcl_id (vl-catch-all-apply 'unload_dialog (list dcl_id)))
    (if (and dcl_file (findfile dcl_file)) (vl-file-delete dcl_file))
    (if undo_mark (vl-catch-all-apply 'vla-EndUndoMark (list acdoc)))
    (setvar "CMDECHO" old_cmd)
    (setvar "OSMODE"  old_os)
    (setvar "ATTREQ"  old_att)
    (setvar "EXPERT"  old_exp)
    (if (and msg (= (type msg) 'STR) (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  ;; 1) Tạo & hiển thị hộp thoại DCL
  (setq dcl_file (vl-filename-mktemp "t4sp.dcl")
        f (open dcl_file "w"))
  (write-line "supDlg : dialog {" f)
  (write-line "  label = \"Tu dong dat gia do thang mang cap (T4P)\";" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"Cai dat thong so gia do (mm)\";" f)
  (write-line "    : edit_box { label = \"Khoang cach gia do (Spacing):\"; key = \"sp\"; edit_width = 10; }" f)
  (write-line "    : edit_box { label = \"Cach dau mang (End Offset):\";   key = \"eo\"; edit_width = 10; }" f)
  (write-line "    : edit_box { label = \"Cong them chieu dai (W +):\";    key = \"ex\"; edit_width = 10; }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"Tuy chon\";" f)
  (write-line "    : toggle { label = \"Gop cac doan mang thang lien tiep\";         key = \"mg\"; }" f)
  (write-line "    : toggle { label = \"Chia deu khoang cach (<= Spacing)\";         key = \"eq\"; }" f)
  (write-line "    : toggle { label = \"Xoa gia do cu co san trong vung quet\";      key = \"dl\"; }" f)
  (write-line "  }" f)
  (write-line "  ok_cancel;" f)
  (write-line "}" f)
  (close f)

  (setq dcl_id (load_dialog dcl_file))
  (if (not (new_dialog "supDlg" dcl_id))
    (progn (princ "\nKhong the mo hop thoai DCL.") (*error* nil))
    (progn
      (set_tile "sp" *sup_spacing*)
      (set_tile "eo" *sup_end_off*)
      (set_tile "ex" *sup_extra*)
      (set_tile "mg" *sup_merge*)
      (set_tile "eq" *sup_equal*)
      (set_tile "dl" *sup_del_old*)
      (action_tile "accept"
        (strcat
          "(if (<= (atof (get_tile \"sp\")) 0.0)"
          "  (alert \"Khoang cach gia do phai lon hon 0!\")"
          "  (progn"
          "    (setq *sup_spacing* (get_tile \"sp\")"
          "          *sup_end_off* (get_tile \"eo\")"
          "          *sup_extra*   (get_tile \"ex\")"
          "          *sup_merge*   (get_tile \"mg\")"
          "          *sup_equal*   (get_tile \"eq\")"
          "          *sup_del_old* (get_tile \"dl\"))"
          "    (done_dialog 1)))"
        )
      )
      (setq dlg_res (start_dialog))
      (unload_dialog dcl_id) (setq dcl_id nil)
      (vl-file-delete dcl_file) (setq dcl_file nil)

      (if (= dlg_res 1)
        (progn
          (setq spacing      (atof *sup_spacing*)
                end_off      (max 0.0 (atof *sup_end_off*))
                extra_len    (max 0.0 (atof *sup_extra*))
                merge_flag   (= *sup_merge* "1")
                equal_flag   (= *sup_equal* "1")
                del_old_flag (= *sup_del_old* "1"))

          (if (not (_sup_load_block *sup_src_blk*))
            (princ (strcat "\nKhong tim thay block mau \"" *sup_src_blk* ".dwg\" trong thu muc: " *tray_folder*))
            (progn
              (princ "\nQuet chon toan bo thang mang cap can rai gia do: ")
              (setq ss (ssget '((0 . "INSERT"))))
              (if ss
                (progn
                  (setvar "CMDECHO" 0)
                  (setvar "OSMODE"  0)
                  (setvar "ATTREQ"  0)
                  (vla-StartUndoMark acdoc) (setq undo_mark T)

                  ;; 2) Lọc các block máng thẳng & giá đỡ cũ (nếu có)
                  (setq tray_list (list) old_sups (list) i 0)
                  (while (< i (sslength ss))
                    (setq e (ssname ss i) i (1+ i))
                    (if (_sup_ent_alive e)
                      (progn
                        (setq bname (_sup_get_eff_name e))
                        (cond
                          ((setq info (_sup_parse_tray bname))
                           (setq ed    (entget e)
                                 e_w   (nth 0 info)
                                 e_len (nth 1 info)
                                 ep0   (cdr (assoc 10 ed))
                                 e_ang (_sup_ent_ang ed)
                                 z     (if (>= (length ep0) 3) (caddr ep0) 0.0)
                                 c0    (_sup_pt_z (polar ep0 (+ e_ang (/ pi 2.0)) (/ e_w 2.0)) z)
                                 c1    (_sup_pt_z (polar c0 e_ang e_len) z))
                           (setq tray_list (cons (list i c0 c1 e_ang e_w e_len (nth 2 info) z) tray_list))
                          )
                          ((and del_old_flag
                                (or (wcmatch (strcase bname) "SUPPORT_ELEC*")
                                    (= (strcase bname) (strcase *sup_src_blk*))))
                           (setq old_sups (cons e old_sups))
                          )
                        )
                      )
                    )
                  )

                  ;; Xóa giá đỡ cũ trong vùng chọn nếu người dùng bật tùy chọn
                  (setq cnt_del 0)
                  (if del_old_flag
                    (foreach e old_sups
                      (if (_sup_ent_alive e) (progn (entdel e) (setq cnt_del (1+ cnt_del))))
                    )
                  )

                  ;; 3) Gom tuyến & rải giá đỡ (tự căn tâm chuẩn)
                  (setq runs (_sup_group_runs tray_list merge_flag)
                        built_blks (list)
                        cnt_sup 0)
                  (foreach run runs
                    (setq p_s       (nth 0 run)
                          p_e       (nth 1 run)
                          run_ang   (nth 2 run)
                          e_w       (nth 3 run)
                          z         (nth 4 run)
                          total_len (distance p_s p_e)
                          sup_len   (+ e_w extra_len)
                          sup_key   (fix (+ sup_len 0.5)))
                    (if (setq b_sup (_sup_ensure_block sup_len (not (member sup_key built_blks))))
                      (progn
                        (if (not (member sup_key built_blks))
                          (setq built_blks (cons sup_key built_blks))
                        )
                        (setq dists (_sup_calc_positions total_len spacing end_off equal_flag))
                        (foreach d dists
                          (setq pt_ins (_sup_pt_z (polar p_s run_ang d) z))
                          (if (entmake (list '(0 . "INSERT")
                                             (cons 2 b_sup)
                                             (cons 10 pt_ins)
                                             (cons 50 run_ang)))
                            (setq cnt_sup (1+ cnt_sup))
                          )
                        )
                      )
                    )
                  )

                  (princ (strcat "\nHoan thanh: Da rai " (itoa cnt_sup) " gia do tren "
                                 (itoa (length runs)) " tuyen mang"
                                 (if (> cnt_del 0) (strcat " (da xoa " (itoa cnt_del) " gia do cu)") "") "."))
                )
                (princ "\nChua chon doi tuong nao.")
              )
            )
          )
        )
      )
      (*error* nil)
    )
  )
  (princ)
)