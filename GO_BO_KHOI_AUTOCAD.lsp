;;; ==========================================================================
;;; GO_BO_KHOI_AUTOCAD.LSP - KEO THA VAO AUTOCAD DE GO BO SACH ELECTRIC TOOLS
;;; Email: ngocbach@gmail.com
;;; Tel: 0985600078
;;; ==========================================================================
(vl-load-com)

(defun bill:uninst-startup ( / reg_key num i val kept k upv)
  (setq reg_key (strcat "HKEY_CURRENT_USER\\"
                        (vlax-product-key)
                        "\\Profiles\\"
                        (getvar "CPROFILE")
                        "\\Dialogs\\Appload\\Startup"))
  (setq num (vl-registry-read reg_key "NumStartup"))
  (if (and num (= (type num) 'STR) (> (atoi num) 0))
    (progn
      (setq num (atoi num) i 1 kept (list))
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
      (setq k 1)
      (foreach val kept
        (vl-registry-write reg_key (strcat (itoa k) "Startup") val)
        (setq k (1+ k))
      )
      (vl-registry-write reg_key "NumStartup" (itoa (length kept)))
    )
  )
)

(defun bill:uninst-support (root / files cur parts kept p norm_r new_s)
  (if (and root (= (type root) 'STR) (/= root ""))
    (progn
      (setq files  (vla-get-Files (vla-get-Preferences (vlax-get-acad-object)))
            cur    (vla-get-SupportPath files)
            norm_r (strcase (vl-string-right-trim "\\/" (vl-string-translate "/" "\\" root)))
            parts  (list)
            kept   (list))
      (while (setq p (vl-string-search ";" cur))
        (setq parts (append parts (list (substr cur 1 p)))
              cur   (substr cur (+ p 2)))
      )
      (if (/= cur "") (setq parts (append parts (list cur))))
      (foreach p parts
        (if (not (vl-string-search norm_r (strcase (vl-string-translate "/" "\\" p))))
          (setq kept (append kept (list p)))
        )
      )
      (setq new_s "")
      (foreach p kept
        (setq new_s (if (= new_s "") p (strcat new_s ";" p)))
      )
      (vl-catch-all-apply 'vla-put-SupportPath (list files new_s))
    )
  )
)

(defun bill:uninst-manual ( / )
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
)

(defun bill:uninst-run ( / old_cmd root)
  (setq old_cmd (getvar "CMDECHO")
        root    (vl-registry-read "HKEY_CURRENT_USER\\Software\\BillElectricTools" "RootPath"))
  (setvar "CMDECHO" 0)
  (if (menugroup "ELECTRIC_TOOLS")
    (vl-catch-all-apply
      '(lambda ( / )
         (vla-Unload (vla-Item (vla-get-MenuGroups (vlax-get-acad-object)) "ELECTRIC_TOOLS"))
       )
      nil
    )
  )
  (if (menugroup "ELECTRIC_TOOLS")
    (vl-catch-all-apply 'vl-cmdf (list "_.MENUUNLOAD" "ELECTRIC_TOOLS"))
  )
  (vl-catch-all-apply 'bill:uninst-manual nil)
  (vl-catch-all-apply 'bill:uninst-startup nil)
  (vl-registry-delete "HKEY_CURRENT_USER\\Software\\BillElectricTools" "StartupRoot")
  (vl-registry-delete "HKEY_CURRENT_USER\\Software\\BillElectricTools" "MenuInstalled")
  (if root (bill:uninst-support root))
  (setvar "CMDECHO" old_cmd)
  (alert "Da go bo Menu, Toolbar va Startup Suite cua ELECTRIC TOOLS khoi AutoCAD.\n(Thu muc goc tren o cung khong bi xoa.)")
  (princ)
)

(bill:uninst-run)
(princ)
