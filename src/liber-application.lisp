(in-package :liber)

(defvar *app*)

(defvar groups  '((group1 (key1 accessor1 default1)
                          (key2 accessor2)
                          key3)
                  (group2 key1)
                  group3))



(defvar keyvalues '(("Directories and Files"
                     ("ASDF" liber-asdf liber-set-asdf "cl-cffi-gtk4")
                     ("Main_Package" liber-main-package liber-set-main-package "GTK")
                     ("Other_Packages" liber-other-packages liber-set-other-packages
                      "GDK, GSK, GDK-PIXBUF, GLIB, GOBJECT, GIO, PANGO, CAIRO, GRAPHENE")
                     ("Base_Directory" liber-base-directory liber-set-base-directory "")
                     ("Output_Directory" liber-output-directory liber-set-output-directory "doc/")
                     ("CSS_File" liber-css-file liber-set-css-file "default.css")
                     ("Icon_File" liber-icon-file liber-set-icon-file "lambda.icon"))
                    "Date/Author/Heading"
                    "Flags"
                   ))

(gobject:define-gobject-subclass "Liber" liber
  (:superclass gtk:application
   :export t
   :interfaces ())
  ((asdf
    liber-asdf
    "asdf" "gchararray" t t)
   (asdf-entry
    liber-asdf-entry
    "asdf-entry" "GtkWidget" t t)
   (main-package
    liber-main-package
    "main-package" "gchararray" t t)
   (main-package-entry
    liber-main-package-entry
    "main-package-entry" "GtkWidget" t t)
   (other-packages
    liber-other-packages
    "other-packages" "gchararray" t t)
   (other-packages-entry
    liber-other-packages-entry
    "other-packages-entry" "GtkWidget" t t)
   (base-directory
    liber-base-directory
    "base-directory" "gchararray" t t)
   (base-directory-entry
    liber-base-directory-entry
    "base-directory-entry" "GtkWidget" t t)
   (output-directory
    liber-output-directory
    "output-directory" "gchararray" t t)
   (output-directory-entry
    liber-output-directory-entry
    "output-directory-entry" "GtkWidget" t t)
   (css-file
    liber-css-file
    "css-file" "gchararray" t t)
   (css-file-entry
    liber-css-file-entry
    "css-file-entry" "GtkWidget" t t)
   (icon-file
    liber-icon-file
    "icon-file" "gchararray" t t)
   (icon-file-entry
    liber-icon-file-entry
    "icon-file-entry" "GtkWidget" t t)
  ))

(defun liber-set-asdf (application value)
  (setf (liber-asdf application) value))
(defun liber-set-main-package (application value)
  (setf (liber-main-package application) value))
(defun liber-set-other-packages (application value)
  (setf (liber-other-packages application) value))
(defun liber-set-base-directory (application value)
  (setf (liber-base-directory application) value))
(defun liber-set-output-directory (application value)
  (setf (liber-output-directory application) value))
(defun liber-set-css-file (application value)
  (setf (liber-css-file application) value))
(defun liber-set-icon-file (application value)
  (setf (liber-icon-file application) value))

;;; ----------------------------------------------------------------------------

(defun test ()
  (dolist (group groups)

    (format t "~&~%")
    (format t "  group : ~a~%" (first (glib-sys:mklist group)))
    (format t "   keys : ~a~%" (rest (glib-sys:mklist group)))

    (dolist (key (rest (glib-sys:mklist group)))
      (format t "    key : ~a~%" key)
      (destructuring-bind (key1 &optional accessor1 default1)
          (glib-sys:mklist key)
        (format t "   key1 : ~a~%" key1)
        (format t "   asc1 : ~a~%" accessor1)
        (format t "   def1 : ~a~%" default1)
))))

(defun set-default-values (application)
  (dolist (group keyvalues)
    (dolist (keylst (rest (glib-sys:mklist group)))

      (destructuring-bind (key getter setter value) (glib-sys:mklist keylst)

        (when accessor
          (format t " key : ~a~%" key)
          (format t " acc : ~a~%" accessor)
          (format t " val : ~a~%" value)

          (funcall setter application value)

  )))))


(defun set-application-entries (builder application)

  (setf (liber-asdf-entry application) (gtk:builder-object builder "asdf_entry"))
  (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-asdf-entry application)))
        (liber-asdf application))

  (setf (liber-main-package-entry application) (gtk:builder-object builder "main_package_entry"))
  (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-main-package-entry application)))
        (liber-main-package application))

  (setf (liber-other-packages-entry application) (gtk:builder-object builder "other_packages_entry"))
  (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-other-packages-entry application)))
        (liber-other-packages application))

  (setf (liber-base-directory-entry application) (gtk:builder-object builder "base_directory_entry"))
  (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-base-directory-entry application)))
        (liber-base-directory application))

  (setf (liber-output-directory-entry application) (gtk:builder-object builder "output_directory_entry"))
  (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-output-directory-entry application)))
        (liber-output-directory application))

  (setf (liber-css-file-entry application) (gtk:builder-object builder "css_file_entry"))
  (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-css-file-entry application)))
        (liber-css-file application))

  (setf (liber-icon-file-entry application) (gtk:builder-object builder "icon_file_entry"))
  (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-icon-file-entry application)))
        (liber-icon-file application))


  ;; FIXME: Does this binding work?
  (g:object-bind-property application
                          "asdf"
                          (gtk:entry-buffer (liber-asdf-entry application))
                          "text"
                          :bidirectional)
)

;;; ----------------------------------------------------------------------------

(defun asdf-entry-activate (entry)
  (let* ((buffer (gtk:entry-buffer entry))
         (text (string-downcase (gtk:entry-buffer-text buffer)))
         (asdf (asdf:find-system text nil))
         (attrlist (pango:attr-list-new))
         (attr1 (pango:attribute-new :foreground 0 #xffffffff 0 0 0))
         (attr2 (pango:attribute-new :foreground 0 #xffffffff #xffff 0 0)))

    (if asdf
        (pango:attr-list-insert attrlist attr1)
        (pango:attr-list-insert attrlist attr2))

    (setf (gtk:entry-attributes entry) attrlist)
    (setf (gtk:entry-buffer-text buffer) text)
    (setf (gtk:editable-position entry) -1)

    (when asdf
      (let ((base (namestring (asdf:component-pathname asdf))))
        (setf (liber-base-directory *app*) base)
        (setf (gtk:entry-buffer-text (gtk:entry-buffer (liber-base-directory-entry *app*))) base)))

))

(defun main-package-entry-activate (entry)
  (let* ((buffer (gtk:entry-buffer entry))
         (text (string-upcase (gtk:entry-buffer-text buffer)))
         (package (find-package text))
         (attrlist (pango:attr-list-new))
         (attr1 (pango:attribute-new :foreground 0 #xffffffff 0 0 0))
         (attr2 (pango:attribute-new :foreground 0 #xffffffff #xffff 0 0)))

    (if package
        (pango:attr-list-insert attrlist attr1)
        (pango:attr-list-insert attrlist attr2))

    (setf (gtk:entry-attributes entry) attrlist)
    (setf (gtk:entry-buffer-text buffer) text)
    (setf (gtk:editable-position entry) -1)

))

(defun other-packages-entry-activate (entry)
  (let* ((buffer (gtk:entry-buffer entry))
         (text (string-upcase (gtk:entry-buffer-text buffer)))
         ;; TODO: Use split-sequence-if
         (packages (split-sequence:split-sequence #\, text)))

    (dolist (package packages)
      (format t "   package : ~a~%" package)
    )



))

(defun load-from-key-file (application)
  (let ((path (glib-sys:sys-path "liber.ini")))
    ;; Set default values
    (set-default-values application)
    ;; Load values form .ini file
    (when (probe-file path)
      (g:with-key-file-from-file (keyfile path :keep-comments)
        (format t "~&Loading .ini file.~%")
        (format t "ASDF : ~a~%"
                  (g:key-file-value keyfile "Directories and Files" "ASDF"))
        (format t "Main Package : ~a~%"
                  (g:key-file-value keyfile "Directories and Files" "Main Package"))

        (setf (liber-asdf application)
              (g:key-file-value keyfile "Directories and Files" "ASDF"))
        (setf (liber-main-package application)
              (g:key-file-value keyfile "Directories and Files" "Main Package"))

      ))
))

(defun save-to-key-file (application)
  (let ((path (glib-sys:sys-path "liber.ini")))
    (g:with-key-file (keyfile)

      (format t "Save to .ini file~%")

      (setf (g:key-file-value keyfile "Directories and Files" "ASDF")
            (liber-asdf application))
      (setf (g:key-file-value keyfile "Directories and Files" "Main Package")
            (liber-main-package application))
      (setf (g:key-file-value keyfile "Directories and Files" "Other Packages")
            (liber-other-packages application))
      (setf (g:key-file-value keyfile "Directories and Files" "Base Directory")
            (liber-base-directory application))
      (setf (g:key-file-value keyfile "Directories and Files" "Output Directory")
            (liber-output-directory application))
      (setf (g:key-file-value keyfile "Directories and Files" "CSS File")
            (liber-css-file application))
      (setf (g:key-file-value keyfile "Directories and Files" "Icon File")
            (liber-icon-file application))

      (g:key-file-save-to-file keyfile path)
)))

;;; ----------------------------------------------------------------------------

#|
  builder = gtk_builder_new_from_resource ("/org/gtk/exampleapp/gears-menu.ui");
  menu = G_MENU_MODEL (gtk_builder_get_object (builder, "menu"));
  gtk_menu_button_set_menu_model (GTK_MENU_BUTTON (win->gears), menu);
  g_object_unref (builder);
|#


(defun liber (&rest argv)
  (let (;; Create application
        (app (make-instance 'liber
                            :flags :default-flags
                            :application-id "com.crategus.liber")))
    (setf *app* app)
    ;; Connect signal "activate" to the application
    (g:signal-connect app "activate"
        (lambda (application)
          ;; Create application window
          (let* ((path (glib-sys:sys-path "src/liber.ui"))
                 (builder (gtk:builder-new-from-file path))
                 (gears (gtk:builder-object builder "gears"))
                 (menu (gtk:builder-object builder "menu"))
                 (window (gtk:builder-object builder "liberwindow")))
            (setf (gtk:window-application window) application)
            (setf (gtk:menu-button-menu-model gears) menu)

            (set-application-entries builder application)

            (g:signal-connect (liber-asdf-entry application)
                              "activate"
                              #'asdf-entry-activate)
            (g:signal-connect (liber-main-package-entry application)
                              "activate"
                              #'main-package-entry-activate)
            (g:signal-connect (liber-other-packages-entry application)
                              "activate"
                              #'other-packages-entry-activate)

            ;; Present the application window
            (gtk:window-present window))))

    (load-from-key-file app)

  ;; Run application
  (g:application-run app argv)
  ;; Save .ini file
  (save-to-key-file app)
  ))
