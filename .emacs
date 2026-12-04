;;; -*- lexical-binding: t -*-
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(custom-enabled-themes '(tango))
 '(package-selected-packages '(apheleia exec-path-from-shell orderless vertico)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:family "JetBrains Mono NL" :foundry "JB  " :slant normal :weight regular :height 158 :width normal))))
 '(tab-bar-mode t))

(setq-default imenu-auto-rescan t)
(setq make-backup-files nil)      ;; Detener creación de archivos ~
(setq auto-save-default nil)       ;; Detener creación de archivos #...#
(setq create-lockfiles nil)        ;; Detener creación de archivos de bloqueo

(add-hook 'dired-mode-hook 'dired-hide-details-mode)
(setq-default indent-tabs-mode nil)	
(setq-default tab-width 4)
;;plegado - fold	
(add-hook 'prog-mode-hook #'outline-minor-mode)

;; Barra activa en negro con texto blanco
(set-face-attribute 'mode-line nil
    :background "black"
    :foreground "white"
    :box nil)

(setq-default truncate-lines t)
;; iostrar números de línea
(tool-bar-mode -1)
;; Quitar menoú
(menu-bar-mode -1)
;; Quitar scroll
(scroll-bar-mode -1)
(setq inhibit-startup-screen t)
				
;; Habilitar repositorios
(require 'package)
(setq package-archives
			'(("gnu" . "https://elpa.gnu.org/packages/")
				("melpa" . "https://melpa.org/packages/")))

(use-package exec-path-from-shell
	:ensure t
	:config
	(exec-path-from-shell-initialize)
	(exec-path-from-shell-copy-envs '("PATH" "NODE_PATH")))

(use-package vertico
  :ensure t
  :init
  (vertico-mode))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(defun my-next-match ()
	(interactive)
			(search-forward x-search nil t))
(defun my-prev-match ()
	(interactive)
	(search-backward x-search nil t))

  (defvar my-jump-keys '(?a ?s ?d ?f ?j ?k ?l ?g ?h ?i ?r ?t ?v ?w ?z ?u ?m ?n ?o ?p ?q)
  "Teclas usadas para refinar grupos de coincidencias.")

(defvar my-jump--overlays nil
  "Lista de overlays activos para limpiar.")

(defun my-jump--clear-overlays ()
  "Elimina todos los overlays creados durante el salto."
  (mapc #'delete-overlay my-jump--overlays)
  (setq my-jump--overlays nil))

(defun my-jump--visible-matches (char)
  "Devuelve posiciones (buffer positions) de CHAR visibles en la ventana."
  (let* ((start-pos (window-start))
         (end-pos (window-end nil t))
         (matches '()))
    (save-excursion
      (goto-char start-pos)
      (while (and (< (point) end-pos)
                  (search-forward (char-to-string char) end-pos t))
        (let ((pos (match-beginning 0)))
          ;; Evita posiciones ocultas (ej. folds/overlays invisibles)
          (unless (invisible-p pos)
            (push pos matches)))))
    (nreverse matches)))

(defun my-jump--build-groups (matches)
  "Agrupa MATCHES en un alist (KEY . POSITIONS) usando `my-jump-keys'."
  (let ((groups '())
        (keys my-jump-keys)
        (idx 0))
    (dolist (pos matches)
      (let* ((key (nth (mod idx (length keys)) keys))
             (cell (assq key groups)))
        (if cell
            (setcdr cell (append (cdr cell) (list pos)))
          (push (cons key (list pos)) groups))
        (setq idx (1+ idx))))
    (nreverse groups)))

(defun my-jump--draw-groups (groups)
  "Dibuja etiquetas con overlays para cada grupo."
  (my-jump--clear-overlays)
  (dolist (group groups)
    (let ((key (car group))
          (positions (cdr group)))
      (dolist (pos positions)
        (let ((ov (make-overlay pos (1+ pos))))
          (overlay-put ov 'display (propertize (char-to-string key)
                                              'face '(:inverse-video t :weight bold)))
          (overlay-put ov 'priority 1000)
          (push ov my-jump--overlays))))))

(defun my-jump--recursive (matches)
  "Refina MATCHES recursivamente hasta saltar a una única posición."
  (cond
   ((null matches)
    (my-jump--clear-overlays))
   ((= (length matches) 1)
    (let ((target-pos (car matches)))
      (my-jump--clear-overlays)
      (goto-char target-pos)))
   (t
    (let* ((groups (my-jump--build-groups matches))
           (_ (my-jump--draw-groups groups))
           (ch (condition-case nil
                   (read-char (format "Saltar [%s] (ESC cancela): "
                                      (mapconcat (lambda (g) (char-to-string (car g)))
                                                 groups "")))
                 (quit nil))))
      (my-jump--clear-overlays)
      (when (and ch (/= ch ?\e))
        (let ((next-group (cdr (assq ch groups))))
          (when next-group
            (my-jump--recursive next-group))))))))

;;;###autoload
(defun visible-char-jump (char)
  "Salta a una ocurrencia visible de CHAR en la ventana actual."
  (interactive "cCaracter a buscar: ")
  (let ((matches (my-jump--visible-matches char)))
    (if (null matches)
        (message "No se encontraron coincidencias")
      (my-jump--recursive matches))))
(defvar accion-buscar nil)

(defun my-jump--visible-matches-str (query)
  "Devuelve posiciones visibles de QUERY en la ventana actual."
  (let* ((start-pos (window-start))
         (end-pos (window-end nil t))
         (matches '()))
    (when (and query (not (string-empty-p query)))
      (save-excursion
        (goto-char start-pos)
        (while (and (< (point) end-pos)
                    (search-forward query end-pos t))
          (let ((pos (match-beginning 0)))
            (unless (invisible-p pos)
              (push pos matches))))))
    (nreverse matches)))

;;;###autoload
(defun pro-blink ()
  "Lee un texto en el minibuffer y salta recursivamente a las coincidencias visibles."
  (interactive)
  (setq accion-buscar nil)
  (let ((name
         (minibuffer-with-setup-hook
             (lambda ()
               (let ((map (make-sparse-keymap)))
                 (set-keymap-parent map (current-local-map))
                 (define-key map (kbd "SPC")
                             (lambda ()
                               (interactive)
                               (setq accion-buscar 'buscar-on)
                               (exit-minibuffer)))
                 (define-key map (kbd "TAB")
                             (lambda ()
                               (interactive)
                               (if (eq my-toggle-var 4)
                                   (forward-char)
                                 (setq my-toggle-var 4))))
                 (use-local-map map)))
           (read-string "saltar : "))))
    (pcase accion-buscar
      ('buscar-on
       (let ((matches (my-jump--visible-matches-str name)))
         (if (null matches)
             (message "No se encontraron coincidencias para: %s" name)
           (my-jump--recursive matches))))))
   (setq my-toggle-var 1)
           )
(defvar x-search "def")       
(defun pro-searh () 
		(interactive)
		(setq my-toggle-var 0)
		(define-key minibuffer-local-map (kbd "TAB")  
				(lambda ()
			(interactive)
      (if (= my-toggle-var 4)
	     (forward-char)
			(setq my-toggle-var 4)
       )
     )) 
		(define-key minibuffer-local-map (kbd "RET")
	(lambda ()
			(interactive)
			(setq buscar-contex 1)
			(setq my-toggle-var 1) 
			(setq accion-buscar 'buscar-on)
			(exit-minibuffer)
	) 
		)
		(let* ((name (read-string "buscar : ")))
	(pcase accion-buscar 
			('buscar-on 
				(setq x-search name) 
				(message "buscando : %s" x-search) 
			)
	)
	)
)   
(defvar mi/atajos-registrados nil
  "Lista de atajos personalizados: ((TECLA . DESCRIPCION) ...).")

(defun mi/registrar-atajo (key description)
  "Registra KEY con DESCRIPTION."
  (setf (alist-get key mi/atajos-registrados nil nil #'equal)
        description))

(defun mi/buscar-atajo ()
  "Abre un selector informativo con la tecla y descripción de los atajos registrados."
  (interactive)
  (unless mi/atajos-registrados
    (user-error "No hay atajos registrados todavía"))
  (let* ((candidatos
          (mapcar (lambda (item)
                    (let ((key (car item))
                          (desc (cdr item)))
                      (cons (format "%-14s  %s"
                                    key
                                    (or desc ""))
                            item)))
                  mi/atajos-registrados))
         (seleccion (completing-read "Buscar atajo: " candidatos nil t))
         (atajo (cdr (assoc seleccion candidatos))))
    (when atajo
      (message "Tecla: %s | Descripción: %s"
               (car atajo)
               (or (cdr atajo) "")))))
    
(defvar mode-select 0)
(defvar num-mode 0)
(defvar my-toggle-var 0)
(defvar buscar-contex 0) 
;; Habilitar recentf
(require 'recentf)
(recentf-mode 1 )

;; Opcional: aumentar el número de archivos recordados
(setq recentf-max-saved-items  10 )

;; Guardar la lista cada vez que cierras un archivo o sales de Emacs
(add-hook 'kill-emacs-hook #'recentf-save-list)
(setq lsp-enable-symbol-highlighting nil)
;; dired mode
(defun mi/abreviar-ruta (archivo)
  "Abrevia cada directorio de ARCHIVO a su primera letra."
  (let* ((directorio (file-name-directory archivo))
         (nombre (file-name-nondirectory archivo))
         (partes (split-string directorio "/" t)))
    (concat "/"
            (mapconcat (lambda (parte)
                         (substring parte 0 1))
                       partes
                       "/")
            (if partes "/" "")
            nombre)))
(defun mi/abrir-archivo-reciente ()
  "Busca en recentf-list mostrando rutas abreviadas."
  (interactive)
	(setq my-toggle-var 0)
  (recentf-mode 1)
  (unless recentf-list
    (user-error "No hay archivos recientes registrados"))
  (let* ((opciones
          (mapcar (lambda (archivo)
                    (cons (mi/abreviar-ruta archivo) archivo))
                  recentf-list))
         (seleccion
          (completing-read "Archivo reciente: "
                           opciones nil t)))
    (find-file (cdr (assoc seleccion opciones)))))   
(defun my/dired-copy-full-path ()
  "Copia la ruta completa del archivo o directorio sobre el cursor en Dired al portapapeles."
  (interactive)
  (let ((filename (dired-get-filename nil t)))
    (if filename
        (progn
          (kill-new filename)
          (message "Ruta copiada al portapapeles: %s" filename))
      (message "No hay ningún archivo o directorio en esta línea."))))

;; Mapea la tecla "1" únicamente cuando estés dentro de Dired
(defun my/open-in-external-file-manager ()
  "Abre el directorio actual de Dired en el explorador de archivos del sistema."
  (interactive)
  (let ((path (dired-current-directory)))
    (cond
     ((eq system-type 'windows-nt)
      ;; Windows File Explorer (convierte las barras / a \)
      (call-process "explorer.exe" nil 0 nil (replace-regexp-in-string "/" "\\" path t t)))
     ((eq system-type 'darwin)
      ;; macOS Finder
      (call-process "open" nil 0 nil path))
     ((eq system-type 'gnu/linux)
      ;; Linux (utiliza xdg-open para abrir el gestor por defecto)
      (call-process "xdg-open" nil 0 nil path)))))
  
(defun mi-dired-crear-nodo (nombre)
  (interactive "sNew file (carpeta /): ")
  (let ((ruta-completa (expand-file-name nombre dired-directory)))
    (if (string-suffix-p "/" nombre)
        ;; Si termina en /, creamos un directorio
        (progn
          (make-directory ruta-completa t)
          (message "Carpeta creada: %s" nombre))
      ;; Si no, creamos un archivo vacío
      (progn
        (write-region "" nil ruta-completa nil nil nil 'excl)
        (message "Archivo creado: %s" nombre)(setq var-toggle 1)))
    ;; Refrescar el buffer de Dired para ver los cambios inmediatamente
    (revert-buffer)))
(defun new-file-dired ()
    (interactive)
    (setq var-toggle 0)
    (call-interactively 'mi-dired-crear-nodo)
)
(defun renombrar-dired ()
    (interactive)
    (setq var-toggle 0)
    (call-interactively 'dired-do-rename)
)

(defun buscar-dired ()
  (interactive)
     (pro-searh)
)
(defun prev-buscar-dired()
    (interactive)
        (search-backward x-search))

(defun next-buscar-dired()
    (interactive)
        (search-forward x-search))

(defun my-dired-do-delete ()
    (interactive)
    (setq var-toggle 0)
    (call-interactively 'dired-do-delete))
(with-eval-after-load 'dired
    (define-key dired-mode-map (kbd "j") #'buscar-dired)
    (define-key dired-mode-map (kbd "SPC") #'prev-buscar-dired)
    (define-key dired-mode-map [backspace] #'next-buscar-dired)
    (define-key dired-mode-map (kbd "x") #'my/open-in-external-file-manager)
    (define-key dired-mode-map (kbd "h") #'save-task-play)
    (define-key dired-mode-map (kbd "o") #'dired-next-line)     ; Baja una línea
    (define-key dired-mode-map (kbd "p") #'dired-previous-line) ; Sube una línea
    (define-key dired-mode-map (kbd "u") #'dired-up-directory)
    (define-key dired-mode-map (kbd "e") #'new-file-dired)
    (define-key dired-mode-map (kbd "r") #'renombrar-dired)
    (define-key dired-mode-map (kbd "k") #'my/dired-git-add-file)
    (define-key dired-mode-map (kbd "c") #'my/dired-copy-full-path)
    (define-key dired-mode-map (kbd "z") #'my-dired-do-delete)
) 
      
(defun mi-menu-g()
  "Espera una sola letra y ejecuta una acción al instante."
  (interactive)
  (let ((tecla (read-char "key :")))
    (pcase tecla
      (?g (save-buffer))
      (?\s (call-interactively 'execute-extended-command))
      (?c (kill-current-buffer))
      (_  (message "Tecla no asignada: %c" tecla)))))       
(defun mi-menu-b()
  "Espera una sola letra y ejecuta una acción al instante."
  (interactive)
  (let ((tecla (read-char "key :")))
    (pcase tecla
      (?d (kill-line))
	    (?t (call-interactively 'mi/buscar-atajo))
      (?s (kill-region (point) (save-excursion (back-to-indentation) (point))))
      (_  (message "Tecla no asignada: %c" tecla))))
   (setq my-toggle-var 1)
      ) 
(defun messages-mode (name)
	(setq-default mode-line-format
    (list
     (format " M %s | " name)   ;; Aquí sí se inserta el valor

     " "
     mode-line-position
     " "
     mode-line-modes)))

(defun my-toggle ()
	(interactive)
	(cond
	  ((and (= my-toggle-var 1)(= buscar-contex 1)) 
	     (message "modo buscar desactivado")
	     (setq mode-select 0)
		(setq buscar-contex 0))
	   (t
	(deactivate-mark)
	(setq my-toggle-var 1)))
   (messages-mode my-toggle-var))
  
(defun my-a-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
   	((or(= my-toggle-var 1)(= my-toggle-var 2)(= my-toggle-var 5))
	   (setq my-toggle-var 0)
	   (messages-mode my-toggle-var)
	   )
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (setq num-mode 0))
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "a"))
	 ((= my-toggle-var 4)
		(insert ":")
		(setq my-toggle-var 0))
	 (t
		(messages-mode my-toggle-var))))
	       
(defun my-b-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "9")
	)
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "b")
	)
   ((= my-toggle-var 4)
    (insert "!")
		(setq my-toggle-var 0))
    
	 ((= my-toggle-var 1)	 
      (setq my-toggle-var 0)
	    (mi-menu-b))
    (t
    (messages-mode my-toggle-var))))

(defun my-c-function ()
  "Inserta texto según `my-toggle-var' o muestra su valor en el minibuffer."
  (interactive)
  (cond
   ((= my-toggle-var 0)
    (insert "c"))
   ((= my-toggle-var 4)
    (insert "\"\"")
		(backward-char)
		(setq my-toggle-var 0))
   (t
    (message "Valor de my-toggle-var: %s" my-toggle-var))))

(defun my-d-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 2)
    (deactivate-mark)
		(setq my-toggle-var 1)
    (end-of-line))
	((= my-toggle-var 0)
	    (insert "d")
	)
   ((= my-toggle-var 4)
    (insert "=")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-e-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 1)
		(setq my-toggle-var 0)
    (pro-blink))
	((= my-toggle-var 0)
	    (insert "e")
	)
   ((= my-toggle-var 4)
    (insert "$")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-f-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "f")
	)
   ((= my-toggle-var 4)
    (insert "/")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-g-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "0"))
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "g"))
   ((= my-toggle-var 1)
		(setq my-toggle-var 0)
    (mi-menu-g))
   ((= my-toggle-var 4)
    (insert "{}")
		(backward-char)
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-h-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "h")
	)
   ((= my-toggle-var 4)
    (insert "?")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-i-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 1)
		(setq my-toggle-var 2)
    (messages-mode my-toggle-var))
	((= my-toggle-var 0)
	    (insert "i")
	)
   ((= my-toggle-var 4)
    (insert "+")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-j-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "j")
	)
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "3")
	)
   ((= my-toggle-var 4)
    (insert "``")
		(backward-char)
		(setq my-toggle-var 0))
	 ((or(= my-toggle-var 1 )(= my-toggle-var 2))
	     (setq my-toggle-var 0)
	     (pro-searh)
         (messages-mode my-toggle-var))
    (t
    (messages-mode my-toggle-var))))

(defun my-k-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "k")
	)
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "2")
    )
   ((= my-toggle-var 4)
    (insert "_")
		(setq my-toggle-var 0))
	((= my-toggle-var 2)
  (mi/abrir-archivo-reciente))
    (t
    (messages-mode my-toggle-var))))

(defun my-l-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "l")
	)
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "1")
    )
   ((= my-toggle-var 4)
    (insert "''")
		(backward-char)
		(setq my-toggle-var 0))
	((= my-toggle-var 1)
	   (call-interactively 'dired-jump)
	   (setq my-toggle-var 1)
	)
    (t
    (messages-mode my-toggle-var))))

(defun my-m-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "8")
	)
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "m")
	)
   ((= my-toggle-var 4)
    (insert "|")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-n-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "7")
	)
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "n")
	)
   ((= my-toggle-var 4)
    (insert "\\")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-o-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "5")
	)
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "o")
	)
	 ((= my-toggle-var 1)
	   (next-line))
   ((= my-toggle-var 4)
    (insert "o")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-p-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "4"))
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "p"))
	 ((= my-toggle-var 1)
	     (previous-line)
	 )
   ((= my-toggle-var 4)
    (insert "[]")
		(backward-char)
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-dos-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
    (message "numero on")
		(setq num-mode 1))
	 ((= my-toggle-var 1)
	     (previous-line)
	 )
   ((= my-toggle-var 4)
    (insert ">")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-q-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "q")
	)
   ((= my-toggle-var 4)
    (insert "#")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-r-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "r")
	)
   ((= my-toggle-var 4)
    (insert "()")
		(backward-char)
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-s-function ()
	(interactive)
	(cond
	((= my-toggle-var 2)
    (deactivate-mark)
		(setq my-toggle-var 1)
    (back-to-indentation))
	((= my-toggle-var 0)
	    (insert "s")
	)
   ((= my-toggle-var 4)
    (insert ".")
		(setq my-toggle-var 0))
	 ((= my-toggle-var 1)
		(save-buffer)
		(message "Buffer guardado"))
    (t
    (messages-mode my-toggle-var))))

(defun my-t-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "t")
	)
   ((= my-toggle-var 4)
    (insert "*")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-u-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	  ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "6")
	)
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "u")
	)
   ((= my-toggle-var 4)
    (insert ";")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-v-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "v")
	)
   ((= my-toggle-var 4)
    (insert "-")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-w-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "w")
	)
   ((= my-toggle-var 4)
    (insert ",")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-x-function ()
	(interactive)
	(cond
	 ((= my-toggle-var 1)
		(kill-whole-line)
		(message "Línea borrada")) 
	((= my-toggle-var 0)
	    (insert "x")
	)
   ((= my-toggle-var 4)
    (insert "&")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-y-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "y")
	)
   ((= my-toggle-var 4)
    (insert "%")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-z-function ()
	(interactive)
	(cond
	 ;(copiar-ruta))
	((= my-toggle-var 0)
	    (insert "z")
	)
   ((= my-toggle-var 4)
    (insert "<")
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-tab-function ()  		;
	(interactive)
	(cond
	 ((= my-toggle-var 4)
	    (forward-char)
      (setq my-toggle-var 0))
	 ((= my-toggle-var 0)	 
		(setq my-toggle-var 4))
	 ;; Caso por defecto
	 (t
		(messages-mode my-toggle-var))))
  
(defun my-space-function ()  
	(interactive)  
	(cond
	((and (= my-toggle-var 1)(= buscar-contex 0))  
				(progn (undo)))
	((= my-toggle-var 4)
		(let ((indent (current-indentation)))
			(end-of-line)
			(newline)
			(indent-to indent))
		(setq my-toggle-var 0)(messages-mode my-toggle-var))
	((and (= my-toggle-var 1)(= buscar-contex 1))  
	 (my-prev-match)) 
	((= my-toggle-var 2)
		(scroll-down-command (/ (window-height) 2)))
	((= my-toggle-var 0)
			(insert " ")
	)
	(t	
		(messages-mode my-toggle-var))))
    

(defun my-backspace-function ()
		(interactive)
	(cond
	 ;; Modo visual: nueva línea con indentación
	 ((and (= my-toggle-var 1)(= buscar-contex 1))
		(my-next-match)) 
	 ((and (= my-toggle-var 1)(= buscar-contex 0)) 
			(progn
			(if (fboundp 'undo-redo)
			(undo-redo))))
	 ((and (= my-toggle-var 2)(= mode-select 0))
		 (scroll-up-command (/ (window-height) 2)))
	 ((and (= my-toggle-var 2)(= mode-select 1))
	 		(when (use-region-p)
			(delete-region (region-beginning) (region-end))
			(deactivate-mark))
		(setq my-toggle-var 1)
		(setq mode-select 0)
		(messages-mode my-toggle-var))

	 ((= my-toggle-var 4)
		(setq my-toggle-var 5)
		(messages-mode my-toggle-var)
		(message "Modo mensajes activado")) 

	 ;; Por defecto: backspace normal
	 (t
		(backward-delete-char-untabify 1)
		(message "Backspace normal"))))
				 ;; Reemplaza el comportamiento de Backspace (DEL) en todos los buffers
(defun mi-mayuscula-anterior-al-enter ()
  (interactive)
  (unless (bolp)
    (save-excursion
      (backward-char 1)
      (upcase-region (point) (1+ (point))))))

(defun my-enter-funcion ()
	(interactive)
	(cond
	 ((= my-toggle-var 0)
    (mi-mayuscula-anterior-al-enter)
    )
	 ((= my-toggle-var 4)
		(let ((indent (current-indentation)))
			(newline)
			(newline)
			(indent-to (+ indent))
			(forward-line -1)
			(setq my-toggle-var 0)
			(indent-to (+ indent 2))
			(message "Saltos agregados, cursor arriba y movido 4 espacios")))
	(t
			(company-manual-begin))))
(global-set-key (kbd "a") #'my-a-function)
(global-set-key (kbd "b") #'my-b-function)
(global-set-key (kbd "c") #'my-c-function)
(global-set-key (kbd "d") #'my-d-function)
(global-set-key (kbd "e") #'my-e-function)
(global-set-key (kbd "f") #'my-f-function)
(global-set-key (kbd "g") #'my-g-function)
(global-set-key (kbd "h") #'my-h-function)
(global-set-key (kbd "i") #'my-i-function)
(global-set-key (kbd "j") #'my-j-function)
(global-set-key (kbd "k") #'my-k-function)
(global-set-key (kbd "l") #'my-l-function)
(global-set-key (kbd "m") #'my-m-function)
(global-set-key (kbd "n") #'my-n-function)
(global-set-key (kbd "o") #'my-o-function)
(global-set-key (kbd "p") #'my-p-function)
(global-set-key (kbd "q") #'my-q-function)
(global-set-key (kbd "r") #'my-r-function)
(global-set-key (kbd "s") #'my-s-function)
(global-set-key (kbd "t") #'my-t-function)
(global-set-key (kbd "u") #'my-u-function)
(global-set-key (kbd "v") #'my-v-function)
(global-set-key (kbd "w") #'my-w-function)
(global-set-key (kbd "x") #'my-x-function)
(global-set-key (kbd "y") #'my-y-function)
(global-set-key (kbd "SPC") #'my-space-function)
(global-set-key [backspace] #'my-backspace-function)
(global-set-key (kbd "z") #'my-z-function)
(global-set-key (kbd "2") #'my-dos-function)
(global-set-key (kbd ";") #'my-toggle)
(global-set-key (kbd "TAB") #'my-tab-function)
(global-set-key (kbd "RET") #'my-enter-funcion)
  
(mi/registrar-atajo "j" "buscar file (dired-mode)")
(mi/registrar-atajo "SPC" "prev file (dired-mode)")
(mi/registrar-atajo "x" "xdg-open file (dired-mode)")
(mi/registrar-atajo "h" "save file (dired-mode)")
(mi/registrar-atajo "o" "next file (dired-mode)")
(mi/registrar-atajo "p" "previous file (dired-mode)")
(mi/registrar-atajo "u" "up level file (dired-mode)")
(mi/registrar-atajo "e" "new file (dired-mode)")
(mi/registrar-atajo "r" "rename file (dired-mode)")
(mi/registrar-atajo "k" "git (dired-mode)")
(mi/registrar-atajo "bs" "delete line left")
(mi/registrar-atajo "bd" "delete line right")
(mi/registrar-atajo "c" "copy path file (dired-mode)")
(mi/registrar-atajo "z" "eliminar file (dired-mode)")
  
(add-hook 'html-mode-hook #'apheleia-mode)
(add-hook 'mhtml-mode-hook #'apheleia-mode)
(setq css-indent-offset 2) 
;; Si usas web-mode:
;; instalar proveedor de formater en html en la raiz del proyecto : 
;;npm install --save-dev prettier
(add-hook 'web-mode-hook #'apheleia-mode)
(add-hook 'css-mode-hook #'apheleia-mode)

