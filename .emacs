;;; -*- lexical-binding: t -*-
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(custom-enabled-themes '(tango))
 '(package-selected-packages
   '(apheleia eat exec-path-from-shell magit orderless vertico))
 '(tool-bar-mode nil))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:family "DejaVu Sans Mono" :foundry "PfEd" :slant normal :weight regular :height 158 :width normal))))
 '(tab-bar-mode t))

(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))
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

(defvar palabra-view "")
(defvar line-jump-labels
'("a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k" "l" "m"
"n" "o" "p" "q" "r" "s" "t" "u" "v" "w" "x" "y")
  "Teclas disponibles para etiquetar los saltos en la pantalla.")

(defun line-jump--build-groups (items)
  "Divide ITEMS en grupos etiquetados. Si excede, el resto va a la 'z'."
  (let ((groups (make-hash-table :test 'equal))
        (overflow nil)
        (labels-count (length line-jump-labels)))

    (dotimes (i (length items))
      (if (< i labels-count)
          (puthash (nth i line-jump-labels)
                   (list (nth i items))
                   groups)
        (push (nth i items) overflow)))

    (when overflow
      (puthash "z" (nreverse overflow) groups))

    groups))
(defun line-jump--draw-labels (groups)
  "Dibuja etiquetas temporales 'inline' (encima del texto) sin desplazarlo."
  (let ((overlays nil))
    (maphash
     (lambda (key items)
       ;; El desborde "z" se dibuja en todas las posiciones sobrantes
       (dolist (pos items)
         (let ((ov (make-overlay pos (min (1+ pos) (point-max)))))
           (overlay-put
            ov
            'display
            (propertize
             key
             'face 'sugerencia-face))
           (push ov overlays))))
     groups)
    overlays))
(defun line-jump--select-word (items)
  "Filtra recursivamente las posiciones en base a las teclas presionadas."
  (cond
   ((null items)
    nil)
   ((= (length items) 1)
    (goto-char (car items)))
   (t
    (let* ((groups (line-jump--build-groups items))
           (overlays (line-jump--draw-labels groups))
           (choices (mapcar #'string-to-char
                            (hash-table-keys groups)))
           (key (char-to-string
                 (read-char-choice
                  "Selecciona letra (z para más opciones): "
                  choices))))
      ;; Limpiar overlays de la ronda actual antes de la siguiente acción
      (mapc #'delete-overlay overlays)
      (let ((next-items (gethash key groups)))
        (when next-items
          (if (string= key "z")
              ;; Si se presionó 'z', pasamos recursivamente la lista sobrante
              (line-jump--select-word next-items)
            ;; Si se presionó cualquier otra letra, vamos directo o desempatamos
            (line-jump--select-word next-items))))))))

(defun line-jump--get-current-line-matches (search-word)
  (setq var-toggle 1)
  (let ((starts nil)
        (line-start (line-beginning-position))
        (line-end (line-end-position)))
    (save-excursion
      (goto-char line-start)
      ;; Busca la palabra dentro de los límites de la línea actual
      (while (and (< (point) line-end)
                  (re-search-forward (regexp-quote search-word) line-end t))
        (push (match-beginning 0) starts)))
    (nreverse starts)))

(defun line-word-search-jump ()         
  (interactive)
      (define-key minibuffer-local-map (kbd "SPC")
     (lambda ()
      (interactive)
      (exit-minibuffer)))

  (let* ((target (read-string "Buscar : "))
         (matches (unless (string-empty-p target)
                    (line-jump--get-current-line-matches target))))
    (if matches
        (line-jump--select-word matches)
      (message "No se encontraron coincidencias en esta línea para '%s'." target))))
    

(defun seleccionar-simbolo-actual ()
	"Selecciona el simbolo completo donde esta el cursor."
	(interactive)
	(let ((inicio (bounds-of-thing-at-point 'symbol)))
		(when inicio
			(goto-char (car inicio))
			(set-mark (cdr inicio))
			(activate-mark))))
      
;; terminal mode
(require 'subr-x)

(defvar-local busqueda-term-buffer nil)
(defvar code-buffer nil)
(defvar task-buffer nil)
(defun mi/term-scroll-al-final (term-buffer)
  "Mueve el punto al final de TERM-BUFFER y actualiza sus ventanas visibles."
  (when (buffer-live-p term-buffer)
    (with-current-buffer term-buffer
      (goto-char (point-max))
      (dolist (win (get-buffer-window-list term-buffer nil t))
        (set-window-point win (point-max))))))

(defun FinalizarInput ()
  (interactive)
  (let* ((linea (string-trim
                 (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position))))
         (term-buffer busqueda-term-buffer))
    (if (string-empty-p linea)
        (message "La línea actual está vacía.")
      (if (buffer-live-p term-buffer)
          (let ((proc (get-buffer-process term-buffer)))
            (if proc
                (progn
                  (mi/term-scroll-al-final term-buffer)
                  (term-send-string proc (concat linea "\n"))
                  (run-at-time "0.05 sec" nil #'mi/term-scroll-al-final term-buffer))
              (message "El buffer de terminal no tiene un proceso activo.")))
        (message "El buffer de terminal no está activo.")))))

(define-derived-mode busqueda-term-mode text-mode "BusquedaTerm"
  "Modo para ingresar comandos a una terminal.")

(defun CerrarBuscarMode ()
  "Cierra la ventana y el buffer de entrada de comandos."
  (interactive)
  (kill-buffer-and-window)
  (tab-bar-close-tab))

(define-key busqueda-term-mode-map (kbd "<delete>") #'FinalizarInput)
(define-key busqueda-term-mode-map (kbd "<escape>") #'CerrarBuscarMode)

(defun BuscarMode ()
  (interactive)
  (let ((term-buffer (current-buffer)))
    (when (buffer-live-p term-buffer)
      (split-window-vertically -4)
      (other-window 1)

      (let ((buf (generate-new-buffer "*BusquedaTerm*")))
        (switch-to-buffer buf)
        (erase-buffer)
        (busqueda-term-mode)
        (setq busqueda-term-buffer term-buffer))

      (message "Escribe tu comando y presiona Suprimir para enviar."))))

(defun mi/nueva-term ()
  "Abre una nueva instancia de term con /bin/bash y devuelve el buffer."
  (interactive)
  (let* ((nombre (generate-new-buffer-name "term-bash"))
         (buf (ansi-term "/bin/bash" nombre)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq-local term-scroll-to-bottom-on-output 'all)
        (setq-local scroll-conservatively 101)))
    buf))
(defun data-task-json (key)
  (interactive)
  (let ((root (magit-toplevel)))
    (unless root
      (user-error "No estás dentro de un repositorio Git"))
    (let* ((file (expand-file-name "play.json" root))
           (data (with-temp-buffer
                   (insert-file-contents file)
                   (goto-char (point-min))
                   (json-parse-buffer)))
           (valor (gethash key data)))
      (message "valor: %S" valor)
      valor)))
   
(defun mi-nueva-term-task()
  (interactive)
  (let* ((nombre (generate-new-buffer-name "term-task"))
         (buf (ansi-term "/bin/bash" nombre)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq-local term-scroll-to-bottom-on-output 'all)
        (setq-local scroll-conservatively 101)))
    buf)
          (let ((proc (get-buffer-process (current-buffer))))
            (if proc
                (progn
          (mi/term-scroll-al-final (current-buffer))
          (setq task-buffer (current-buffer))
          (term-send-string proc (concat (data-task-json "cmd") "\n"))
          (run-at-time "0.05 sec" nil #'mi/term-scroll-al-final (current-buffer))
          )))
    )
(defun switch-task-term ()
  (interactive)
       (switch-to-buffer task-buffer)
          (let ((proc (get-buffer-process (current-buffer))))
            (if proc
                (progn
          (mi/term-scroll-al-final (current-buffer))
          (setq task-buffer (current-buffer))
          (message "switch term-task")
          )))
 )
(defun switch-and-cmd ()
  (interactive)
       (switch-to-buffer task-buffer)
          (let ((proc (get-buffer-process (current-buffer))))
            (if proc
                (progn
          (mi/term-scroll-al-final (current-buffer))
          (setq task-buffer (current-buffer))
          (term-send-string proc (concat (data-task-json "cmd") "\n"))
          (run-at-time "0.05 sec" nil #'mi/term-scroll-al-final (current-buffer))
          )))
 )
(defun send-cmd ()
  (interactive)
  (when-let ((proc (get-buffer-process (current-buffer))))
    (term-send-string proc (concat (data-task-json "cmd") "\n"))))
(defun send-play ()
  (interactive)
  (when-let ((proc (get-buffer-process (current-buffer))))
    (term-send-string proc (concat (data-task-json "play") "\n"))))
(defun new-term-task ()
  (interactive)
  (let ((term-buf (mi-nueva-term-task)))
    (when (buffer-live-p term-buf)
      (switch-to-buffer term-buf)
      )))

(defun new-term-mode ()
  (interactive)
  (tab-bar-new-tab)
  (let ((term-buf (mi/nueva-term)))
    (when (buffer-live-p term-buf)
      (switch-to-buffer term-buf)
      (BuscarMode))))
(defun switch-code-buffer ()      
 (interactive)
     (setq my-toggle-var 1)
     (when (buffer-live-p code-buffer)
       (switch-to-buffer code-buffer)
     )
     (message "%s" (buffer-name))
     (messages-mode my-toggle-var))

(add-hook 'term-mode-hook
          (lambda ()
          (define-key term-raw-map (kbd "a") #'term-line-mode)
          (define-key term-raw-map (kbd "j") #'send-cmd)
          (define-key term-raw-map (kbd "c") #'send-play)
          (define-key term-mode-map (kbd "a") #'term-char-mode)
            (define-key term-mode-map (kbd "k") #'switch-code-buffer)
            (define-key term-raw-map (kbd "k") #'switch-code-buffer)))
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
(defun mi/encerrar-seleccion (start-pos end-pos)
  "Encierra la región activa entre START-POS y END-POS."
  (interactive)
  (unless (use-region-p)
    (user-error "No hay ninguna región seleccionada"))

  (let ((inicio (region-beginning))
        (final (region-end)))
    (save-excursion
      ;; Insertar al final de la selección.
      (goto-char final)
      (insert start-pos)

      ;; Insertar al inicio de la selección.
      (goto-char inicio)
      (insert end-pos))))
(defun mi/seleccionar-entre (start-text end-text)
  "Selecciona el contenido entre START-TEXT y END-TEXT."
  (interactive "sDelimitador inicial: \nsDelimitador final: ")
  (let ((inicio (save-excursion
                  (search-backward start-text nil t)))
        (final (save-excursion
                 (search-forward end-text nil t))))
    (unless (and inicio final)
      (user-error "No se encontraron ambos delimitadores"))
    (goto-char (+ inicio (length start-text)))
    (set-mark (- final (length end-text)))
    (activate-mark)(setq my-toggle-var 2)(setq mode-select 1)))
(defun set-rango-sel ()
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
           (read-string "rango : "))))
    (pcase accion-buscar
      ('buscar-on
            (message name)
            (mi/rodear-region "</p>" "<p>")
            )))
   (setq my-toggle-var 1))

(defun pro-blink ()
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
   (setq my-toggle-var 1))                            
(defun mi/borrar-linea-sin-copiar ()    
  "Elimina la línea actual sin añadirla al kill ring."
  (interactive)
  (delete-region (line-beginning-position)
                 (min (point-max) (1+ (line-end-position)))))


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
			(exit-minibuffer)))
     (define-key minibuffer-local-map (kbd "SPC") nil)
		(let* ((name (read-string "buscar : ")))
	(pcase accion-buscar 
			('buscar-on 
				(setq x-search name) 
				(message "buscando : %s" x-search) 
			)
	)
	)
)   
(defun set-select-buscar ()
    (interactive)
    (when (use-region-p)    
    (setq x-search 
        (buffer-substring-no-properties
            (region-beginning)
            (region-end)
        )))
    (deactivate-mark)
    (setq buscar-contex 1)              
    (setq my-toggle-var 1) 
    (messages-mode my-toggle-var)
    (message "Buscando : %s" x-search)
)
(defun reactivar-buscar()
    (interactive)
    (setq buscar-contex 1)
    (setq my-toggle-var 1)
    (messages-mode my-toggle-var)
    (message "Buscando : %s" x-search)
)

;; line - select jump    
(defface sugerencia-face
  '((t (:foreground "#707070"
        :background "#bb9fd4"
        :weight bold)))
  "Cara para las etiquetas de line-jump.")

(defun smart-jump-with-folds ()
  (interactive)
  (let* ((labels (append (number-sequence ?a ?z)
                         (number-sequence ?A ?Z)))
         (label-map (make-hash-table))
         (overlays '())
         (idx 0)
         (start (window-start))
         (end (window-end)))

    ;; Detectar overlay de fold (hideshow)
    (defun my-fold-overlay-at (pos)
      (when (bound-and-true-p hs-minor-mode)
        (cl-find-if
         (lambda (ov)
            (overlay-get ov 'hs))
         (overlays-at pos))))

    ;; 1. Dibujar etiquetas
    (save-excursion
      (goto-char start)
      (while (and (< (point) end)
                  (< idx (length labels)))

        ;; Solo etiquetar líneas visibles
        (unless (invisible-p (point))
          (let* ((char (nth idx labels))
                 (pos (line-beginning-position))
                 (ov (make-overlay pos pos)))

            ;; guardar relación char ? posición
            (puthash char pos label-map)

            ;; mostrar overlay
            (overlay-put ov 'before-string
                         (propertize (format " %c " char)
                                     'face 'sugerencia-face))
            (push ov overlays)

            (setq idx (1+ idx))))

        ;; Saltar folds correctamente
        (let ((ov (my-fold-overlay-at (point))))
        

          (if ov
              (goto-char (overlay-end ov)) ;; salto directo al final del fold
            (forward-line 1)))))

    (redisplay)
                            (define-key minibuffer-local-map (kbd "RET")
                              (lambda ()
                               (interactive)
                                      (mi-mayuscula-anterior-al-enter)))

    (define-key minibuffer-local-map (kbd "SPC")
     (lambda ()
      (interactive)
      (exit-minibuffer)))

    ;; 2. input
    (let ((input (read-string "Ir a (e) o rango (ex): ")))

      ;; limpiar overlays
      (mapc #'delete-overlay overlays)

      ;; 3. lógica
      (cond
       ;; salto simple
       ((= (length input) 1)
       	(setq my-toggle-var 1)
        (let ((target (gethash (string-to-char input) label-map)))
          (when target
            (goto-char target))))

       ;; selección rango
       ((>= (length input) 2)
    (setq my-toggle-var 2)
	(setq mode-select 1)
        (let* ((start-pos (gethash (aref input 0) label-map))
               (end-pos   (gethash (aref input 1) label-map)))
          (when (and start-pos end-pos)
            (goto-char start-pos)       
            (set-mark (point))
            (goto-char end-pos)
            (forward-line 1))))))))
	    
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
(setq recentf-max-saved-items  20 )
(defvar my-saved-line nil  
  "Línea guardada del cursor en el buffer actual.")

(defun my-save-current-line ()
  "Guarda la línea actual del cursor en `my-saved-line`."
  (interactive)
  (setq my-saved-line (line-number-at-pos))
  (message "Línea %d guardada" my-saved-line))
  
(defun my-select-from-saved-line ()
  "Selecciona desde la línea guardada hasta la posición actual."
  (interactive)
  (if my-saved-line
      (let ((start (save-excursion
                     (goto-line my-saved-line)
                     (point)))
            (end (point)))
        (goto-char start)
        (set-mark-command nil)
        (goto-char end))
    (message "No hay línea guardada. Usa `my-save-current-line` primero.")))
		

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
  (let ((ruta-completa (expand-file-name nombre dired-directory)))
    (if (string-suffix-p "/" nombre)
        ;; Si termina en /, creamos un directorio
        (progn
          (make-directory ruta-completa t)
          (message "Carpeta creada: %s" nombre))
      ;; Si no, creamos un archivo vacío
      (progn
        (write-region "" nil ruta-completa nil nil nil 'excl)
        (message "Archivo creado: %s" nombre)(setq my-toggle-var 1)))
    ;; Refrescar el buffer de Dired para ver los cambios inmediatamente
    (revert-buffer)))
(defun new_file_dired () 
		(interactive)
		(setq my-toggle-var 0)
		(define-key minibuffer-local-map (kbd "TAB")  
				(lambda ()
			(interactive)
      (if (= my-toggle-var 4)
	     (forward-char)
			(setq my-toggle-var 4))
     )) 
		(define-key minibuffer-local-map (kbd "RET")
	(lambda ()
			(interactive)
			(setq buscar-contex 1)
			(setq my-toggle-var 1) 
			(setq accion-buscar 'buscar-on)
			(exit-minibuffer)) 
		)
		(let* ((name (read-string "New file (carpeta /): ")))
	(pcase accion-buscar 
			('buscar-on 
        (mi-dired-crear-nodo name)
			))))   
(defun new-file-dired ()
    (interactive)
    (setq my-toggle-var 0)
    (call-interactively 'new_file_dired)
)
(defun renombrar-dired ()
    (interactive)
    (setq my-toggle-var 0)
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
    (setq my-toggle-var 0)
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
(defvar mi/comandos-info nil
  "Lista de referencia de comandos: ((TITULO . DETALLE) ...).")

(defun mi/registrar-comando (title info)
  "Registra TITLE con su bloque INFO para consulta rápida."
  (setf (alist-get title mi/comandos-info nil nil #'equal)
        info))

(defun mi/buscar-comando ()
  "Busca un comando por título y muestra su información detallada."
  (interactive)
  (unless mi/comandos-info
    (user-error "No hay comandos registrados todavía"))
  (let* ((candidatos
          (mapcar (lambda (item)
                    (cons (car item) (cdr item)))
                  mi/comandos-info))
         (seleccion (completing-read "Comando: " candidatos nil t))
         (info (cdr (assoc seleccion candidatos))))
    (when info
      (with-output-to-temp-buffer "*Info Comando*"
        (princ (format "=== %s ===\n\n%s\n" seleccion info))))))
(defun mi/elegir-tab ()
  "Elige una pestaña abierta de tab-bar usando completing-read y salta a ella."
  (interactive)
  (let* ((tabs (funcall tab-bar-tabs-function))
         (indice 0)
         (opciones
          (mapcar (lambda (tab)
                    (setq indice (1+ indice))
                    (let* ((nombre (alist-get 'name tab))
                           (actual (eq (car tab) 'current-tab))
                           (etiqueta
                            (format "%d: %s%s"
                                    indice
                                    nombre
                                    (if actual "  [actual]" ""))))
                      (cons etiqueta indice)))
                  tabs))
         (seleccion
          (completing-read "Tab: "
                           (mapcar #'car opciones)
                           nil t)))
    (tab-bar-select-tab (cdr (assoc seleccion opciones))))
    (setq my-toggle-var 1))
(defun mi/elegir-buffer ()
  "Elige un buffer existente usando completing-read y salta a él."
  (interactive)
  (let* ((buffers (buffer-list))
         (opciones
          (mapcar (lambda (buf)
                    (let* ((nombre (buffer-name buf))
                           (archivo (buffer-file-name buf))
                           (etiqueta
                            (if archivo
                                (format "%s  [%s]"
                                        nombre
                                        (mi/abreviar-ruta archivo))
                              nombre)))
                      (cons etiqueta buf)))
                  buffers))
         (seleccion
          (completing-read "Buffer: "
                           (mapcar #'car opciones)
                           nil t)))
    (switch-to-buffer (cdr (assoc seleccion opciones)))))     
(defun mi-menu-char()
  (interactive)
  (let ((tecla (read-char "ch :")))
    (pcase tecla
      (?s (insert "@"))
      (?m (seleccionar-simbolo-actual)(call-interactively 'upcase-region)(deactivate-mark)(forward-symbol 1))
      (?u (insert "~"))
      (?e (insert "<>")(backward-char))
      (_  (message "Tecla no asignada: %c" tecla)))))       
(defun mi-menu-enter() 
  (interactive)
    (let ((tecla (read-char "key :")))
      (pcase tecla
       (?b (beginning-of-buffer))
       (?m (end-of-buffer))
       (_  (message "Tecla no asignada: %c" tecla))))
             (setq my-toggle-var 1))
(defun mi-menu-g()
  "Espera una sola letra y ejecuta una acción al instante."
  (interactive)
  (define-key minibuffer-local-map (kbd "SPC") nil)
  (let ((tecla (read-char "key :")))
    (pcase tecla
      (?u (new-term-mode))
      (?\s (call-interactively 'execute-extended-command))
      (_  (message "Tecla no asignada: %c" tecla)))))       
(defun selectall ()
  (setq my-toggle-var 2)
    (setq mode-select 1)
  (mark-whole-buffer))
(defun pegar-new-line ()
    (end-of-line)
  	  (newline)
	  (move-beginning-of-line 1)
	  (yank)
	  (setq my-toggle-var 1)
(messages-mode my-toggle-var))

(defun mi-menu-b()
  "Espera una sola letra y ejecuta una acción al instante."
  (interactive)
  (let ((tecla (read-char "key :")))
    (pcase tecla
      (?d (kill-line)(setq my-toggle-var 1))
      (?q (mi/seleccionar-entre "<body>" "</body>"))
      (?m (mi/elegir-buffer))
      (?w (pegar-new-line))
      (?f (selectall))
      (?v (mi/buscar-comando))
	    (?t (call-interactively 'mi/buscar-atajo))
      (?s (kill-region (point) (save-excursion (back-to-indentation) (point)))(setq my-toggle-var 1))
      (_  (message "Tecla no asignada: %c" tecla))))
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
   ((= my-toggle-var 1)
    (setq my-toggle-var 2)
    (setq mode-select 1)
   (my-select-from-saved-line))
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
    ((= my-toggle-var 1)
     (my-save-current-line))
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
    (line-word-search-jump)
         (setq my-toggle-var 1))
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
	((= my-toggle-var 1)
   		(setq my-toggle-var 0)
    (smart-jump-with-folds)
    (define-key minibuffer-local-map (kbd "RET")
      (lambda ()
      (interactive)
      (exit-minibuffer))))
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
    (insert "``")
		(backward-char)
		(setq my-toggle-var 0))
    (t
    (messages-mode my-toggle-var))))

(defun my-h-function ()
	(interactive)
	(cond
	((= my-toggle-var 2)
     (setq my-toggle-var 1)
     (switch-task-term)
     (messages-mode my-toggle-var))
	((= my-toggle-var 1)
     (setq code-buffer (current-buffer))
     (message "%s" (buffer-name))
     (if (and task-buffer (buffer-live-p task-buffer))
      (switch-and-cmd)
     (new-term-task)))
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
    (insert "{}")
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
	  ((and (= my-toggle-var 0)(= num-mode 0)) 
	    (insert "k")
	)
	 ((and (= my-toggle-var 0)(= num-mode 1)) 
	    (insert "2")
    )
   ((= my-toggle-var 1)
   	 (call-interactively 'xref-find-definitions))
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
   ((= my-toggle-var 2)
		(setq my-toggle-var 1)
     (tab-close)) 
   ((= my-toggle-var 1)
	   	(call-interactively 'other-window))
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
   ((= my-toggle-var 2)
		(setq my-toggle-var 1)
     (delete-window)) 
   ((= my-toggle-var 1)
    (seleccionar-simbolo-actual)
		(setq mode-select 1)
		 (setq my-toggle-var 2))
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
		(setq my-toggle-var 0)
    (mi-menu-char))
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
    ((= my-toggle-var 2)
     (setq my-toggle-var 1)
     (setq mode-select 0)
         (call-interactively 'kill-region))
     	((= my-toggle-var 1)
        (kill-whole-line))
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
    ((= my-toggle-var 1)
        (setq my-toggle-var 0)
        (pro-blink))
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
  
	 ((= my-toggle-var 1)
		(kill-new (string-trim-right (thing-at-point 'line t))))
	 ((= my-toggle-var 2)
		(when (use-region-p)
			(kill-ring-save (region-beginning) (region-end)) ; copia al portapapeles
			(deactivate-mark))                                ; desactiva selección
		(setq my-toggle-var 1)
		(setq mode-select 0)
		(messages-mode my-toggle-var))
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
    ((= my-toggle-var 1)
      (message "go match")
      (setq buscar-contex 2))
    	((= my-toggle-var 2)
        (set-select-buscar))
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
	 ((= my-toggle-var 2)     
     (reactivar-buscar))
	 ((= my-toggle-var 1)
		(yank)
		(message "Texto pegado"))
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
	 ((= my-toggle-var 2)               
         (call-interactively 'upcase-region)
       (setq my-toggle-var 1))
	 ((= my-toggle-var 1)
		(mi/borrar-linea-sin-copiar)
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
	((= my-toggle-var 1)
    (tab-next))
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
     ((and (= my-toggle-var 1)(= buscar-contex 2))
              (call-interactively 'my/xref-prev-match))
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
     ((and (= my-toggle-var 1)(= buscar-contex 2))
        (call-interactively 'my/xref-next-match))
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
	 ((= my-toggle-var 1)
      (setq my-toggle-var 0)
     (mi-menu-enter))
     ((= my-toggle-var 0)
      (mi-mayuscula-anterior-al-enter))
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
            
(add-hook 'c++-mode-hook
					(lambda ()
						(local-set-key (kbd ";") #'my-toggle)))
(add-hook 'java-mode-hook
          (lambda ()
            (local-set-key (kbd ";") #'my-toggle)))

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
(global-set-key (kbd "1") #'my-dos-function)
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
(mi/registrar-atajo "bq" "seleccion entre <body></body>")
(mi/registrar-atajo "bs" "delete line left")
(mi/registrar-atajo "bd" "delete line right")
(mi/registrar-atajo "bw" "pegar nueva linea")
(mi/registrar-atajo "c" "copy path file (dired-mode)")
(mi/registrar-atajo "in" "delete tab")
(mi/registrar-atajo "im" "delete window")
(mi/registrar-atajo "ou" "~")
(mi/registrar-atajo "z" "eliminar file (dired-mode)")
  
(add-hook 'html-mode-hook #'apheleia-mode)
(add-hook 'mhtml-mode-hook #'apheleia-mode)
(setq css-indent-offset 2) 
;; Si usas web-mode:
;; instalar proveedor de formater en html en la raiz del proyecto : 
;;npm install --save-dev prettier
(add-hook 'web-mode-hook #'apheleia-mode)
(add-hook 'css-mode-hook #'apheleia-mode)

(mi/registrar-comando
 "Crear entorno virtual en Python"
 "Windows: python -m venv .venv\nmacOS / Linux: python3 -m venv .venv")
(mi/registrar-comando
 "cmd : buscar-repo-github"
  "g+Space : buscar-repo-github")
(mi/registrar-comando
 "cmd : mi-crear-xnotas"
  "g+Space : mi-crear-xnotas")
(mi/registrar-comando
 "cmd : mi-publicar-y-limpiar-xnotas"
  "g+Space : mi-publicar-y-limpiar-xnotas")
(mi/registrar-comando
 "cmd : ver-xnotas-branch"
  "g+Space : ver-xnotas-sbranch")
(mi/registrar-comando
 "cmd : crear-repositorio-github"
  "g+Space : crear-repositorio-github")

(mi/registrar-comando
 "markdown a html (pandoc)"
 "pandoc documento.md -s -o documento.html")
(mi/registrar-comando
 "de html a pdf (weasyprint)"
 "weasyprint pagina.html salida.pdf")
 (mi/registrar-comando
 "markdown a pdf (pandoc)"
 "pandoc info.md -o salida.pdf")
 (mi/registrar-comando
 "magit (git) funcionalidad"
  "- abrir magit : (linea de comandos)
      magit-status
   - ver commits :   atajo -> l  b
   - nuevo commit : 
       aceptar todos cambios -> S
       pulsa c  para abrir el panel de opciones de commit
       pulsa c de nuevo para crear un commit estandar
       escribe el mensaje del commit en la primera linea del buffer abierto
       pulsa C-c C-c para guardar el mensaje y finalizar el commit
    - push a github : 
       atajo  P  y luego p  finalmente acepta el input.           
    - set url push : 
       En Magit, presiona M (remotos) y luego 'a' para añadir el remoto (por ejemplo, origin) con esa URL.
       verificación: En la cabecera de magit-status aparece el remoto origin listado junto a Head: master.
   ")
 (mi/registrar-comando
 "de html a pdf (weasyprint)"
 "weasyprint pagina.html salida.pdf")

(mi/registrar-comando
 "basic html plantilla"
 "<!DOCTYPE html>
<html lang=\"en\">
  <head>
    <meta charset=\"UTF-8\">
    <meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">
    <meta http-equiv=\"X-UA-Compatible\" content=\"ie=edge\">
    <title>HTML 5 Boilerplate</title>
    <link rel=\"stylesheet\" href=\"style.css\">
  </head>
  <body>
    <script src=\"index.js\"></script>
  </body>
</html>")

;(define-key minibuffer-local-map (kbd "q") #'abort-recursive-edit)
;(with-eval-after-load 'transient
; (define-key transient-map (kbd "q") #'transient-quit-one))
(defun buscar-repo-github (repo-name)
  "Comprueba si REPO-NAME existe en los repositorios del usuario autenticado en gh."
  (interactive "sNombre del repositorio a buscar: ")
  (let* ((repos (process-lines "gh" "repo" "list" "--limit" "100"
                               "--json" "name" "--jq" ".[].name"))
         (matches (seq-filter (lambda (r) (string-match-p (regexp-quote repo-name) r)) repos)))
    (if matches
        (message "Existe (%d coincidencia%s): %s"
                 (length matches)
                 (if (= (length matches) 1) "" "s")
                 (string-join matches ", "))
      (message "No existe ningún repositorio que coincida con \"%s\"." repo-name))))
(defun mi-crear-xnotas (nombre-rama)   
  "Crea una carpeta xNotas junto al directorio del archivo actual,
inicia un repo Git, crea una rama con NOMBRE-RAMA y añade miNota.md."
  (interactive "sNombre de la nota (rama): ")
  (let* ((archivo-actual (or (buffer-file-name) default-directory))
         ;; Directorio que contiene el archivo actual
         (dir-archivo (file-name-directory (expand-file-name archivo-actual)))
         ;; Ruta padre (donde está la carpeta del archivo actual)
         (dir-padre (file-name-directory (directory-file-name dir-archivo)))
         (dir-xnotas (expand-file-name "xNotas" dir-padre))
         (archivo-nota (expand-file-name "miNota.md" dir-xnotas))
         ;; Limpiar espacios en el nombre de la rama para evitar errores en Git
         (rama-limpia (replace-regexp-in-string "[[:space:]]+" "-" (string-trim nombre-rama))))

    (when (string-empty-p rama-limpia)
      (user-error "El nombre de la nota no puede estar vacío"))

    ;; 1. Si ya existe xNotas, eliminarla recursivamente
    (when (file-exists-p dir-xnotas)
      (delete-directory dir-xnotas t))

    ;; 2. Crear la nueva carpeta xNotas
    (make-directory dir-xnotas t)

    ;; 3. Crear el archivo miNota.md
    (with-temp-file archivo-nota
      (insert (format "# %s\n\n" nombre-rama)))

    ;; 4. Ejecutar comandos Git dentro de xNotas
    (let ((default-directory dir-xnotas))
      (shell-command "git init")
      (shell-command (format "git checkout -b %s" (shell-quote-argument rama-limpia)))
      (shell-command "git add miNota.md"))

    ;; 5. Abrir miNota.md en Emacs
    (find-file archivo-nota)
    (message "Listo: xNotas creada en %s en la rama '%s'" dir-xnotas rama-limpia)))
(defun mi--encontrar-raiz-xnotas ()
  "Devuelve la ruta de la carpeta xNotas si el buffer o directorio actual está dentro de ella, o nil."
  (let* ((ruta-base (expand-file-name (or (buffer-file-name) default-directory)))
         (dir-actual (if (file-directory-p ruta-base)
                         (file-name-as-directory ruta-base)
                       (file-name-directory ruta-base)))
         (actual dir-actual)
         (encontrado nil))
    (while (and actual (not encontrado))
      (if (string= (file-name-nondirectory (directory-file-name actual)) "xNotas")
          (setq encontrado actual)
        (let ((padre (file-name-directory (directory-file-name actual))))
          (setq actual (if (string= padre actual) nil padre)))))
    encontrado))

(defun mi--cerrar-buffers-en-dir (dir)
  "Cierra sin preguntar los buffers que visitan archivos dentro de DIR."
  (let ((dir-norm (file-name-as-directory (expand-file-name dir))))
    (dolist (buf (buffer-list))
      (let ((f (buffer-file-name buf)))
        (when (and f (string-prefix-p dir-norm (expand-file-name f)))
          (with-current-buffer buf
            (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(defun mi-publicar-y-limpiar-xnotas ()
  "Verifica estar dentro de xNotas, hace commit con el nombre de la rama actual,
hace push a https://github.com/Mewtwo-pro/mis-notas.git y elimina xNotas."
  (interactive)
  (let ((dir-xnotas (mi--encontrar-raiz-xnotas))
        (remote-url "https://github.com/Mewtwo-pro/mis-notas.git"))
    (unless dir-xnotas
      (user-error "No estás dentro de ninguna carpeta xNotas"))

    ;; Guardar buffer actual si tiene cambios sin guardar
    (when (and (buffer-file-name) (buffer-modified-p))
      (save-buffer))

    (let* ((default-directory dir-xnotas)
           (rama (string-trim
                  (shell-command-to-string "git rev-parse --abbrev-ref HEAD"))))
      (when (or (string-empty-p rama) (string= rama "HEAD"))
        (user-error "No se pudo determinar una rama Git válida"))

      ;; 1. Asegurar cambios preparados y hacer commit con el nombre de la rama actual
      (unless (zerop (shell-command "git add -A"))
        (user-error "Error al ejecutar git add"))

      (unless (zerop (shell-command
                      (format "git commit -m %s" (shell-quote-argument rama))))
        (user-error "Error al hacer commit (verifica que haya cambios o identidad git configurada)"))

      ;; 2. Push de la rama actual al repositorio remoto indicado
      (unless (zerop (shell-command
                      (format "git push -u %s %s"
                              (shell-quote-argument remote-url)
                              (shell-quote-argument rama))))
        (user-error "Falló el git push; intente de nuevo  :("))

      ;; 3. Moverse fuera de xNotas, cerrar buffers internos y borrar la carpeta
      (let ((dir-salida (file-name-directory (directory-file-name dir-xnotas))))
        (when (string-prefix-p (file-name-as-directory (expand-file-name dir-xnotas))
                               (expand-file-name default-directory))
          (cd dir-salida))
        (mi--cerrar-buffers-en-dir dir-xnotas)
        (delete-directory dir-xnotas t)
        (setq default-directory dir-salida)
        (message "Publicado '%s' y carpeta xNotas eliminada." rama)))))

(defun ver-xnotas-branch ()
  "Busca una rama de Mewtwo-pro/mis-notas y la abre en el navegador."
  (interactive)
  (let* ((repo-url "https://github.com/Mewtwo-pro/mis-notas.git")
         (web-base "https://github.com/Mewtwo-pro/mis-notas/blob/")
         (raw-lines (process-lines "git" "ls-remote" "--heads" repo-url))
         (branches (mapcar (lambda (line)
                             (car (last (split-string line "refs/heads/"))))
                           raw-lines)))
    (if (null branches)
        (message "No se encontraron ramas o no hubo respuesta del repositorio.")
      (let* ((chosen (completing-read "Abrir rama en navegador: " branches nil t))
             (encoded (url-hexify-string chosen))
             (target-url (concat web-base encoded "/miNota.md")))
        (browse-url target-url)
        (message "Abriendo %s" target-url)))))
(defun crear-repositorio-github (repo-name &optional private)
  "Create a GitHub repo named REPO-NAME in the current buffer's directory and push.
With prefix argument PRIVATE (C-u), create a private repository."
  (interactive
   (let* ((base-dir (file-name-directory (or (buffer-file-name) default-directory)))
          (default-name (file-name-nondirectory (directory-file-name base-dir)))
          (name (read-string (format "Nombre del repositorio (default %s): " default-name)
                             nil nil default-name)))
     (list name current-prefix-arg)))
  (let* ((dir (file-name-directory (or (buffer-file-name) default-directory)))
         (visibility (if private "--private" "--public"))
         (cmd (format "gh repo create %s %s --source=. --remote=origin --push"
                      (shell-quote-argument repo-name)
                      visibility)))
    (unless (and dir (file-directory-p dir))
      (user-error "No se pudo determinar un directorio válido para el buffer actual"))
    (let ((default-directory dir))
      (if (zerop (shell-command cmd))
          (message "Repositorio '%s' creado y subido desde %s" repo-name dir)
        (user-error "Falló la ejecución de gh repo create en %s" dir)))))

(with-eval-after-load 'eglot
  ;; Evitar que Eglot gestione o active automáticamente estas funciones
  (add-to-list 'eglot-stay-out-of 'flymake)
  (add-to-list 'eglot-stay-out-of 'inlay-hints)
  (add-to-list 'eglot-stay-out-of 'eldoc)
  (add-to-list 'eglot-stay-out-of 'eglot-highlight-symbol-mode)

  ;; Desactivar :documentHighlightProvider en el servidor LSP (quita el resaltado de similares)
  (add-to-list 'eglot-ignored-server-capabilities :documentHighlightProvider)

  ;; Asegurar que queden apagados al entrar en eglot-managed-mode
  (add-hook 'eglot-managed-mode-hook
            (lambda ()
              (eldoc-mode -1)
              (eglot-inlay-hints-mode -1)
              (when (bound-and-true-p eglot-highlight-symbol-mode)
                (eglot-highlight-symbol-mode -1)))))

(global-eldoc-mode -1)
