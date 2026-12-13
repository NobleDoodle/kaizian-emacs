;;; kaizian.el --- Kaizian Emacs configuration -*- lexical-binding: t -*-
;;; This file is managed by kaizian-emacs and will be overwritten on updates.
;;; Put your personal customizations in init.el instead.

(require 'subr-x)
(require 'cl-lib)

;; Ensure Kaizian's commands are on PATH (needed when started via emacs.service)
(let ((kaizian-bin (expand-file-name "bin" (or (getenv "KAIZIAN_PATH") "/usr/share/kaizian"))))
  (unless (member kaizian-bin exec-path)
    (add-to-list 'exec-path kaizian-bin)
    (setenv "PATH" (concat kaizian-bin ":" (getenv "PATH")))))

;;; --- Kaizian theme integration ---

;; Kaizian keeps the active theme in XDG state: kaizian-theme-set renders it
;; into ~/.local/state/kaizian/current/theme/ and records its name beside it.
(defun kaizian--current-base ()
  "Return the directory holding Kaizian's current theme assets."
  (expand-file-name "~/.local/state/kaizian/current"))

(defvar kaizian-theme-directory
  (expand-file-name "theme" (kaizian--current-base))
  "Directory holding the current Kaizian theme's generated assets.")
(defvar kaizian-theme-name-file
  (expand-file-name "theme.name" (kaizian--current-base))
  "File holding the current Kaizian theme name; watched for theme changes.")
(defvar kaizian-color-bg)
(defvar kaizian-color-fg)

(add-to-list 'load-path kaizian-theme-directory)
(add-to-list 'custom-theme-load-path "~/.config/emacs/themes")

(defun kaizian-light-theme-p ()
  "Return non-nil if the current Kaizian theme is a light theme.
Kaizian records the mode in colors.toml (`mode = \"light\"'); a theme
may also carry a light.mode marker file, honored here too."
  (or (file-exists-p (expand-file-name "light.mode" kaizian-theme-directory))
      (let ((colors (expand-file-name "colors.toml" kaizian-theme-directory)))
        (and (file-readable-p colors)
             (with-temp-buffer
               (insert-file-contents colors)
               (goto-char (point-min))
               (and (re-search-forward
                     "^[ \t]*mode[ \t]*=[ \t]*[\"']?light[\"']?[ \t]*$" nil t)
                    t))))))

(defun kaizian-apply-theme ()
  "Load Kaizian colors and apply them as an Emacs theme."
  (interactive)
  (let ((colors-file (expand-file-name "kaizian-colors.el" kaizian-theme-directory)))
    (if (file-exists-p colors-file)
        (progn
          ;; kaizian-colors.el `setq's only the colors its template rendered,
          ;; so switching from a semantic theme to a legacy color0..15 one
          ;; would leave the previous theme's semantic colors bound and in
          ;; use. Clear them first so the theme sees a genuinely absent value.
          (dolist (sym '(kaizian-color-muted kaizian-color-selection
                         kaizian-color-dark-fg kaizian-color-light-fg
                         kaizian-color-bright-fg kaizian-color-dark-bg
                         kaizian-color-darker-bg kaizian-color-lighter-bg
                         kaizian-color-orange))
            (makunbound sym))
          (load-file colors-file)
          ;; Keep the incoming base colors visible while the shared theme
          ;; symbol is disabled and rebuilt below.
          (set-face-attribute 'default nil
                              :background kaizian-color-bg
                              :foreground kaizian-color-fg)
          (modify-all-frames-parameters
           `((background-color . ,kaizian-color-bg)
             (foreground-color . ,kaizian-color-fg)))
          ;; Fully disable and unload the theme to clear all stale face settings.
          (dolist (theme '(kaizian))
            (disable-theme theme)
            (put theme 'theme-settings nil)
            (setq custom-known-themes (delq theme custom-known-themes)))
          (let ((theme-file (locate-file "kaizian-theme"
                                         custom-theme-load-path '(".el"))))
            (load-file theme-file)
            (enable-theme 'kaizian)))
      (message "Kaizian colors not available; skipping theme load."))))

;;; --- Kaizian font integration ---

(defun kaizian--match-in-file (file regex &optional group)
  "Return the GROUP-th match (default 1) when REGEX matches in FILE, or nil."
  (let ((path (expand-file-name file)))
    (when (file-readable-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (goto-char (point-min))
        (when (re-search-forward regex nil t)
          (match-string (or group 1)))))))

(defun kaizian--current-terminal ()
  "Return a symbol naming the active default terminal, or nil.
Possible values: \\='foot, \\='alacritty, \\='kitty, \\='ghostty.
Resolves via ~/.config/xdg-terminals.list, falling back to a probe
of known candidates, in the order Kaizian offers them. Ghostty is Kaizian's
default terminal, and `kaizian-default-terminal' writes xdg-terminals.list
when the user picks one; until then the probe is all we have."
  (let* ((dirs '("~/.local/share/applications"
                 "/usr/share/applications"
                 "/usr/local/share/applications"))
         (installed
          (lambda (entry)
            (and (stringp entry)
                 (not (string-empty-p entry))
                 (cl-some (lambda (d) (file-exists-p (expand-file-name entry d)))
                          dirs))))
         (list-file (expand-file-name "~/.config/xdg-terminals.list"))
         (entries (when (file-readable-p list-file)
                    (with-temp-buffer
                      (insert-file-contents list-file)
                      (mapcar (lambda (l)
                                (string-trim (replace-regexp-in-string "#.*" "" l)))
                              (split-string (buffer-string) "\n")))))
         (entry (or (cl-find-if installed entries)
                    (cl-find-if installed
                                '("com.mitchellh.ghostty.desktop"
                                  "foot.desktop"
                                  "kitty.desktop"
                                  "Alacritty.desktop")))))
    (when entry
      (cond
       ((string-match-p "[Aa]lacritty" entry) 'alacritty)
       ((string-match-p "kitty" entry) 'kitty)
       ((string-match-p "ghostty" entry) 'ghostty)
       ;; Match foot last: it is a substring of nothing else here, but
       ;; "foot-server.desktop"/"footclient.desktop" are also valid entries.
       ((string-match-p "foot" entry) 'foot)))))

(defun kaizian--terminal-config-file ()
  "Return the active terminal's config file path, or nil."
  (pcase (kaizian--current-terminal)
    ('alacritty (expand-file-name "~/.config/alacritty/alacritty.toml"))
    ('kitty     (expand-file-name "~/.config/kitty/kitty.conf"))
    ('ghostty   (expand-file-name "~/.config/ghostty/config"))
    ('foot      (expand-file-name "~/.config/foot/foot.ini"))))

(defun kaizian--terminal-font-size ()
  "Return the font size from the active terminal's config, or nil.
Returned as a string like \"11.5\"."
  (pcase (kaizian--current-terminal)
    ('alacritty
     ;; Restrict to the [font] section so unrelated `size =` entries don't win.
     (let ((file (expand-file-name "~/.config/alacritty/alacritty.toml")))
       (when (file-readable-p file)
         (with-temp-buffer
           (insert-file-contents file)
           (goto-char (point-min))
           (when (re-search-forward "^\\[font\\][ \t]*$" nil t)
             (let ((bound (or (save-excursion
                                (when (re-search-forward "^\\[" nil t)
                                  (match-beginning 0)))
                              (point-max))))
               (when (re-search-forward
                      "^size[ \t]*=[ \t]*\\([0-9]+\\(?:\\.[0-9]+\\)?\\)"
                      bound t)
                 (match-string 1))))))))
    ('kitty
     (kaizian--match-in-file "~/.config/kitty/kitty.conf"
                             "^font_size[ \t]+\\([0-9]+\\(?:\\.[0-9]+\\)?\\)"))
    ('ghostty
     (kaizian--match-in-file "~/.config/ghostty/config"
                             "^font-size[ \t]*=[ \t]*\\([0-9]+\\(?:\\.[0-9]+\\)?\\)"))
    ('foot
     ;; Foot carries the size in the font spec itself:
     ;;   font=JetBrainsMono Nerd Font:size=9
     ;; Anchor on the `font=' key so `font-bold'/`font-italic' can't win.
     (kaizian--match-in-file "~/.config/foot/foot.ini"
                             "^font[ \t]*=[^\n]*:size=\\([0-9]+\\(?:\\.[0-9]+\\)?\\)"))))

(defun kaizian--terminal-font-family ()
  "Return the font family configured in the active terminal, or nil.
This is the family the user actually sees: `kaizian-font-set' always
rewrites it, whereas the fontconfig `monospace' alias can be shadowed by a
system conf.d rule and never
reflect the user's choice."
  (pcase (kaizian--current-terminal)
    ('alacritty
     ;; Restrict to the [font] section so an unrelated `family =` won't win.
     (let ((file (expand-file-name "~/.config/alacritty/alacritty.toml")))
       (when (file-readable-p file)
         (with-temp-buffer
           (insert-file-contents file)
           (goto-char (point-min))
           (when (re-search-forward "^\\[font\\][ \t]*$" nil t)
             (let ((bound (or (save-excursion
                                (when (re-search-forward "^\\[" nil t)
                                  (match-beginning 0)))
                              (point-max))))
               (when (re-search-forward
                      "family[ \t]*=[ \t]*[\"']\\([^\"']+\\)[\"']" bound t)
                 (match-string 1))))))))
    ('kitty
     (kaizian--match-in-file "~/.config/kitty/kitty.conf"
                             "^font_family[ \t]+\\(.+?\\)[ \t]*$"))
    ('ghostty
     (kaizian--match-in-file "~/.config/ghostty/config"
                             "^font-family[ \t]*=[ \t]*[\"']?\\([^\"'\n]+?\\)[\"']?[ \t]*$"))
    ('foot
     (kaizian--match-in-file "~/.config/foot/foot.ini"
                             "^font[ \t]*=[ \t]*\\([^:\n]+\\)"))))

(defun kaizian-current-font ()
  "Return the font family Emacs should use to match Kaizian.
Prefer the active terminal's configured family — it is what the user
actually sees, and `kaizian-font-set' keeps it current. Fall back to the
fontconfig `monospace' alias (via `kaizian-font-current'), then to a Waybar
stylesheet if one sets a font. The alias is only a fallback because a system
conf.d rule can shadow the user's fontconfig override, leaving the alias
stuck on the packaged default while the terminal shows the chosen font."
  (or (let ((fam (kaizian--terminal-font-family)))
        (and fam (setq fam (string-trim fam))
             (not (string-empty-p fam)) fam))
      (and (executable-find "kaizian-font-current")
           (let ((f (string-trim (shell-command-to-string "kaizian-font-current"))))
             (and (not (string-empty-p f)) f)))
      (kaizian--match-in-file "~/.config/waybar/style.css"
                              "font-family:[ \t]*[\"']?\\([^;\"'\n]+\\)")
      ""))

(defun kaizian-current-font-size ()
  "Return the intended Kaizian font size in Emacs height units (1/10 pt).
This mirrors the active terminal's point size; `kaizian-apply-font' realizes
it per display backend. Defaults to 12pt when no terminal size is found."
  (let ((size (kaizian--terminal-font-size)))
    (round (* (if size (string-to-number size) 12.0) 10))))

(defun kaizian-apply-font ()
  "Set the Emacs default font to match Kaizian.
On the pgtk build, specify an absolute PIXEL size rather than a point size.
A desktop text size can fold its scaling into BOTH the
terminal point size we mirror AND GNOME's text-scaling-factor, and pgtk
applies that factor to point-sized fonts — so a point size renders scaled
twice and ends up larger than the terminal. A pixel size sidesteps the GTK
factor (and its startup-only caching, which otherwise lags live size changes),
so Emacs matches the terminal at any size; Wayland's per-output surface
scaling still handles HiDPI. 1pt = 1/72in at GTK's 96 logical DPI, so
px = pt * 96/72. X11/XWayland builds ignore the GTK factor and get no surface
scaling, so they keep a point size scaled by the monitor factor."
  (let ((font (kaizian-current-font))
        (pt (/ (kaizian-current-font-size) 10.0)))
    (when (and font (not (string-empty-p font)))
      (let ((spec
             (if (featurep 'pgtk)
                 (format "%s:pixelsize=%d" font (max 1 (round (* pt (/ 96.0 72.0)))))
               (let ((s (string-to-number
                         (string-trim
                          (shell-command-to-string
                           "hyprctl monitors | grep -oP 'scale:\\s*\\K[0-9]+\\.?[0-9]*' | head -1")))))
                 (format "%s-%g" font (* pt (if (or (zerop s) (< s 1)) 1.0 s)))))))
        ;; Set the default face (covers new frames and inheriting faces)...
        (set-face-attribute 'default nil :font spec)
        ;; ...then retag each live graphical frame (set-face-attribute alone
        ;; only takes on newly-created frames).
        (dolist (frame (frame-list))
          (when (display-graphic-p frame)
            (set-frame-font spec nil (list frame))))
        ;; Replace (not append) so default-frame-alist doesn't accumulate.
        (setf (alist-get 'font default-frame-alist) spec)))))

;;; --- Clean UI ---

(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(set-frame-parameter nil 'internal-border-width 8)
(add-to-list 'default-frame-alist '(internal-border-width . 8))

;; Apply on startup
(kaizian-apply-theme)
(kaizian-apply-font)

;; Watch for theme changes so Emacs reloads from within its own event loop.
;; We watch theme.name (not the theme/ directory) because theme-set does
;; rm -rf + mv on the directory, which destroys inotify watches.
(require 'filenotify)
(defvar kaizian--theme-watch nil "File notification descriptor for theme changes.")
(let ((theme-name-file kaizian-theme-name-file))
  (when (file-exists-p theme-name-file)
    (when kaizian--theme-watch
      (file-notify-rm-watch kaizian--theme-watch))
    (setq kaizian--theme-watch
          (file-notify-add-watch
           theme-name-file '(change)
           (lambda (_event)
             (kaizian-apply-theme)
             (kaizian-apply-font))))))

;; Watch font sources so size and family changes are picked up live.
;; Size lives in the terminal config, the family in fontconfig (kaizian-font-set
;; writes both); a Waybar stylesheet is watched too, if there is one. Watch all applicable sources — a file that never changes is
;; a harmless watch, and the managed font-set hook reloads us regardless.
(defvar kaizian--font-watches nil
  "File notification descriptors for font-related files.")
(dolist (desc kaizian--font-watches)
  (ignore-errors (file-notify-rm-watch desc)))
(setq kaizian--font-watches nil)
(dolist (file (delq nil (list (kaizian--terminal-config-file)
                              (expand-file-name "~/.config/fontconfig/fonts.conf")
                              (expand-file-name "~/.config/waybar/style.css"))))
  (when (file-exists-p file)
    (push (file-notify-add-watch
           file '(change)
           (lambda (_event) (kaizian-apply-font)))
          kaizian--font-watches)))

;; Install the drop-in hooks for users whose package was upgraded without
;; re-running kaizian-emacs-setup. Cheap guard: once the drop-in exists,
;; skip entirely (no subprocess). Async (destination 0) with errors ignored so
;; startup never blocks.
(when (and (executable-find "kaizian-hook-install")
           (not (file-exists-p
                 (expand-file-name "~/.config/kaizian/hooks/theme-set.d/kaizian-emacs")))
           (executable-find "kaizian-emacs-sync-hooks"))
  (ignore-errors (call-process "kaizian-emacs-sync-hooks" nil 0 nil)))

;; Refresh the color template for users whose package was upgraded without
;; re-running kaizian-emacs-setup. Nothing runs setup automatically -- a
;; package's scripts run as root against root's HOME -- so an upgraded install
;; would keep an old template until the next manual setup run.
;;
;; Render the colors too when the current theme has none yet: kaizian-theme-set
;; renders the template only on a theme change, so right after setup the theme
;; directory has no kaizian-colors.el and Emacs would start uncolored.
;;
;; Cheap guards: skip entirely when the templates match and the colors exist,
;; which is every startup after the first.

(defconst kaizian--packaged-template
  "/usr/share/kaizian-emacs/kaizian-colors.el.tpl"
  "Color template shipped by the package.")

(defconst kaizian--user-template
  (expand-file-name "~/.config/kaizian/themed/kaizian-colors.el.tpl")
  "Color template Kaizian renders at theme-set time.")

(defun kaizian--render-colors ()
  "Render `kaizian--user-template' into the current theme directory.
Substitutes Kaizian's own resolved colors, so this stays in step with
what `kaizian-theme-set' would produce without waiting for a theme
change. Returns non-nil when the file was written."
  (let ((colors (expand-file-name "colors.toml" kaizian-theme-directory)))
    (when (and (file-readable-p colors)
               (file-readable-p kaizian--user-template)
               (file-writable-p kaizian-theme-directory)
               (executable-find "kaizian-theme-color"))
      (let ((table (with-temp-buffer
                     (when (zerop (call-process "kaizian-theme-color" nil t nil
                                                "--file" colors "--all"))
                       (split-string (buffer-string) "
" t)))))
        (when table
          (with-temp-buffer
            (insert-file-contents kaizian--user-template)
            (dolist (row table)
              (let* ((parts (split-string row "	"))
                     (key (car parts))
                     (value (cadr parts)))
                (when (and key value)
                  (goto-char (point-min))
                  (while (search-forward (format "{{ %s }}" key) nil t)
                    (replace-match value t t)))))
            (write-region (point-min) (point-max)
                          (expand-file-name "kaizian-colors.el"
                                            kaizian-theme-directory)
                          nil 'quiet))
          t)))))

(defun kaizian--file-contents (file)
  "Contents of FILE as a string, or nil when it cannot be read."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents-literally file)
      (buffer-string))))

(ignore-errors
  (let ((packaged (kaizian--file-contents kaizian--packaged-template))
        (stale nil))
    (when (and packaged
               (not (equal packaged
                           (kaizian--file-contents kaizian--user-template))))
      (make-directory (file-name-directory kaizian--user-template) t)
      (copy-file kaizian--packaged-template kaizian--user-template t)
      (setq stale t))
    (when (or stale
              (not (file-exists-p (expand-file-name "kaizian-colors.el"
                                                    kaizian-theme-directory))))
      (when (kaizian--render-colors)
        (kaizian-apply-theme)))))

;; Start the Emacs server
(require 'server)
(unless (server-running-p)
  (server-start))

;;; --- Shell configuration ---

(setq explicit-shell-file-name "/bin/bash")
(setq explicit-bash-args
      `("--noediting" "--rcfile"
        ,(expand-file-name "shell-bashrc" user-emacs-directory) "-i"))
(setq shell-command-switch "-lc")
(setq comint-terminfo-terminal "xterm-256color")

(add-hook 'shell-mode-hook
          (lambda ()
            (add-hook 'comint-preoutput-filter-functions
                      (lambda (text)
                        (replace-regexp-in-string "\033\\][0-9]+;[^\007\033]*[\007\033\\\\]" "" text))
                      nil t)))

;;; --- Strip trailing whitespace on save ---

(add-hook 'before-save-hook #'delete-trailing-whitespace)

;;; kaizian.el ends here
