;;; init-social.el  --- Custom configuration -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(setup telega
  (keymap-global-set "C-c t" (identity telega-prefix-map))
  (:when-loaded
    (:with-map telega-prefix-map
      (:bind
       "p" telega-chatbuf-filter-search
       "d" telega-chat-remove-member
       "m" telega-describe-chat-members
       "x" telega-chatbuf-thread-cancel
       ;; quickly opens a Telegram message link from the clipboard
       "o" (lambda () (interactive) (browse-url (current-kill 0)))))
    (:with-map telega-msg-button-map
      (:bind
       "C" +telega-save-file-to-clipboard
       "s" +telega-msg-save-to-cloud-copyleft))
    (:also-load telega-bridge-bot
                telega-alert
                telega-mnz
                lib-telega
                telega-notifications
                ;; If language-detection is available,
                ;; then laguage could be detected automatically
                ;; for code blocks without language explicitly specified.
                language-detection)
    (:advice telega-chat-buffer-auto-fill :around #'+telega-auto-fill-window)
    (:advice telega-root-buffer-auto-fill :around #'+telega-auto-fill-window)
    (add-hook 'enable-theme-functions #'+telega-redraw-for-theme)
    ;; palettes 根据使用主题的配色去置换
    (setq telega-builtin-palettes-alist
          '((light
             ((:outline "#b4637a") (:foreground "#b4637a") (:background "#d1c7c7"))
             ((:outline "#ea9d34") (:foreground "#ea9d34") (:background "#d1ccc7"))
             ((:outline "#907aa9") (:foreground "#907aa9") (:background "#cdc7d1"))
             ((:outline "#568D68") (:foreground "#568D68") (:background "#c7d1c7"))
             ((:outline "#286983") (:foreground "#286983") (:background "#cacfcf"))
             ((:outline "#56949f") (:foreground "#56949f") (:background "#c6cbd1"))
             ((:outline "#d7827e") (:foreground "#d7827e") (:background "#d1c7cb")))
            (dark
             ((:outline "#eb6f92") (:foreground "#eb6f92") (:background "#3d2828"))
             ((:outline "#f6c177") (:foreground "#f6c177") (:background "#2c2620"))
             ((:outline "#b294bb") (:foreground "#b294bb") (:background "#2e1e2e"))
             ((:outline "#95b1ac") (:foreground "#95b1ac") (:background "#1e2e1e"))
             ((:outline "#81a2be") (:foreground "#81a2be") (:background "#234242"))
             ((:outline "#9ccfd8") (:foreground "#9ccfd8") (:background "#1e262e"))
             ((:outline "#ebbcba") (:foreground "#ebbcba") (:background "#470528")))))
    (setopt
     telega-autoplay-mode t
     telega-notifications-mode t
     telega-emoji-use-images nil
     telega-notifications-msg-temex '(and (not outgoing)
                                          (not (chat (or (type channel))))
                                          (not (type ChatAddMembers ChatJoinByLink ChatJoinByRequest))
                                          (not (sender (user (username "MissRose_bot"))))
                                          (contains "dape\\|jdtls\\|eglot\\|meow\\|[eE]macs\\|telega\\|@Lucius_Chen"))
     ;; telega-msg-heading-with-date-and-status t
     ;; telega-debug t
     ;; telega-server-verbosity 4
     ;; adjust the size for sticker
     telega-open-file-function 'org-open-file
     telega-chat-fill-column 90
     telega-sticker-size '(6 . 24)
     ;; 替代两行头像，防止头像因为字符高度不统一裂开。
     telega-avatar-workaround-gaps-for (when (display-graphic-p) '(return t))
          ;; 以下都是 telega-symbols-emojify 中的 telega-symbol
     ;; telega-symbol
     ;; remove iterm from `telega-symbols-emojify`
     telega-symbols-emojify
     (cl-reduce (lambda (emojify key)
                  (assq-delete-all key emojify))
                '(checkmark heavy-checkmark button-close)
                :initial-value telega-symbols-emojify)
     telega-symbol-checkmark (nerd-icons-mdicon "nf-md-check")
     telega-symbol-heavy-checkmark (nerd-icons-codicon "nf-cod-check_all")
     telega-symbol-mark (propertize " " 'face 'telega-button-highlight)
     telega-symbol-button-close (nerd-icons-mdicon "nf-md-close_box_outline")
     telega-translate-to-language-by-default "zh"
     telega-msg-save-dir "~/Downloads"
     telega-chat-input-markups '("markdown2" "org")
     ;; telega-root
     telega-root-default-view-function 'telega-view-folders
     telega-root-keep-cursor 'track
     telega-root-show-avatars nil
     telega-root-buffer-name "*Telega Root*"
     ;; remove chat folder icons
     telega-chat-folders-insexp (lambda () nil)
     telega-filters-custom nil
     telega-root-fill-column 70 ; fill-column
     telega-filter-custom-show-folders nil
     telega-symbol-rich-text-table-border '(?─ ?\s ?\s)
     ;; telega-bridge-bot
     ;; 获取永久性的 access token
     ;; #+begin_src verb :wrap src ob-verb-response
     ;; POST https://matrix-client.matrix.org/_matrix/client/r0/login
     ;; Content-Type: application/json

     ;; {
     ;;   "type": "m.login.password",
     ;;   "identifier": {"type": "m.id.user","user": "<username>"},
     ;;   "password": "<password>",
     ;;   "refresh_token": false
     ;; }
     ;; #+end_src
     telega-bridge-bot-matrix-access-token (auth-source-pick-first-password :host "matrix.org" :user "@lucius_chen:matrix.org")
     telega-bridge-bot-bridge-info-plist
     ;; telega 中在 Telega Root 对应的群组上 i 键查看 -1001773572820 和 6332621450
     ;; chat-id 由 Room Settings -> Advanced -> Internal room ID 得来
     ;; access token 是在 Help & About 当中，每次新设备加入似乎会自动刷新，因此需要更新 .password。
     '(-1001773572820                ; @emacs_china
       (6332621450                   ; @yamatrix_bridge_bot
        (:chat-id "!RJop14SURbXkiNbXJVEcblueYoxsvL16NxF_LdnfIH8" :type :matrix))
       -1001478915941                ; @vimzh_real
       (5296957089                   ; @nichi_matrix_bot
        (:chat-id "!2KhbxzkrlqGS6zMD:nichi.co" :type :matrix))
       -1001480067069                ; @keyboard_cn
       (6332621450                   ; @yamatrix_bridge_bot
        (:chat-id "!JDky93zy3mmuljy6WwXNcsXIS2y1SbvDnwXjz7ZINsY" :type :matrix))
       -1001154313178                ; @coder_ot
       (6332621450                   ; @yamatrix_bridge_bot
        (:chat-id "!FYpmc5j4dCu8SywBUqi1IaaJ49XMOIL9iz0NZW5R6Ko" :type :matrix))
       -1001873425044                ; @Emacs_CN Lite
       (420415423                    ; @yamatrix_bridge_bot
        (:chat-id "!rWYkGlkTdVlOsniLSh:matrix.org" :type :matrix))
       -1001031857103                ; @archlinuxcn_group
       (5296957089                   ; @nichi_matrix_bot
        (:chat-id "!YkBCOsxHJvtzDSJCGa:nichi.co" :type :matrix))
       -1001179606678                ; @ArchlinuxCN_Appearance
       (5296957089                   ; @nichi_matrix_bot
        (:chat-id "!UdcRVLCUPlBpwjoUET:nichi.co" :type :matrix))
       -1001066867565                ; ～现代前端魔法部～
       (420415423                    ; @matrix_t2bot
        (:chat-id "!kkriwaRKIBYFoYfXjb:matrix.org" :type :matrix)))
     telega-box-button-styles (let ((styles (copy-tree telega-box-button-styles)))
                                (dolist (tag '(owner-sender-tag admin-sender-tag))
                                  (setf (plist-get (alist-get tag styles)
                                                   :passive-face)
                                        'telega-shadow))
                                styles))
    (when IS-MAC
      (advice-add 'telega-alert--notify :filter-args
                  #'+telega-alert--strip-text-properties)
      (alert-define-style
       'telega-osx-notifier
       :title "Native macOS notification without echo output"
       :notifier #'+telega-alert--osx-notifier-notify)
      (alert-add-rule :mode 'telega-chat-mode :style 'telega-osx-notifier)
      (telega-alert-mode 1))
    ;; ignore messages from blocked senders (users or chats)
    (:with-hook telega-msg-ignore-predicates
      (:hook (telega-match-gen-predicate 'msg '(sender is-blocked))))
    ;; Normalize the heart reaction to the emoji variant so both the
    ;; message bubble and `!' completion candidates use ❤️ instead of ❤.
    (:advice telega-ins--msg-reaction-type :around
             (lambda (fn rt)
               (if (eq (telega--tl-type rt) 'reactionTypeEmoji)
                   (telega-ins
                    (if (equal (telega-tl-str rt :emoji) "❤") "❤️"
                      (telega-tl-str rt :emoji)))
                 (funcall fn rt))))
    (:with-feature telega-util
      (:advice telega-msg-reaction-title-for-completion :filter-return
               (lambda (s)
                 (if (string-prefix-p "❤" s)
                     (concat "❤️" (substring s 1))
                   s))))
    (:with-mode telega-chat-mode
      (:hook telega-completions-setup-capf)
      (:hook (lambda ()
               (setq-local completion-cycle-threshold nil)
               (electric-pair-local-mode -1))))
    (:with-mode telega-image-mode (:hook image-transform-fit-to-window))
    ;; telega-mnz
    (global-telega-mnz-mode 1)

    ;; Linux settings
    ;; (when IS-LINUX
    ;;   (setq telega-proxies (list '(:server "127.0.0.1"
    ;;                                        :port 7897
    ;;                                        :enable t
    ;;                                        :type (:@type "proxyTypeSocks5"
    ;;                                                      :username "" :password "")))))
    ;; Org only consults `org-file-apps-gnu' on GNU systems.
    (unless IS-MAC
      (with-eval-after-load 'org
        (setcdr (assq t org-file-apps-gnu) 'browse-url-xdg-open)))))

(setup mastodon
  (:when-loaded
    (:also-load lib-mastodon)
    (:with-map mastodon-mode-map
      (:bind "T" mastodon-detect-and-translate))
    (setopt mastodon-instance-url "https://mastodon.social"
            mastodon-active-user "Lucius_Chen"
            mastodon-tl--show-avatars t)
    (:advice mastodon-detect-and-translate :before #'mastodon-detect-and-toggle-if-folded)))

(setup chirp
  (defun +chirp-browse-github-with-webkit ()
    "Open GitHub links with WebKit in the current Chirp buffer."
    (setq-local browse-url-handlers
                (cons '("\\`https://github\\.com/" . xwidget-webkit-browse-url)
                      browse-url-handlers)))

  (defun +chirp-share-to-telega ()
    "Start telega if needed and append the current post's URL to a chat draft."
    (interactive)
    (let ((url (or (car (chirp-tweet-candidate-urls (chirp-actions--tweet-at-point)))
                   (user-error "No post URL at point"))))
      (telega t)
      (cl-labels ((share ()
                    (with-current-buffer (call-interactively #'telega-chat-with)
                      (goto-char (point-max))
                      (telega-chatbuf-input-insert
                       (if (string-empty-p (telega-chatbuf-input-string))
                           url
                         (concat "\n" url)))))
                  (ready ()
                    (remove-hook 'telega-chats-fetched-hook #'ready)
                    (run-at-time 0 nil #'share)))
        (if (telega-chats-list)
            (share)
          (add-hook 'telega-chats-fetched-hook #'ready)))))

  (:with-feature telega
    (:when-loaded
      (add-to-list 'telega-browse-url-alist
                   '(chirp-url-target . chirp-open-url))))
  (:when-loaded
    (setopt chirp-auto-translate-except '("zh" "en"))
    (add-hook 'chirp-view-mode-hook #'+chirp-browse-github-with-webkit)
    (chirp-notifications-mode 1)
    (transient-append-suffix 'chirp-dispatch "y"
      '("T" "Share to telega" +chirp-share-to-telega
        :inapt-if (lambda () (not (chirp-actions--tweet-entry-p)))))))
(provide 'init-social)
;;; init-social.el ends here
