;;; test.el --- Testing routines for telega  -*- lexical-binding:t -*-

(require 'telega)

(require 'telega-completions)


;; Setup
(setq telega-language "en")
(telega-i18n-init)

(telega--init-vars)
(telega--info-update
 `(:@type "supergroup" :id 11110 :usernames (:@type "usernames" :active_usernames ["noname"] :editable_username "noname")
          :status (:@type "chatMemberStatusAdministrator")))
(telega--info-update
 `(:@type "user" :id 22220 :first_name "Vasya" :last_name "Pupkin"
          :usernames (:@type "usernames" :active_usernames ["vpupkin"]
                             :editable_username "vpupkin")
          :phone_number "71112233" :status (:@type "userStatusOnline" :expires 1527776835)
          :is_contact t
          :is_mutual_contact t
          :is_verified nil
          :have_access t :type (:@type "userTypeRegular") :language_code ""))

(telega--info-update
 `(:@type "user" :id 22221 :first_name "Petya" :last_name "Siskin"
          :phone_number "71112234" :status (:@type "userStatusOnline" :expires 1527776836)
          :is_contact t
          :is_mutual_contact t
          :is_verified nil
          :have_access t :type (:@type "userTypeRegular") :language_code ""))
(telega--info-update
 '(:@type "supergroup" :id 1263892563
          :username (:@type "usernames" :active_usernames ["PremiumSignalsForward"] :editable_username "PremiumSignalsForward") :date 1523303192 :status (:@type "chatMemberStatusLeft") :member_count 54837 :anyone_can_invite nil :sign_messages nil :is_channel t :is_verified nil))

(setq telega--filtered-chats
      `((:@type "chat"
                :id 1111
                :type
                (:@type "chatTypeSupergroup"
                        :supergroup_id 11110 :is_channel t)
                :title "test channel1"
                :positions [(:@type "chatPosition" :list (:@type "chatListMain") :order "22" :is_pinned t)]
                :unread_count 25
                :unread_mention_count 0
                :is_pinned nil
                :notification_settings
                (:@type "notificationSettings"
                        :mute_for 623207729
                        :sound "" :show_preview nil)
                :last_message (:@type "message" :id 44444 :sender_user_id 2220 :chat_id 1111 :is_outgoing nil :can_be_edited nil :can_be_forwarded t :is_channel_post nil :contains_unread_mention nil :date 1531136430 :edit_date 0 :ttl 0 :ttl_expires_in 0.0 :via_bot_user_id 0 :author_signature "" :views 0 :media_album_id "0" :content (:@type "messageText" :text (:@type "formattedText" :text "Синтезатор как максимум" :entities [])))
                )
        (:@type "chat"
                :id 22222
                :type
                (:@type "chatTypePrivate"
                        :user_id 22220 :is_channel t)
                :title "test channel1"
                :positions [(:@type "chatPosition" :list (:@type "chatListMain") :order "11" :is_pinned t)]
                :unread_count 25
                :unread_mention_count 0
                :is_pinned nil
                :notification_settings
                (:@type "notificationSettings"
                        :mute_for 623207729
                        :sound "" :show_preview nil)
                :last_message (:@type "message" :id 44442 :sender_user_id 3330 :chat_id 22222 :is_outgoing nil :can_be_edited nil :can_be_forwarded t :is_channel_post nil :contains_unread_mention nil :date 1531136430 :edit_date 0 :ttl 0 :ttl_expires_in 0.0 :via_bot_user_id 0 :author_signature "" :views 0 :media_album_id "0" :content (:@type "messageText" :text (:@type "formattedText" :text "Синтезатор как максимум" :entities [])))
                )
        
        ;; TODO: add more chats
        (:@type "chat" :id -1001263892563 :type (:@type "chatTypeSupergroup" :supergroup_id 1263892563 :is_channel t) :title "Premium Signals Forward" :photo (:@type "chatPhoto" :small (:@type "file" :id 2213 :size 0 :expected_size 0 :local (:@type "localFile" :path "" :can_be_downloaded t :can_be_deleted nil :is_downloading_active nil :is_downloading_completed nil :downloaded_prefix_size 0 :downloaded_size 0) :remote (:@type "remoteFile" :id "AQADAQATkvwKMAAEDMzuE4el7_5oeAEAAQI" :is_uploading_active nil :is_uploading_completed t :uploaded_size 0)) :big (:@type "file" :id 2214 :size 0 :expected_size 0 :local (:@type "localFile" :path "" :can_be_downloaded t :can_be_deleted nil :is_downloading_active nil :is_downloading_completed nil :downloaded_prefix_size 0 :downloaded_size 0) :remote (:@type "remoteFile" :id "AQADAQATkvwKMAAEandjHTisoJpqeAEAAQI" :is_uploading_active nil :is_uploading_completed t :uploaded_size 0))) :positions []
 :is_marked_as_unread nil :is_sponsored nil :can_be_reported t :default_disable_notification nil :unread_count 0 :last_read_inbox_message_id 0 :last_read_outbox_message_id 2251799812636672 :unread_mention_count 0 :notification_settings (:@type "chatNotificationSettings" :use_default_mute_for t :mute_for 0 :use_default_sound t :sound "" :use_default_show_preview t :show_preview nil) :reply_markup_message_id 0 :last_message (:@type "message" :id 599785472 :sender_user_id 0 :chat_id -1001263892563 :is_outgoing nil :can_be_edited nil :can_be_forwarded t :is_channel_post t :contains_unread_mention nil :date 1547562092 :edit_date 0 :ttl 0 :ttl_expires_in 0.0 :via_bot_user_id 0 :author_signature "" :views 26731 :media_album_id "0" :content (:@type "messageText" :text (:@type "formattedText" :text "Buy GTO between 755-765 satoshi.

Breaking out resistance risk level medium. 

Targets 9%,18%,27%,40%.

Have Stoploss 690 Satoshi." :entities []))))
        ))
(dolist (chat telega--filtered-chats)
  (puthash (plist-get chat :id) chat telega--chats))

(setq telega-tdlib--folder-name-alist
      '(("Emacs" :@type "chatFolderInfo" :id 2
         :name (:@type "chatFolderName" :text (:@type "formattedText" :text "Emacs" :entities []))
         :icon (list :@type "chatFolderIcon" :name ""))
        ("😹😹😹" :@type "chatFolderInfo" :id 3
         :name (:@type "chatFolderName" :text (:@type "formattedText" :text #("������������������" 0 2 (telega-emoji-p t telega-display "😹") 2 4 (telega-emoji-p t telega-display "😹") 4 6 (telega-emoji-p t telega-display "😹")) :entities []) :animate_custom_emoji t)
         :icon (list :@type "chatFolderIcon" :name ""))))


;; Tests
(ert-deftest telega-emacs-setup ()
  "Test emacs is suitable to run telega."
  (should (telega-test-env 'quiet)))

(ert-deftest telega-info ()
  "Test info related functionality."
  (let ((user1 (telega-user-get 22220))
        (user2 (telega-user-get 22221)))
    (should (string= (telega-user-title user1 'full-name) "Vasya Pupkin"))
    (should (string= (telega-user-title user1 'first-name) "Vasya"))
    (should (string= (telega-user-title user1 'last-name) "Pupkin"))
    (should (string= (telega-user-title user1 'username) "@vpupkin"))

    ;; If no username is specified, `telega-user-title' must return nil
    (should (eq (telega-user-title user2 'username) nil))
  ))

(ert-deftest telega-avatar-text ()
  "Test textual avatars keep full text in TTY and match `:telega-width' in GUI."
  (let* ((user (telega-user-get 22220))
         (cjk-user (plist-put (copy-sequence user) :first_name "陈")))
    (should (string= (telega-avatar-text-simple user 4) "(V) "))
    (should (string= (telega-avatar-text-simple cjk-user 4) "(陈)"))
    (should (= (string-width (telega-avatar-text-composed user 4)) 4))
    (let ((telega-use-images nil)
          (telega-avatar-text-function #'telega-avatar-text-simple))
      (should (equal (plist-get (cdr (telega-avatar--create-image user nil 1)) :telega-text)
                     '("(V)")))
      (should (equal (plist-get (cdr (telega-avatar--create-image cjk-user nil 2)) :telega-text)
                     '("(陈)" "\u00A0\u00A0\u00A0\u00A0"))))
    (let ((telega-use-images nil)
          (telega-avatar-text-function #'telega-avatar-text-composed))
      (should (= (length (car (plist-get (cdr (telega-avatar--create-image user nil 1))
                                         :telega-text)))
                 2)))
    (let ((telega-use-images nil)
          (telega-avatar-text-function (lambda (&rest _args) "")))
      (should (equal (plist-get (cdr (telega-avatar--create-image user nil 2)) :telega-text)
                     '("" "\u00A0\u00A0"))))
    (let ((telega-use-images t)
          (telega-avatar-text-function #'telega-avatar-text-simple))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'telega-x-frame) (lambda () nil))
                ((symbol-function 'telega-color-name-as-hex-2digits) (lambda (_c) "#000000"))
                ((symbol-function 'telega-chars-xheight) (lambda (n) (* n 16)))
                ((symbol-function 'telega-chars-xwidth) (lambda (n) (* n 8))))
        (let ((img1 (telega-avatar--create-image user nil 1))
              (cjk1 (telega-avatar--create-image cjk-user nil 1)))
          (should (string= (telega-ins--as-string (telega-ins--image img1)) "(V"))
          (should (string= (telega-ins--as-string (telega-ins--image cjk1)) "( "))
          (let ((telega-use-images nil))
            (should (string= (telega-ins--as-string (telega-ins--image img1)) "(V)"))))
        (let ((telega-avatar-text-function #'telega-avatar-text-composed))
          (cl-letf (((symbol-function 'telega-chars-xheight) #'identity)
                    ((symbol-function 'telega-chars-xwidth) #'identity))
            (should (= (string-width
                        (telega-ins--as-string
                         (telega-ins--image (telega-avatar--create-image cjk-user nil 1))))
                       1))))))))

(ert-deftest telega-filters ()
  "Test `telega-filter' functionality."
  (should (null (telega-chat-match-p 10 '(not all))))
  ;; NOTE: one chat (id=-1001263892563) has "0" order
  (should (= (length (telega-filter-chats (telega-chats-list) '(main)))
             (1- (length (telega-chats-list)))))
  (should (telega-chat-match-p 10 '(not or)))
  (should (telega-chat-match-p (car telega--filtered-chats) '(type channel)))
  (should (telega-chat-match-p
           (car telega--filtered-chats) '(all (type channel) (name "chan"))))
  (should-not
   (telega-chat-match-p
    (car telega--filtered-chats) '(name "notmatching")))

  ;; Test for `telega-filter-active-tdlib-chat-list'
  (should (equal (telega-filter-active-tdlib-chat-list)
                 '(:@type "chatListMain")))
  (let* ((telega--filters '(((chat-list "😹😹😹")) (main))))
    (should (equal (telega-filter-active-tdlib-chat-list)
                   '(:@type "chatListFolder" :chat_folder_id 3))))

  ;; TODO: add more filter tests
  )

(ert-deftest telega-desurrogate ()
  "Tests for `telega--desurrogate-apply'"
  (let ((tests '((#("\uD83D\uDC7B test"
                    0 2 (telega-display "👻")) . "👻 test")
                (#("test \uD83D\uDC41\uD83D\uDDE8"
                   5 7 (telega-display "👁")
                   7 9 (telega-display "🗨")) . "test 👁🗨")
                (#("test \uD83D\uDC41mid\uD83D\uDDE8ending"
                   5 7 (telega-display "👁")
                   10 12 (telega-display "🗨")) . "test 👁mid🗨ending")
                )))
    (dolist (ts tests)
      (should (string= (telega--desurrogate-apply (car ts)) (cdr ts))))
    ))

(ert-deftest telega-server-json-parsing ()
  "Test json->plist converter."
  )

(ert-deftest telega-formatting ()
  "Test some formatting related functions."
  (should (string= (telega-escape-underscores "www.ru/here_url\n_lala_")
                   "www.ru/here\\_url\n_lala_"))
  (should (string= (telega-escape-underscores " _lala_ www.ru/here_url www.me/lala_url")
                   " _lala_ www.ru/here\\_url www.me/lala\\_url"))
  (should (string= (telega-escape-underscores " _lala_ https://ya.ru/here_url")
                   " _lala_ https://ya.ru/here\\_url"))
  (should (string= (telega-escape-underscores "www.org/me_here _lala_ https://ya.ru/here_url http://www.ru/menounder")
                   "www.org/me\\_here _lala_ https://ya.ru/here\\_url http://www.ru/menounder"))

  (should (string= (telega-escape-underscores "@mention_starting_line here_notescaped_")
                   "@mention\\_starting\\_line here_notescaped_"))
  (should (string= (telega-escape-underscores "Mention in_the_ @middle_of sentence")
                   "Mention in_the_ @middle\\_of sentence"))
  )

(ert-deftest telega-waveform ()
  "Test info related functionality."
  (should (equal (telega-vvnote--waveform-decode "pCiWiiGllEKIGOOYdBAipCCzlEqOKdCYAekApB5YBoxBQFkNIAQMKYAMMAYAA4ABGAAJAANAAQkABcABQAEA" 'raw)
                 '(20 16 20 9 13 2 17 1 20 22 10 4 5 2 0 24 28 14 12 7 8 4 1 2 20 16 16 11 7 5 2 10 17 24 20 29 1 6 0 1 29 4 0 10 8 7 18 24 0 26 6 4 2 16 2 25 1 20 16 0 8 3 1 9 16 0 6 3 0 1 16 0 0 14 0 0 2 6 0 0 1 4 0 0 6 16 0 1 1 4 0 0 11 16 0 1 8 0 0 16 0)))
  (should (equal (telega-vvnote--waveform-decode "AQQAgDjruQZjZM7BttxqjqV0AgghhAAAAMAc5aCcETrGGmPPJSQAAAAMIUIAwqQGn3OOhABCAAEMEQIAQoQA" 'raw)
                 '(0 4 2 0 1 0 1 24 29 14 28 16 12 24 27 4 25 27 0 27 13 23 3 10 17 26 18 23 8 0 16 8 4 6 2 0 0 0 0 0 24 0 14 14 11 8 4 28 2 4 29 12 12 6 19 3 25 28 18 18 8 0 0 0 0 0 6 2 2 16 16 0 24 10 18 0 13 7 27 19 17 26 2 0 0 16 16 0 0 4 6 1 2 0 16 0 8 10 2 0 0)))

  ;; Test encoder
  (let ((wv-b64 "7P/////fU/T//9sNMYYQY4whhBhjiFH+/x/IDz4CHcAAAAAgAAAAAKCC/8H34IIDAAAAAPAB+AAcACYAAwAA"))
    (should (string= wv-b64 (telega-vvnote--waveform-encode
                             (telega-vvnote--waveform-decode wv-b64 'raw)))))
  )

(ert-deftest telega-internationalization ()
  "Test i18n code."
  (should (equal (telega-i18n "lng_polls_votes_count" :count 102)
                 "102 votes"))
  (should (equal (telega-i18n "lng_action_user_joined" :from #("'S'Т'А'N'&'S'L'А'\\/' \"Р\"Е\"Т\"R\"О\"\\/\"" 0 35 (face bold)))
                 #("'S'Т'А'N'&'S'L'А'\\/' \"Р\"Е\"Т\"R\"О\"\\/\" joined the group" 0 35 (face bold))))

  (should (equal (telega-i18n "telega_last_entry")
                 "Last i18n Entry"))
  )

(ert-deftest telega-utils ()
  "Test util code for telega."
  (should (equal (telega-puny-decode-url "https://xn----8sbis2aqlf5f.xn--p1ai/lalabum")
                 "https://ит-гранты.рф/lalabum"))
  (should (equal (telega-puny-decode-url "test.domain.ru##[title~=\\[NSP\\]]:nth-ancestor(6)")
                 "test.domain.ru##[title~=\\[NSP\\]]:nth-ancestor(6)"))
  )

(ert-deftest telega-rich-message-links ()
  "Rich-text links keep their targets inside message buttons."
  (let ((msg '(:@type "message" :chat_id -123 :id 456))
        opened-url)
    (cl-letf (((symbol-function 'telega-browse-url)
               (lambda (url &rest _) (setq opened-url url))))
      (dolist (type '("richTextUrl" "richTextReferenceLink"))
        (with-temp-buffer
          (telega-button--insert 'telega-msg msg
            :inserter
            (lambda (_msg)
              (telega-rich-text--ins-rt
               `(:@type ,type :url "https://example.com"
                 :text (:@type "richTextPlain" :text "Open")))))
          (let ((button (button-at (point-min))))
            (should (eq (button-get button :value) msg))
            (setq opened-url nil)
            (button-activate button)
            (should (equal opened-url "https://example.com"))))))))

(ert-deftest telega-rich-message-button-row-callbacks ()
  "Buttons after a footer keep their full labels and message callbacks."
  (let* ((telega-use-images nil)
         (msg '(:@type "message" :chat_id -123 :id 456))
         (row '(:@type "pageBlockButtonRow"
                :buttons
                [(:@type "inlineButton"
                  :text (:@type "richTexts"
                          :texts [(:@type "richTextPlain" :text "First")
                                  (:@type "richTextPlain" :text "Button")])
                  :type (:@type "inlineKeyboardButtonTypeCallback" :data "Zmlyc3Q="))
                 (:@type "inlineButton"
                  :text (:@type "richTextPlain" :text "Second")
                  :style (:@type "buttonStyleLink")
                  :type (:@type "inlineKeyboardButtonTypeCallback" :data "c2Vjb25k"))
                 (:@type "inlineButton"
                  :text (:@type "richTextPlain" :text "Disabled")
                  :type (:@type "inlineKeyboardButtonTypeDisabled"))]))
         calls)
    (cl-letf (((symbol-function 'telega--getCallbackQueryAnswer)
               (lambda (message payload &rest _)
                 (push (list message payload) calls))))
      ;; The same message context must also reach nested rows.
      (dolist (block (list row (list :@type "pageBlockBlockQuote"
                                    :blocks (vector row))))
        (with-temp-buffer
          (telega-ins--rich-message
           (list :@type "richMessage" :is_full t
                 :blocks (vector (list :@type "pageBlockFooter"
                                       :footer (list :@type "richTextPlain"
                                                     :text (make-string 100 ?x)))
                                 block
                                 '(:@type "pageBlockParagraph"
                                   :text (:@type "richTextPlain" :text "After"))))
           msg)
          (should (string-match-p "x\n+.*FirstButton" (buffer-string)))
          (should (string-suffix-p "\nAfter\n" (buffer-string)))
          (goto-char (point-min))
          (dolist (expected '(("FirstButton" . "Zmlyc3Q=") ("Second" . "c2Vjb25k")))
            (search-forward (car expected))
            (button-activate (button-at (1- (point))))
            (should (equal (pop calls)
                           (list msg (list :@type "callbackQueryPayloadData"
                                           :data (cdr expected))))))
          (search-forward "Disabled")
          (button-activate (button-at (1- (point))))
          (should-not calls))))))

(ert-deftest telega-keyboard-button-rich-labels ()
  "Rich and ordinary keyboard labels preserve URL actions and hints."
  (let ((telega-use-images nil)
        opened-url)
    (cl-letf (((symbol-function 'telega-browse-url)
               (lambda (url &rest _) (setq opened-url url))))
      (dolist (type '("inlineButton" "inlineKeyboardButton"))
        (with-temp-buffer
          (telega-ins--keyboard-button
              (list :@type type
                    :text (if (equal type "inlineButton")
                              '(:@type "richTextPlain" :text "Open")
                            "Open")
                    :type '(:@type "inlineKeyboardButtonTypeUrl"
                            :url "https://example.com"))
              nil)
          (let ((button (button-at (point-min))))
            (should (string-match-p "Open" (button-label button)))
            (should (equal (button-get button 'help-echo) "https://example.com"))
            (setq opened-url nil)
            (button-activate button)
            (should (equal opened-url "https://example.com"))))))))

(ert-deftest telega-rich-message-spoilers ()
  "Spoilers in paragraphs and tables reveal before following nested links."
  (let* ((msg '(:@type "message" :chat_id -123 :id 456))
         (spoiler '(:@type "richTextSpoiler"
                    :text (:@type "richTexts"
                            :texts [(:@type "richTextUrl" :url "https://example.com"
                                     :text (:@type "richTextPlain" :text "Secret"))
                                    (:@type "richTextPlain" :text " tail")])))
         opened-url)
    (cl-letf (((symbol-function 'telega-msg-redisplay) #'ignore)
              ((symbol-function 'telega-browse-url)
               (lambda (url &rest _) (setq opened-url url))))
      (dolist (block (list (list :@type "pageBlockParagraph" :text spoiler)
                          (list :@type "pageBlockTable" :is_bordered t
                                :cells (vector (vector (list :text spoiler
                                                             :colspan 1 :rowspan 1))))))
        (with-temp-buffer
          (cl-labels ((render ()
                        (let ((inhibit-read-only t)
                              (telega-msg--current msg))
                          (erase-buffer)
                          (telega-button--insert 'telega-msg msg
                            :inserter (lambda (_msg)
                                        (telega-rich-text--ins-pb block msg)))
                          (goto-char (point-min)))))
            (setq opened-url nil)
            (render)
            (should-not (string-match-p "Secret" (buffer-string)))
            (let ((pos (text-property-any (point-min) (point-max)
                                          :action #'telega-msg-text-spoiler-toggle)))
              (should pos)
              (button-activate (button-at pos)))
            (should (plist-get msg :telega-text-spoiler-removed))
            (should-not opened-url)
            (render)
            (search-forward "Secret")
            (button-activate (button-at (1- (point))))
            (should (equal opened-url "https://example.com"))
            (search-forward "tail")
            (button-activate (button-at (1- (point))))
            (should-not (plist-get msg :telega-text-spoiler-removed))
            (render)
            (should-not (string-match-p "Secret" (buffer-string)))))))))

(ert-deftest telega-rich-message-table-alignment ()
  "Table columns align inside message and quote prefixes."
  (let ((table
         (list :@type "pageBlockTable" :is_bordered t
               :cells (cl-map 'vector
                        (lambda (row)
                          (cl-map 'vector
                            (lambda (text)
                              (list :text (list :@type "richTextPlain" :text text)
                                    :colspan 1 :rowspan 1))
                            row))
                        '(("中文" "Long value 🙂 ❤️") ("" "X\nY")
                          ("Emoji" "👩‍💻 🇨🇳"))))))
    (dolist (block (list table (list :@type "pageBlockBlockQuote"
                                   :blocks (vector table))))
      (with-temp-buffer
        (telega-ins--line-wrap-prefix "    "
          (telega-ins "Before")
          (telega-rich-text--ins-pb block)
          (telega-rich-text--ins-pb
           '(:@type "pageBlockParagraph"
             :text (:@type "richTextPlain" :text "After"))))
        (should (string-prefix-p "Before\n" (buffer-string)))
        (should (string-suffix-p "\nAfter\n" (buffer-string)))
        (save-window-excursion
          (set-window-buffer (selected-window) (current-buffer))
          (let (expected)
            (dolist (text '("Long value" "X" "👩‍💻"))
              (goto-char (point-min))
              (let* ((start (- (search-forward text) (length text)))
                     (column (car (window-text-pixel-size
                                   nil (line-beginning-position) start))))
                (if expected
                    (should (= column expected))
                  (setq expected column))))
            (should expected)))))))

(ert-deftest telega-keyboard-button-row-height ()
  "Rich and ordinary button rows share their tallest label's height."
  (let ((telega-use-images t)
        (telega-emoji-use-images nil)
        (row '(:@type "pageBlockButtonRow"
               :buttons [(:@type "inlineButton"
                          :text (:@type "richTextPlain" :text "取消封禁")
                          :style (:@type "buttonStyleSuccess")
                          :type (:@type "inlineKeyboardButtonTypeCallback"
                                 :data "undo"))
                         (:@type "inlineButton"
                          :text (:@type "richTextPlain" :text "✅ 好")
                          :style (:@type "buttonStylePrimary")
                          :type (:@type "inlineKeyboardButtonTypeCallback"
                                 :data "close"))]))
        (msg '(:@type "message"
               :content (:@type "messageText")
               :reply_markup
               (:@type "replyMarkupInlineKeyboard"
                :rows [[(:@type "inlineKeyboardButton" :text "取消封禁"
                         :type (:@type "inlineKeyboardButtonTypeCallback"
                                :data "undo"))
                        (:@type "inlineKeyboardButton" :text "✅ 好"
                         :type (:@type "inlineKeyboardButtonTypeCallback"
                                :data "close"))]]))))
    (cl-letf (((symbol-function 'telega-ins--image)
               (lambda (image &optional _slice-num &rest _props)
                 (let ((start (point)))
                   (telega-ins (plist-get (cdr image) :telega-text))
                   (put-text-property start (point) 'display image))))
              ((symbol-function 'telega-box-button--content-metrics)
               (lambda (content)
                 (if (string-match-p "✅" content) '(1.5 . 75) '(1 . 80)))))
      (dolist (render (list (lambda () (telega-rich-text--ins-pb row))
                            (lambda () (telega-ins--reply-markup msg))))
        (with-temp-buffer
          (funcall render)
          (goto-char (point-min))
          (dolist (label '("取消封禁" "好"))
            (search-forward label)
            (let ((left (get-text-property
                         (save-excursion (search-backward "[")) 'display))
                  (right (get-text-property
                          (save-excursion (search-forward "]") (1- (point)))
                          'display)))
              (dolist (image (list left right))
                (should (equal (plist-get (cdr image) :height)
                               (telega-ch-height 1.5)))
                (should (= (plist-get (cdr image) :ascent) 75))))))))))

(ert-deftest telega-rich-message-open-content ()
  "Opening a rich message fetches its full content only when needed."
  (let (requested)
    (cl-letf (((symbol-function 'telega--openMessageContent) #'ignore)
              ((symbol-function 'telega-msg-rich-message-show-full)
               (lambda (msg) (push msg requested))))
      (dolist (state '(nil loading t))
        (let ((msg (list :@type "message"
                         :content (list :@type "messageRichMessage"
                                        :message (list :is_full state)))))
          (setq requested nil)
          (telega-msg-open-content msg)
          (should (equal requested (unless state (list msg)))))))))

(ert-deftest telega-webpage-tdlib-1.8.66-block-fields ()
  (with-temp-buffer
    (let ((telega-webpage-strip-nl t))
      (telega-webpage--ins-pb
       '(:@type "pageBlockListItem" :label "*"
         :blocks [(:@type "pageBlockParagraph"
                   :text (:@type "richTextPlain" :text "LIST"))]))
      (telega-webpage--ins-pb
       '(:@type "pageBlockCollage"
         :blocks [(:@type "pageBlockParagraph"
                   :text (:@type "richTextPlain" :text "COLLAGE"))]))
      (telega-webpage--ins-pb
       '(:@type "pageBlockSlideshow"
         :blocks [(:@type "pageBlockParagraph"
                   :text (:@type "richTextPlain" :text "SLIDE"))]))
      (let ((rendered (buffer-substring-no-properties
                       (point-min) (point-max))))
        (dolist (expected '("LIST" "COLLAGE" "SLIDE"))
          (should (string-match-p expected rendered)))))))

(ert-deftest telega-webpage-tdlib-1.8.66-top-level-blocks ()
  (let ((telega-webpage-history nil)
        (telega-webpage-history--index 0))
    (cl-letf (((symbol-function 'cursor-face-highlight-mode) #'ignore))
      (save-window-excursion
        (unwind-protect
            (progn
              (telega-webpage--instant-view
               "https://example.com" "Example"
               '(:@type "webPageInstantView"
                 :blocks [(:@type "pageBlockParagraph"
                           :text (:@type "richTextPlain"
                                  :text "TOP-LEVEL-CONTENT"))]
                 :view_count 0 :is_full t))
              (with-current-buffer "*Telega Instant View*"
                (should (string-match-p
                         "TOP-LEVEL-CONTENT"
                         (buffer-substring-no-properties
                          (point-min) (point-max))))))
          (when-let* ((iv-buffer (get-buffer "*Telega Instant View*")))
            (kill-buffer iv-buffer)))))))

(ert-deftest telega-webpage-details-toggle ()
  (with-temp-buffer
    (telega-webpage--ins-pb
     '(:@type "pageBlockDetails" :is_open t
       :header (:@type "richTextPlain" :text "DETAILS")
       :blocks [(:@type "pageBlockParagraph"
                 :text (:@type "richTextPlain" :text "OPEN"))]))
    (let ((button (button-at (point-min))))
      (should (plist-get (button-get button :value) :is_open))
      (should (string-match-p "OPEN" (buffer-string)))

      (button-activate button)
      (setq button (button-at (point-min)))
      (should-not (plist-get (button-get button :value) :is_open))
      (should-not (string-match-p "OPEN" (buffer-string)))

      (button-activate button)
      (should (plist-get (button-get (button-at (point-min)) :value)
                         :is_open))
      (should (string-match-p "OPEN" (buffer-string))))))

(ert-deftest telega-webpage-reference-link ()
  (with-temp-buffer
    (let ((telega-webpage--anchors nil))
      (telega-webpage--ins-rt
       '(:@type "richTexts"
         :texts [(:@type "richTextReferenceLink"
                  :text (:@type "richTextPlain" :text "JUMP")
                  :reference_name "note"
                  :url "https://example.com/#note")
                 (:@type "richTextPlain" :text " ")
                 (:@type "richTextReference" :name "note"
                  :text (:@type "richTextPlain" :text "TARGET"))]))
      (let ((button (button-at (point-min)))
            (target (cdr (assoc "note" telega-webpage--anchors))))
        (should button)
        (should target)
        (button-activate button)
        (should (= (point) target))))))

(ert-deftest telega-vvnote-tdlib-1.8.66-input-file ()
  "Voice and video note attachments keep their file inside a wrapper."
  (let ((ifile '(:@type "inputFileLocal" :path "/tmp/note.mp4")))
    (should (equal ifile
                   (telega-chatbuf--input-imc-file
                    `(:@type "inputMessageVoiceNote"
                             :voice_note (:@type "inputVoiceNote"
                                                 :voice_note ,ifile
                                                 :duration 3
                                                 :waveform "AAAA")))))
    (should (equal ifile
                   (telega-chatbuf--input-imc-file
                    `(:@type "inputMessageVideoNote"
                             :video_note (:@type "inputVideoNote"
                                                 :video_note ,ifile
                                                 :duration 3
                                                 :length 240)))))))

(ert-deftest telega-vvnote-tdlib-1.8.66-one-line ()
  "Input line reads a wrapped attachment, and a draft converted into one."
  (let ((telega-use-images nil))
    (cl-flet ((one-line (imc)
                (with-temp-buffer
                  (telega-ins--input-content-one-line imc)
                  (buffer-substring-no-properties (point-min) (point-max))))
              (draft-line (draft-content)
                (with-temp-buffer
                  (telega-ins--draft-content-one-line draft-content)
                  (buffer-substring-no-properties (point-min) (point-max)))))
      (should (string-match-p
               "VoiceNote.*(3s)"
               (one-line '(:@type "inputMessageVoiceNote"
                                  :voice_note (:@type "inputVoiceNote"
                                                      :voice_note (:@type "inputFileLocal"
                                                                          :path "/tmp/note.mp4")
                                                      :duration 3
                                                      :waveform "AAAA")))))
      (should (string-match-p
               "VideoNote.*(9s)"
               (one-line '(:@type "inputMessageVideoNote"
                                  :video_note (:@type "inputVideoNote"
                                                      :video_note (:@type "inputFileLocal"
                                                                          :path "/tmp/note.mp4")
                                                      :duration 9
                                                      :length 240)))))
      ;; A draft keeps these fields flat, and is rendered by the same function
      ;; after `telega-ins--draft-content-one-line' has nested them.
      (should (string-match-p
               "VoiceNote.*(7s)"
               (draft-line '(:@type "draftMessageContentVoiceNote"
                                    :file_path "/tmp/note.mp4"
                                    :duration 7 :waveform "AAAA"))))
      (should (string-match-p
               "VideoNote.*(11s)"
               (draft-line '(:@type "draftMessageContentVideoNote"
                                    :file_path "/tmp/note.mp4"
                                    :duration 11 :length 240)))))))

(ert-deftest telega-image-slices ()
  "Fit a thumbnail to mixed-height rows and keep its source up to date."
  (skip-unless (fboundp 'buffer-text-pixel-size))
  (let ((telega-use-images t)
        (img (list 'image :data "preview" :ascent 'center
                   :telega-nslices 3 :telega-text "thumb"))
        (metrics '((16 . 12) (20 . 15) (16 . 12))))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'telega-chars-xheight) (lambda (n) (* n 16)))
              ((symbol-function 'window-font-height) (lambda (&rest _) 16))
              ((symbol-function 'telega--line-metrics)
               (lambda (line _window)
                 (should (string-prefix-p "row " (string-trim-left line)))
                 (should metrics)
                 (pop metrics))))
      (save-window-excursion
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer))
          (telega-ins--image-slices img '(pointer hand)
            (lambda (n) (telega-ins-fmt " row %d" n)))
          (goto-char (point-min))
          (let ((text (buffer-string)))
            (telega-image--align-visible (selected-window))
            (should (equal text (buffer-string)))
            (should (eq (get-text-property (point) 'pointer) 'hand))
            (should (eq (plist-get (cdr img) :ascent) 'center))
            (dolist (slice '((0 14 72) (14 20 75) (34 14 86)))
              (let ((spec (get-text-property (point) 'display)))
                (should (equal (car spec)
                               (list 'slice 0 (car slice) 1.0 (cadr slice))))
                (should (= (plist-get (cdr (cadr spec)) :ascent)
                           (nth 2 slice))))
              (forward-line 1))
            ;; No new measurement until the cached thumbnail changes.
            (telega-image--align-visible (selected-window))
            (setcdr img (plist-put (copy-sequence (cdr img)) :data "final"))
            (setq metrics '((16 . 12) (20 . 15) (16 . 12)))
            (telega-image--align-visible (selected-window))
            (let ((spec (get-text-property (point-min) 'display)))
              (should (equal (plist-get (cdr (cadr spec)) :data)
                             "final")))))))))

(ert-deftest telega-image-slices-unchanged ()
  "Keep standalone images, explicit slices and hidden avatars unchanged."
  (skip-unless (fboundp 'buffer-text-pixel-size))
  (let ((telega-use-images t)
        (img '(image :telega-nslices 2 :telega-text ("avatar" "  "))))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'telega-chars-xheight) (lambda (n) (* n 16)))
              ((symbol-function 'telega--line-metrics)
               (lambda (&rest _) (ert-fail "Unexpected measurement"))))
      (with-temp-buffer
        (telega-ins--image-slices img)
        (let ((state (get-text-property (point-min) 'telega-image-start)))
          (telega-image--align-slices (point-min) state (selected-window))
          (should (eq (cadr (get-text-property (point-min) 'display)) img)))
        (erase-buffer)
        (telega-ins--image img '(0 0 32))
        (telega-ins--image img 0 :no-display-if t)
        (should (equal (get-text-property (point-min) 'display)
                       (list '(slice 0 0 1.0 32) img)))
        (should-not (text-property-not-all (point-min) (point-max)
                                           'telega-image-start nil))))))

(ert-deftest telega-box-button-content-metrics ()
  (let (line-heights expected-remapping)
    (cl-letf (((symbol-function 'get-buffer-window)
               (lambda (&rest _args) (selected-window)))
              ((symbol-function 'telega-chars-xheight)
               (lambda (n) (* n 14)))
              ((symbol-function 'display-graphic-p)
               (lambda (&optional _display) t))
              ;; First call measures the line height H1, second call
              ;; measures H1 + line descent (the baseline probe)
              ((symbol-function 'buffer-text-pixel-size)
               (lambda (&rest _args)
                 (when expected-remapping
                   (should (equal face-remapping-alist expected-remapping)))
                 (cons 42 (pop line-heights)))))
      ;; Plain text line: height 14, descent 2 -> ascent 12
      (setq line-heights (list 14 16))
      (should (equal (telega-box-button--content-metrics "A")
                     (cons 1.0 86)))
      (setq line-heights (list 14 16))
      (should (equal (telega-box-button--content-metrics
                      (propertize "A" 'read-only t))
                     (cons 1.0 86)))
      ;; Line with emoji: height 20, descent 5 -> ascent 15
      (setq line-heights (list 20 25))
      (should (equal (telega-box-button--content-metrics (string ?A #xfe0f))
                     (cons (/ 20.0 14) 75)))
      ;; Ascent percentage must be `ceiling'ed: 18/23 = 78.26%, and
      ;; display truncates floor(78 * 23 / 100) = 17px < 18px, placing
      ;; the bracket 1px too low; 79% restores exact 18px
      (setq line-heights (list 23 28))
      (should (equal (telega-box-button--content-metrics (string ?A #xfe0f))
                     (cons (/ 23.0 14) 79)))
      ;; Text scaling is buffer-local and must carry into the work buffer.
      (with-temp-buffer
        (face-remap-add-relative 'default :height 1.5)
        (setq expected-remapping face-remapping-alist
              line-heights (list 21 24))
        (should (equal (telega-box-button--content-metrics "A")
                       (cons 1.5 86)))))))

(ert-deftest telega-box-button-content-height-inserter ()
  (let ((telega-use-images t)
        (measurements 0)
        measured-content)
    (cl-letf (((symbol-function 'telega-ins--image)
               (lambda (image &optional _slice-num &rest _props)
                 (let ((start (point)))
                   (telega-ins
                    (plist-get (cdr image) :telega-text))
                   (put-text-property start (point) 'display image))))
              ((symbol-function 'telega-box-button--content-metrics)
               (lambda (content)
                 (cl-incf measurements)
                 (setq measured-content content)
                 '(2 . 80))))
      (with-temp-buffer
        (telega-ins "prefix ")
        (let ((button-start (point)))
          (telega-ins--with-style (telega-box-button-style 'reaction)
            (telega-ins "x"))
          (let ((left (get-text-property button-start 'display))
                (right (get-text-property (1- (point-max)) 'display)))
            (dolist (image (list left right))
              (should (equal (plist-get (cdr image) :height)
                             (telega-ch-height 2)))
              (should (= (plist-get (cdr image) :ascent) 80)))))
        (should (= measurements 1))
        (should (equal (substring-no-properties measured-content)
                       "prefix x"))
        (should (memq 'telega-reaction
                      (get-text-property 7 'face measured-content))))
      (setq measurements 0)
      (with-temp-buffer
        (telega-ins--with-style (telega-box-button-style 'reaction)
          (telega-ins "first\nsecond"))
        (should (zerop measurements))))))

(ert-deftest telega-box-button-bracket-metrics ()
  (cl-letf (((symbol-function 'telega-chars-xwidth)
             (lambda (n) (* n 10)))
            ((symbol-function 'telega-chars-xheight)
             (lambda (n) (ceiling (* n 16))))
            ((symbol-function 'telega-emoji--image-cache-get)
             (lambda (&rest _args) nil))
            ((symbol-function 'telega-emoji--image-cache-put)
             (lambda (_key _scale image) image)))
    (dolist (style '(default reaction telega-ui keyboard-default))
      (let* ((image (telega-box-button--bracket-image
                     (telega-box-button-style style)
                     :left-bracket nil '(1.5 . 80)))
             (scaled (not (eq style 'default))))
        (should (equal (plist-get (cdr image) :height)
                       (telega-ch-height (if scaled 1.5 1))))
        (should (equal (plist-get (cdr image) :ascent)
                       (if scaled 80 'center)))
        (should (string-match-p
                 "<svg width=\"[^\"]+\" height=\"16\""
                 (plist-get (cdr image) :data)))))))

(ert-deftest telega-community-service-messages ()
  (let ((telega--communities-alist
         '((42 . (:@type "community" :id 42 :name "Emacs"))))
        from-chat-p)
    (cl-letf (((symbol-function 'telega-msg-sender)
               (lambda (_msg) (if from-chat-p 'chat 'sender)))
              ((symbol-function 'telega-msg-chat)
               (lambda (&rest _args) 'chat))
              ((symbol-function 'telega-msg-sender-title--special)
               (lambda (_sender &rest _args) "Alice")))
      (dolist (case
               '((messageChatJoinFromCommunity 42 nil nil
                  "Alice joined the group via the Emacs community")
                 (messageChatJoinFromCommunity 43 nil nil
                  "Alice joined the group via a community")
                 (messageChatAddedToCommunity 42 nil nil
                  "Alice added this group to the Emacs community.")
                 (messageChatAddedToCommunity 43 t t
                  "This channel was added to a community.")
                 (messageChatRemovedFromCommunity nil nil nil
                  "Alice removed this group from the community.")
                 (messageChatRemovedFromCommunity nil t nil
                  "This chat was removed from the community.")))
        (setq from-chat-p (nth 2 case))
        (let ((msg `(:@type "message"
                     :is_channel_post ,(nth 3 case)
                     :content (:@type ,(symbol-name (car case))
                               :community_id ,(nth 1 case)))))
          (should (telega-msg-special-p msg))
          (with-temp-buffer
            (telega-ins--special msg)
            (should (string-match-p
                     (regexp-quote (nth 4 case))
                     (buffer-string)))))))))

(ert-deftest telega-org-formatting ()
  "Test org mode text formatting."
  (should (equal (telega-markup-org-fmt "*bold*")
                 '(:@type "formattedText" :text "bold" :entities [(:@type "textEntity" :offset 0 :length 4 :type (:@type "textEntityTypeBold"))])))
  (should (equal (telega-markup-org-fmt "prefix *bold* here ~code~ trailing")
                 '(:@type "formattedText" :text "prefix bold here code trailing" :entities [(:@type "textEntity" :offset 7 :length 4 :type (:@type "textEntityTypeBold")) (:@type "textEntity" :offset 17 :length 4 :type (:@type "textEntityTypeCode"))])))
  (should (equal (telega-markup-org-fmt "*that's* a ||spoiler|| [[https://link.com][link]]")
		 '(:@type "formattedText" :text #("that's a spoiler link" 17 21 (org-link t org-emphasis t face (telega-entity-type-texturl))) :entities [(:@type "textEntity" :offset 0 :length 6 :type (:@type "textEntityTypeBold")) (:@type "textEntity" :offset 9 :length 7 :type (:@type "textEntityTypeSpoiler")) (:@type "textEntity" :offset 17 :length 4 :type (:@type "textEntityTypeTextUrl" :url #("https://link.com" 0 16 ...)))])))
  )

(ert-deftest telega-plist-del-test ()
  "Testing for `telega-plist-del'."
  (should (equal '(:test 1)
                 (telega-plist-del '(:hahah 2 :test 1) :hahah)))
  (should (equal '(:not-deleted 2)
                 (telega-plist-del '(:not-deleted 2) :not-deletedXX)))
  (should (equal nil
                 (telega-plist-del '(:delete-me 1) :delete-me)))
  )

(ert-deftest telega-org-link-fmt-test ()
  (should (equal "textEntityTypeUrl"
                 (telega--tl-get (aref (plist-get (telega-markup-org--link-fmt
                                                   "[[tg://user?id=12]]")
                                                  :entities)
                                       0)
                                 :type :@type)))
  (should (equal "https://zevlg.github.io/telega.el/"
                 (telega-tl-str (telega-markup-org--link-fmt "https://zevlg.github.io/telega.el/")
                                :text)))
  )

(ert-deftest telega-inserters-old-emacs ()
  ;; NOTE: `telega-ins--text-button' has been in use of
  ;; `string-replace' that is not in emacs27
  ;; ref: https://t.me/emacs_telega/44040
  (should (equal (progn (telega-ins--box-button "test here") 'aa)
                 'aa)))


(ert-deftest telega-completions ()
  "Test shared completion helper functions."
  (should (telega-completions--username-admin-p "@@foo"))
  (should-not (telega-completions--username-admin-p "@foo"))
  (should (equal (telega-completions--username-query "@@foo") "foo"))
  (should (equal (telega-completions--username-query "@foo") "foo"))
  (let ((candidate (telega-completions--username-candidate
                    (telega-user-get 22220) "@@vp")))
    (should (equal candidate "@@vpupkin"))
    (should (eq (get-text-property 0 'telega-member candidate)
                (telega-user-get 22220))))
  (cl-letf (((symbol-function 'telega--searchHashtags)
             (lambda (query &rest args)
               (if-let* ((callback (plist-get args :callback)))
                   (funcall callback (list query (concat query "-extra")))
                 (list query (concat query "-extra"))))))
    (should (equal (telega-completions--hashtag-query "#emacs") "emacs"))
    (should (equal (telega-completions--hashtag-search "#emacs")
                   '("#emacs" "#emacs-extra")))
    (let (result)
      (telega-completions--hashtag-search
       "#telega"
       (lambda (candidates)
         (setq result candidates)))
      (should (equal result '("#telega" "#telega-extra"))))))

(ert-deftest telega-completions-external-completion-ensure ()
  "Test external completion compatibility layer."
  (should (telega-completions--ensure-external-completion))
  (should (featurep 'external-completion))
  (should (assoc 'external completion-styles-alist))
  (let ((table (external-completion-table
                'telega-test-external
                (lambda (_string _point)
                  '("i-love-you")))))
    (should (equal (external-completion--all-completions "you" table nil 3)
                   '("i-love-you")))))

(ert-deftest telega-capf-emoji-initializes-before-search ()
  "Local emoji CAPF should init emoji data before scanning for a prefix."
  (with-temp-buffer
    (setq-local telega-chatbuf--input-marker 1)
    (insert " :rocket")
    (goto-char (point-max))
    (let ((telega-emoji-alist nil)
          (telega-emoji-candidates nil)
          (telega-emoji-candidate-max-length 0)
          (init-calls 0))
      (cl-letf (((symbol-function 'telega-emoji-init)
                 (lambda ()
                   (setq init-calls (1+ init-calls)
                         telega-emoji-alist '((":rocket:" . "\xF0\x9F\x9A\x80"))
                         telega-emoji-candidates '(":rocket:")
                         telega-emoji-candidate-max-length
                         (length ":rocket:")))))
        (let ((capf (telega-capf-emoji)))
          (should (>= init-calls 1))
          (should capf)
          (should (equal (buffer-substring-no-properties
                          (nth 0 capf)
                          (nth 1 capf))
                         ":rocket"))
          (should (equal (nth 2 capf)
                         '(":rocket:"))))))))

(ert-deftest telega-capf-ignores-history-before-input ()
  "CAPFs should return nil when point precedes the chat input."
  (with-temp-buffer
    (insert " :rocket")
    (let ((history-end (point)))
      (insert "\n> ")
      (setq-local telega-chatbuf--input-marker (point-marker))
      (goto-char history-end)
      (cl-letf (((symbol-function 'telega-emoji-init) #'ignore))
        (should-not (telega-capf-emoji)))))
  (with-temp-buffer
    (insert "/help")
    (let ((history-end (point)))
      (insert "\n")
      (setq-local telega-chatbuf--input-marker (point-marker))
      (goto-char history-end)
      (should-not (telega-capf-botcmd)))))

(ert-deftest telega-supergroup-chat-id ()
  "Chat id is TDLib's ZERO_CHANNEL_ID minus the supergroup id."
  ;; Ten digit ids, where appending to \"-100\" happens to give the same answer.
  (should (= -1001234567890 (telega-chat--id-by-supergroup-id 1234567890)))
  (should (= -1009876543210 (telega-chat--id-by-supergroup-id 9876543210)))
  ;; Ids of any other length, where it does not.  Telegram issues supergroup
  ;; ids past ZERO_CHANNEL_ID's magnitude nowadays.
  (should (= -2000000000000 (telega-chat--id-by-supergroup-id 1000000000000)))
  (should (= -1000001234567 (telega-chat--id-by-supergroup-id 1234567))))

(ert-deftest telega-bot-chat-with-topics-is-forum ()
  "Bot chats with topics enabled should reuse forum topic support."
  (let* ((bot-id 90901)
         (chat-id 90902)
         (users-ht (cdr (assq 'user telega--info)))
         (bot-user `(:@type "user" :id ,bot-id
                             :first_name "Topic"
                             :last_name "Bot"
                             :type (:@type "userTypeBot" :has_topics t)))
         (bot-chat `(:@type "chat" :id ,chat-id
                             :type (:@type "chatTypePrivate" :user_id ,bot-id)
                             :title "Topic Bot")))
    (unwind-protect
        (progn
          (puthash bot-id bot-user users-ht)
          (puthash chat-id bot-chat telega--chats)
          (should (telega-chat-match-p bot-chat 'is-forum)))
      (remhash bot-id users-ht)
      (remhash chat-id telega--chats))))

(ert-deftest telega-topic-ensure-returns-cached-topic ()
  "Ensuring a known topic returns the cached object, not the fresh one.
Callers keep the result and compare topics with `eq', so handing back the
argument would leave them holding an object the cache does not use."
  (let* ((chat-id -1001)
         (topic-id 7)
         (chat `(:@type "chat" :id ,chat-id))
         (make-topic
          (lambda (unread)
            `(:@type "forumTopic"
                     :info (:@type "forumTopicInfo"
                                   :chat_id ,chat-id
                                   :forum_topic_id ,topic-id)
                     :unread_count ,unread))))
    (unwind-protect
        (cl-letf (((symbol-function 'telega-chat--forum-topics-icons-fetch)
                   #'ignore))
          (let* ((cached (telega-topic--ensure (funcall make-topic 1) chat))
                 (again (telega-topic--ensure (funcall make-topic 9) chat)))
            (should (eq cached (telega-topic-get chat topic-id)))
            (should (eq again cached))
            ;; The fresh data still lands in the cached object.
            (should (= 9 (plist-get cached :unread_count)))))
      (remhash chat-id telega--chat-topics))))

(ert-deftest telega-msg-open-thread-or-topic-fetches-forum-topic ()
  "Opening a forum topic message should fetch missing topic info."
  (let* ((bot-id 90911)
         (chat-id 90912)
         (topic-id 90913)
         (msg-id 90914)
         (users-ht (cdr (assq 'user telega--info)))
         (bot-user `(:@type "user" :id ,bot-id
                             :first_name "Topic"
                             :last_name "Bot"
                             :type (:@type "userTypeBot" :has_topics t)))
         (bot-chat `(:@type "chat" :id ,chat-id
                             :type (:@type "chatTypePrivate" :user_id ,bot-id)
                             :title "Topic Bot"))
         (msg `(:@type "message" :id ,msg-id :chat_id ,chat-id
                         :topic_id (:@type "messageTopicForum"
                                           :forum_topic_id ,topic-id)))
         (forum-topic `(:@type "forumTopic"
                                :info (:@type "forumTopicInfo"
                                              :chat_id ,chat-id
                                              :forum_topic_id ,topic-id
                                              :icon (:@type "forumTopicIcon"
                                                            :color 0
                                                            :custom_emoji_id "0")
                                              :name "General"))))
    (unwind-protect
        (progn
          (puthash bot-id bot-user users-ht)
          (puthash chat-id bot-chat telega--chats)
          (cl-letf (((symbol-function 'telega--getForumTopic)
                     (lambda (chat forum-topic-id &optional _callback)
                       (should (eq chat bot-chat))
                       (should (= forum-topic-id topic-id))
                       forum-topic))
                    ((symbol-function 'telega-topic-goto)
                     (lambda (topic start-msg-id)
                       (should (eq (telega--tl-type topic) 'forumTopic))
                       (should (eq topic (telega-topic-get bot-chat topic-id)))
                       (should (= start-msg-id msg-id))
                       'topic-opened)))
            (should (eq (telega--tl-type (telega-msg-topic msg 'sync)) 'forumTopic))
            (should (eq (telega-msg-topic msg 'sync)
                        (telega-topic-get bot-chat topic-id)))
            (should (eq (telega-msg-open-thread-or-topic msg) 'topic-opened))
            (should (eq (telega--tl-type (telega-msg-topic msg)) 'forumTopic))
            (should (eq (telega-msg-topic msg)
                        (telega-topic-get bot-chat topic-id)))))
      (remhash chat-id telega--chat-topics)
      (remhash bot-id users-ht)
      (remhash chat-id telega--chats))))


(ert-deftest telega-msg-topic-sync-asserts-on-forum-topic-errors ()
  "Sync forum topic lookup should assert on internal TDLib errors."
  (let* ((bot-id 90921)
         (chat-id 90922)
         (topic-id 90923)
         (users-ht (cdr (assq 'user telega--info)))
         (bot-user `(:@type "user" :id ,bot-id
                             :first_name "Topic"
                             :last_name "Bot"
                             :type (:@type "userTypeBot" :has_topics t)))
         (bot-chat `(:@type "chat" :id ,chat-id
                             :type (:@type "chatTypePrivate" :user_id ,bot-id)
                             :title "Topic Bot"))
         (msg `(:@type "message" :id 90924 :chat_id ,chat-id
                         :topic_id (:@type "messageTopicForum"
                                           :forum_topic_id ,topic-id))))
    (unwind-protect
        (progn
          (puthash bot-id bot-user users-ht)
          (puthash chat-id bot-chat telega--chats)
          (cl-letf (((symbol-function 'telega--getForumTopic)
                     (lambda (_chat _forum-topic-id &optional _callback)
                       '(:@type "error" :code 404 :message "Not Found"))))
            (let ((debug-on-error nil))
              (should-error (telega-msg-topic msg 'sync)
                            :type 'cl-assertion-failed)
              (should-error (telega-msg-open-thread-or-topic msg)
                            :type 'cl-assertion-failed)
              (should-error (telega-msg-show-topic-info msg)
                            :type 'cl-assertion-failed))))
      (remhash chat-id telega--chat-topics)
      (remhash bot-id users-ht)
      (remhash chat-id telega--chats))))

(ert-deftest telega-chatbuf-undo-after-silent-modifications ()
  "Undo in chatbuf applies to the input after messages are inserted."
  (with-temp-buffer
    (buffer-enable-undo)
    (with-telega-buffer-modify
     (insert "messages\n>>> "))
    (should (null buffer-undo-list))
    (setq-local telega-chatbuf--input-marker (point-marker))
    (insert "hello")
    (undo-boundary)
    (delete-region telega-chatbuf--input-marker (point-max))
    (undo-boundary)
    ;; New message is inserted before the input
    (with-telega-buffer-modify
     (goto-char (point-min))
     (insert "new message\n"))
    (goto-char (point-max))
    (let ((last-command nil))
      (undo))
    (should (equal (telega-chatbuf-input-string) "hello"))))

(ert-deftest telega-chatbuf-undo-after-silent-input-change ()
  "Undo history is discarded if the input is changed silently."
  (with-temp-buffer
    (buffer-enable-undo)
    (setq-local telega-chatbuf--input-marker (point-marker))
    (insert "hello")
    (undo-boundary)
    (with-telega-buffer-modify
     (delete-region telega-chatbuf--input-marker (point-max))
     (insert "draft"))
    (should (null buffer-undo-list))))

(ert-deftest telega-chatbuf-undo-chatbuf-killed ()
  "Killing the chatbuf in `with-telega-buffer-modify' is not an error."
  (let ((chatbuf (generate-new-buffer "chatbuf")))
    (with-current-buffer chatbuf
      (setq-local telega-chatbuf--input-marker (point-marker))
      (with-telega-buffer-modify
       (kill-buffer chatbuf)))
    (should-not (buffer-live-p chatbuf))))

(ert-deftest telega-current-column-non-string-prefix ()
  "Non-string `wrap-prefix', as set by `visual-wrap-prefix-mode'."
  (with-temp-buffer
    (insert (propertize "hello" 'wrap-prefix
                        '(space :align-to (+ (2) (1 . width)))))
    (should (= (telega-current-column) 5))))

(ert-deftest telega-ins--line-wrap-prefix-non-string-prefix ()
  "Non-string `wrap-prefix', as set by `visual-wrap-prefix-mode'."
  (dolist (prefix '("> " ("* " . "  ")))
    (with-temp-buffer
      (telega-ins--line-wrap-prefix prefix
        (insert (propertize "hello" 'line-prefix "  " 'wrap-prefix
                            '(space :align-to (+ (2) (1 . width))))))
      (should (equal (get-text-property 1 'line-prefix)
                     (concat (if (consp prefix) (car prefix) prefix) "  ")))
      (should (equal (get-text-property 1 'wrap-prefix)
                     (if (consp prefix) (cdr prefix) prefix))))))

;; Local Variables:
;; no-byte-compile: t
;; End:
;;; test.el ends here
