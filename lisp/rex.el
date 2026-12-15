;;; rex.el --- Rex terminals as ghostel buffers -*- lexical-binding: t -*-

;;; Commentary:

;; `rex-attach' shows a terminal that lives on a Rex server in a ghostel
;; buffer.  Rex keeps owning the program, so killing the buffer only
;; detaches.
;;
;; The server documents its own protocol:
;;   curl --unix-socket $XDG_RUNTIME_DIR/rex/server.sock http://rex/llms.txt
;;
;; Two WebSockets over the server's Unix socket: one control connection
;; for the whole Emacs (JSON calls and events), and one data connection per
;; attached block (the terminal's output, server to client only).  Typing
;; goes out as `terminal.write' calls on the control connection.
;;
;; This drives ghostel's emulator directly and so leans on its internals:
;; `ghostel--init-buffer', `ghostel--write-vt', `ghostel--set-size',
;; `ghostel--redraw', `ghostel--set-palette', the `ghostel--process'
;; variable, and advice on `ghostel--apply-palette'.  Checked against
;; ghostel 0.45.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ghostel)

(declare-function ghostel--write-vt "ghostel-module")
(declare-function ghostel--redraw "ghostel-module")

(defgroup rex nil
  "Rex terminals in Emacs."
  :group 'terminals)

(defcustom rex-socket
  (let ((server (getenv "REX_SERVER")))
    (if (and server (string-prefix-p "unix://" server))
        (substring server 7)
      (expand-file-name "rex/server.sock"
                        (or (getenv "XDG_RUNTIME_DIR") "/tmp"))))
  "Path of the Rex server's Unix socket."
  :type 'file)

(defcustom rex-timeout 5
  "Seconds to wait for the server during a synchronous call."
  :type 'number)

(defcustom rex-use-server-theme t
  "Non-nil means attached buffers use the colors the Rex server reports.
These are the terminal's foreground, background and 16 ANSI colors as
the Rex app shows them.  A color the server leaves at its built-in
value keeps the one ghostel takes from Emacs faces.  Nil means ghostel's
colors throughout."
  :type 'boolean)

(defconst rex--api-revision 31)
(defconst rex--terminal "com.superlogical.terminal")
(defconst rex--subprotocol "rex.data.terminal.v1")

;;; WebSocket client

(defun rex--wait (proc pred)
  "Run PROC's filter until PRED returns non-nil, and return that value."
  (with-timeout (rex-timeout (error "Rex server did not answer"))
    (let (value)
      (while (not (setq value (funcall pred)))
        (unless (process-live-p proc)
          (error "Rex connection closed"))
        (accept-process-output proc 0.05))
      value)))

(defun rex--ws-open (path subprotocol on-message on-close)
  "Open a WebSocket to PATH on the Rex server, speaking SUBPROTOCOL.
ON-MESSAGE is called with the process, the opcode and the payload of
each message.  ON-CLOSE is called with the process, the close status
and its reason when the server ends the connection."
  (let ((proc (condition-case nil
                  (make-network-process
                   :name (concat "rex" path) :buffer nil
                   :family 'local :service rex-socket
                   :coding 'binary :noquery t
                   :filter #'rex--ws-filter :sentinel #'rex--ws-sentinel)
                (file-error (user-error "No Rex server at %s" rex-socket))))
        (key (base64-encode-string
              (apply #'unibyte-string (cl-loop repeat 16 collect (random 256))))))
    (process-put proc 'rex-acc "")
    (process-put proc 'rex-on-message on-message)
    (process-put proc 'rex-on-close on-close)
    (process-send-string
     proc (concat "GET " path " HTTP/1.1\r\n"
                  "Host: rex\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                  "Sec-WebSocket-Key: " key "\r\n"
                  "Sec-WebSocket-Version: 13\r\n"
                  "Sec-WebSocket-Protocol: " subprotocol "\r\n\r\n"))
    (let* ((end (rex--wait proc (lambda ()
                                  (string-search "\r\n\r\n"
                                                 (process-get proc 'rex-acc)))))
           (acc (process-get proc 'rex-acc)))
      (unless (string-prefix-p "HTTP/1.1 101" acc)
        (delete-process proc)
        (error "Rex refused %s: %s" path (car (split-string acc "\r\n"))))
      (process-put proc 'rex-acc (substring acc (+ end 4)))
      (process-put proc 'rex-open t)
      (rex--ws-drain proc))
    proc))

(defun rex--ws-filter (proc chunk)
  (process-put proc 'rex-acc (concat (process-get proc 'rex-acc) chunk))
  (when (process-get proc 'rex-open)
    (rex--ws-drain proc)))

(defun rex--ws-pop (proc)
  "Take one complete frame off PROC's input as (FIN OPCODE PAYLOAD)."
  (let* ((acc (process-get proc 'rex-acc))
         (len (length acc)))
    (when (>= len 2)
      (let ((n (logand (aref acc 1) 127))
            (off 2))
        (cond ((= n 126)
               (setq off 4
                     n (and (>= len 4)
                            (logior (ash (aref acc 2) 8) (aref acc 3)))))
              ((= n 127)
               (setq off 10
                     n (and (>= len 10)
                            (cl-loop with v = 0
                                     for i from 2 to 9
                                     do (setq v (logior (ash v 8) (aref acc i)))
                                     finally return v)))))
        (when (and n (>= len (+ off n)))
          (process-put proc 'rex-acc (substring acc (+ off n)))
          (list (/= 0 (logand (aref acc 0) #x80))
                (logand (aref acc 0) 15)
                (substring acc off (+ off n))))))))

(defun rex--ws-drain (proc)
  ;; The input is trimmed before each dispatch, so a handler that waits
  ;; on this process re-enters with consistent state.
  (let (frame)
    (while (setq frame (rex--ws-pop proc))
      (pcase-let ((`(,fin ,opcode ,payload) frame))
        (pcase opcode
          (0 (process-put proc 'rex-parts
                          (cons payload (process-get proc 'rex-parts)))
             (when fin
               (let ((whole (apply #'concat
                                   (nreverse (process-get proc 'rex-parts)))))
                 (process-put proc 'rex-parts nil)
                 (rex--ws-deliver proc (process-get proc 'rex-parts-opcode)
                                  whole))))
          ((or 1 2)
           (if fin
               (rex--ws-deliver proc opcode payload)
             (process-put proc 'rex-parts (list payload))
             (process-put proc 'rex-parts-opcode opcode)))
          (8 (rex--ws-closed
              proc
              (and (>= (length payload) 2)
                   (logior (ash (aref payload 0) 8) (aref payload 1)))
              (and (> (length payload) 2) (substring payload 2))))
          (9 (rex--ws-send proc 10 payload)))))))

(defun rex--ws-deliver (proc opcode payload)
  (with-demoted-errors "rex: %S"
    (funcall (process-get proc 'rex-on-message) proc opcode payload)))

(defun rex--ws-send (proc opcode payload)
  "Send unibyte PAYLOAD to PROC as one masked frame with OPCODE."
  (when (process-live-p proc)
    (let* ((n (length payload))
           (mask (apply #'unibyte-string (cl-loop repeat 4 collect (random 256))))
           (masked (copy-sequence payload)))
      (dotimes (i n)
        (aset masked i (logxor (aref payload i) (aref mask (logand i 3)))))
      (process-send-string
       proc
       (concat (unibyte-string (logior #x80 opcode))
               (cond ((< n 126) (unibyte-string (logior #x80 n)))
                     ((< n 65536)
                      (unibyte-string (logior #x80 126) (ash n -8) (logand n 255)))
                     (t (apply #'unibyte-string (logior #x80 127)
                               (cl-loop for shift from 56 downto 0 by 8
                                        collect (logand (ash n (- shift)) 255)))))
               mask masked)))))

(defun rex--ws-closed (proc status reason)
  (unless (process-get proc 'rex-closed)
    (process-put proc 'rex-closed t)
    (when (process-live-p proc)
      (delete-process proc))
    (with-demoted-errors "rex: %S"
      (funcall (process-get proc 'rex-on-close) proc status reason))))

(defun rex--ws-sentinel (proc event)
  (unless (process-live-p proc)
    (rex--ws-closed proc nil (string-trim event))))

(defun rex--ws-close (proc)
  "End PROC from this side.  Its close handler is not called."
  (when (process-live-p proc)
    (process-put proc 'rex-closed t)
    (rex--ws-send proc 8 (unibyte-string 3 232))
    (delete-process proc)))

;;; Buffer state

(defvar-local rex--session nil)
(defvar-local rex--block nil)
(defvar-local rex--data nil
  "The block's data connection.")
(defvar-local rex--nonce nil
  "The data connection's channel nonce in decimal, set by its WELCOME.")
(defvar-local rex--acc nil
  "Stream bytes not yet consumed.")
(defvar-local rex--phase nil
  "Where the stream is: `envelope' and `snapshot' while skipping the
opening snapshot, `sync' until the opening screen is painted, then `live'.")
(defvar-local rex--queue nil
  "Stream items held back until the opening screen is painted, newest first.")
(defvar-local rex--painting nil)
(defvar-local rex--owner nil
  "The client whose size the block follows, or nil.")
(defvar-local rex--requested-size nil)
(defvar-local rex--input-rest nil
  "The start of a UTF-8 sequence cut off by a read boundary.")
(defvar-local rex--theme nil
  "The server's last `theme' message for this block.")

;;; Control connection

(defvar rex--control nil)
(defvar rex--welcome nil)
(defvar rex--client-id nil)
(defvar rex--request-id 0)
(defvar rex--pending (make-hash-table :test #'equal))
(defvar rex--attached nil
  "Sessions the control connection is attached to.")
(defvar rex--buffers (make-hash-table :test #'equal)
  "Attached buffers by block ID.")
(defvar rex--last-theme nil
  "The last `theme' message from any block that set colors.")

(defun rex--json (object)
  (encode-coding-string (json-serialize object) 'utf-8-unix t))

(defun rex--parse (bytes)
  (json-parse-string (decode-coding-string bytes 'utf-8-unix)
                     :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun rex--connect ()
  "Open the control connection unless it is already up."
  (unless (process-live-p rex--control)
    (clrhash rex--pending)
    (setq rex--welcome nil
          rex--attached nil
          rex--control (rex--ws-open "/api/control" "rex.control.v1"
                                     #'rex--control-message
                                     #'rex--control-closed))
    (rex--ws-send
     rex--control 1
     (rex--json `(:type "hello" :api_revision ,rex--api-revision
                  :client (:kind "other"
                           :platform ,(pcase system-type
                                        ('darwin "macos")
                                        ('gnu/linux "linux")
                                        ('berkeley-unix "freebsd")
                                        (_ "other"))
                           :name "rex.el" :version ,emacs-version
                           :label "emacs"))))
    (rex--wait rex--control (lambda () rex--welcome))
    (setq rex--client-id (alist-get 'id (alist-get 'client rex--welcome)))))

(defun rex--control-message (_proc opcode payload)
  (when (= opcode 1)
    (let ((msg (rex--parse payload)))
      (pcase (alist-get 'type msg)
        ("welcome" (setq rex--welcome msg))
        ("response"
         (let* ((id (alist-get 'id msg))
                (callback (gethash id rex--pending)))
           (remhash id rex--pending)
           (when callback
             (funcall callback (alist-get 'payload msg) (alist-get 'error msg)))))
        ("event" (rex--event (alist-get 'payload msg)))))))

(defun rex--control-closed (_proc _status reason)
  (message "rex: control connection closed%s"
           (if reason (format " (%s)" reason) ""))
  (dolist (buffer (hash-table-values rex--buffers))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (rex--finish "control connection closed")))))

(defun rex--event (payload)
  (when (equal (alist-get 'type payload) "session_event")
    (let* ((event (alist-get 'event (alist-get 'payload payload)))
           (data (alist-get 'payload event)))
      (when (equal (alist-get 'type event) "block_owner_changed")
        (when-let* ((buffer (gethash (alist-get 'block_id data) rex--buffers))
                    ((buffer-live-p buffer)))
          (with-current-buffer buffer
            (setq rex--owner (alist-get 'owner data))))))))

(defun rex--call (method payload &optional callback)
  "Call METHOD with PAYLOAD, a plist, on the control connection.
CALLBACK is called with the result and the error, one of them nil.
Without CALLBACK, an error is reported in the echo area."
  (let ((id (number-to-string (cl-incf rex--request-id))))
    (if (not (process-live-p rex--control))
        (when callback
          (funcall callback nil '((message . "not connected"))))
      (puthash id
               (or callback
                   (lambda (_result err)
                     (when err
                       (message "rex: %s: %s" method (alist-get 'message err)))))
               rex--pending)
      (rex--ws-send rex--control 1
                    (rex--json `(:type "request" :id ,id :method ,method
                                 ,@(and payload (list :payload payload))))))))

(defun rex--call-sync (method &optional payload)
  "Call METHOD with PAYLOAD and return its result.  Not for use in filters."
  (let (done result failure)
    (rex--call method payload
               (lambda (r e) (setq done t result r failure e)))
    (rex--wait rex--control (lambda () done))
    (when failure
      (error "Rex %s: %s" method (alist-get 'message failure)))
    result))

(defun rex--attach-session (session)
  "Attach the control connection to SESSION, which its blocks' calls need."
  (unless (member session rex--attached)
    (rex--call-sync "session.attach" (list :session_id session))
    (push session rex--attached)))

;;; Attached buffers

(defun rex--block-call (method &optional args callback)
  (rex--call (concat rex--terminal "." method)
             (list :session_id rex--session :block_id rex--block
                   :args (or args (make-hash-table)))
             callback))

(defun rex--in-buffer (fn)
  "Return FN wrapped to run in the current buffer, if it is still live."
  (let ((buffer (current-buffer)))
    (lambda (&rest args)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (apply fn args))))))

(defun rex--le (string pos bytes)
  "Read a little-endian unsigned integer of BYTES bytes at POS in STRING."
  (let ((value 0))
    (dotimes (i bytes)
      (setq value (logior value (ash (aref string (+ pos i)) (* 8 i)))))
    value))

;;;; Output

(defun rex--data-open ()
  (let* ((ticket (alist-get
                  'ticket
                  (rex--call-sync "data.connect"
                                  (list :session_id rex--session
                                        :block_id rex--block
                                        :data_ref_id "terminal"
                                        :subprotocol rex--subprotocol))))
         (proc (rex--ws-open "/api/data" rex--subprotocol
                             #'rex--data-message #'rex--data-closed)))
    (process-put proc 'rex-buffer (current-buffer))
    (setq rex--data proc
          rex--acc ""
          rex--phase 'envelope)
    (rex--ws-send proc 2 (concat (unibyte-string 1)
                                 (base64-decode-string ticket t)))))

(defun rex--data-message (proc _opcode payload)
  (let ((buffer (process-get proc 'rex-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (cond (rex--nonce (rex--stream-feed payload))
              ((and (= (length payload) 32) (= (aref payload 0) #x81))
               (setq rex--nonce (number-to-string (rex--le payload 24 8))))
              (t (rex--ws-close proc)
                 (rex--finish
                  (if (and (= (length payload) 2) (= (aref payload 0) #x82))
                      (format "data connection refused, reason %d"
                              (aref payload 1))
                    "unexpected data handshake"))))))))

(defun rex--data-closed (proc status reason)
  (let ((buffer (process-get proc 'rex-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (rex--finish (cond ((eql status 4000) "block closed")
                           ((and reason (not (string-empty-p reason))) reason)
                           (t (format "stream closed (%s)" status))))))))

(defun rex--stream-feed (bytes)
  (setq rex--acc (concat rex--acc bytes))
  (when (memq rex--phase '(envelope snapshot))
    (rex--skip-snapshot))
  (when (memq rex--phase '(sync live))
    (rex--parse-stream)))

(defun rex--skip-snapshot ()
  "Drop the opening snapshot: a 10-byte envelope, then records up to FINISH.
A record is a 16-bit tag, a 32-bit payload length, a CRC and the payload."
  (when (and (eq rex--phase 'envelope) (>= (length rex--acc) 10))
    (unless (string-prefix-p "GHOSTSNP" rex--acc)
      (error "Rex stream does not start with a snapshot"))
    (setq rex--acc (substring rex--acc 10)
          rex--phase 'snapshot))
  (when (eq rex--phase 'snapshot)
    (let ((pos 0)
          (len (length rex--acc))
          (more t))
      (while (and more (<= (+ pos 10) len))
        (let ((tag (rex--le rex--acc pos 2))
              (end (+ pos 10 (rex--le rex--acc (+ pos 2) 4))))
          (if (> end len)
              (setq more nil)
            (setq pos end)
            (when (= tag 6)
              (setq more nil
                    rex--phase 'sync)))))
      (setq rex--acc (substring rex--acc pos)))))

(defconst rex--apc "\e_rex1;")

(defun rex--parse-stream ()
  "Split the stream into terminal output and Rex's own messages.
A message is ESC _ rex1;NONCE;JSON ESC \\.  One whose nonce is not this
connection's was printed by a program and stays in the output."
  (let ((pos 0)
        (len (length rex--acc))
        (keep nil))
    (while (and (not keep) (< pos len))
      (let ((start (string-search rex--apc rex--acc pos)))
        (if (not start)
            ;; Hold back a tail that could be the start of a message.
            (let ((tail (cl-loop for n from (min (1- (length rex--apc)) (- len pos))
                                 downto 1
                                 when (eq t (compare-strings
                                             rex--acc (- len n) len
                                             rex--apc 0 n))
                                 return n
                                 finally return 0)))
              (rex--emit (substring rex--acc pos (- len tail)))
              (setq pos (- len tail)
                    keep t))
          (rex--emit (substring rex--acc pos start))
          (setq pos start)
          (let ((end (string-search "\e\\" rex--acc start)))
            (if (not end)
                (setq keep t)
              (let* ((body (substring rex--acc (+ start (length rex--apc)) end))
                     (sep (string-search ";" body)))
                (if (and sep (equal (substring body 0 sep) rex--nonce))
                    (rex--emit (rex--parse (substring body (1+ sep))))
                  (rex--emit (substring rex--acc start (+ end 2)))))
              (setq pos (+ end 2)))))))
    (setq rex--acc (substring rex--acc pos))))

(defun rex--emit (item)
  "Apply ITEM, terminal output or a Rex message, or queue it until painted."
  (unless (equal item "")
    (cond ((eq rex--phase 'live) (rex--apply item))
          ;; The first resize gives the size the opening screen is laid
          ;; out for, so it has to land before the paint.
          ((and (not rex--painting)
                (consp item)
                (equal (alist-get 'type item) "resize"))
           (rex--apply item)
           (rex--paint))
          (t (push item rex--queue)))))

(defun rex--apply (item)
  (if (stringp item)
      (rex--write item)
    (pcase (alist-get 'type item)
      ("resize"
       (setq rex--owner (alist-get 'owner item))
       (rex--set-size (alist-get 'cols item) (alist-get 'rows item)))
      ("theme"
       (setq rex--theme item)
       (when (rex--theme-colors-p item)
         (setq rex--last-theme item))
       (rex--apply-theme))
      ("child_exited"
       (message "rex: program in %s exited with %s"
                (buffer-name) (alist-get 'exit_code item))))))

(defun rex--write (bytes)
  ;; The Rex server answers terminal queries itself.  ghostel's emulator
  ;; would answer them a second time through `ghostel--process', and the
  ;; answer would be typed into the program, so it gets no process here.
  (let ((ghostel--process nil))
    (save-current-buffer
      (ghostel--write-vt ghostel--term bytes)))
  (ghostel--invalidate))

(defun rex--set-size (cols rows)
  "Make the emulator COLS by ROWS, the size the server lays output out for."
  (ghostel--set-size-with-cell-dims ghostel--term rows cols)
  ;; ghostel applies a resize at the next redraw, and what follows in
  ;; the stream is laid out for the new size, so redraw now.
  (if (get-buffer-window (current-buffer) t)
      (ghostel--redraw-now (current-buffer) t)
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (ghostel--redraw ghostel--term nil t))))

;;;; Colors

(defun rex--hex (color)
  "Return COLOR, written RRGGBB or #RRGGBB, as #rrggbb, or nil."
  (and (stringp color)
       (string-match "\\`#?\\([[:xdigit:]]\\{6\\}\\)\\'" color)
       (concat "#" (downcase (match-string 1 color)))))

(defun rex--theme-colors-p (theme)
  (or (rex--hex (alist-get 'foreground theme))
      (rex--hex (alist-get 'background theme))
      (alist-get 'palette theme)))

(defun rex--effective-theme ()
  "Return the theme the buffer shows, or nil for ghostel's own colors.
A block whose owner never set colors is at Rex's built-in colors, which
the server doesn't report.  The Rex app sets its theme on every block
it shows, so the last theme seen anywhere stands in for them."
  (when rex-use-server-theme
    (if (rex--theme-colors-p rex--theme) rex--theme rex--last-theme)))

(defun rex--apply-theme ()
  "Give the buffer the colors of `rex--effective-theme' and redraw it."
  (let* ((theme (rex--effective-theme))
         (spec (append
                (when-let* ((fg (rex--hex (alist-get 'foreground theme))))
                  (list :foreground fg))
                (when-let* ((bg (rex--hex (alist-get 'background theme))))
                  (list :background bg)))))
    ;; ghostel leaves default cells unstyled for the `default' face to
    ;; color, and remaps `default' to `ghostel-default' in its buffers.
    ;; The base of that face, unlike a relative remapping of `default',
    ;; can't be outranked by the theme's `default' colors.
    (if spec
        (face-remap-set-base 'ghostel-default spec)
      (face-remap-reset-base 'ghostel-default)))
  ;; Recomputes ghostel's palette, which `rex--theme-palette' then adjusts.
  (ghostel--apply-palette ghostel--term)
  (setq ghostel--force-next-redraw t)
  (ghostel--invalidate))

(defun rex--theme-palette (term)
  "Put the server's ANSI colors into TERM's palette.
Runs after ghostel sets the palette from Emacs faces, which it also does
on every theme change.  ghostel can only set the 16 ANSI colors, so the
server's changes to colors 16 to 255 are not applied."
  (when-let* (((and rex--block ghostel-color-palette))
              (theme (rex--effective-theme)))
    (let ((colors (vconcat (mapcar (lambda (face)
                                     (ghostel--face-hex-color face :foreground))
                                   ghostel-color-palette)))
          changed)
      (dolist (entry (alist-get 'palette theme))
        (when (string-match "\\`\\([0-9]+\\)=\\(.+\\)\\'" entry)
          (let ((index (string-to-number (match-string 1 entry)))
                (hex (rex--hex (match-string 2 entry))))
            (when (and hex (< index 16))
              (aset colors index hex)
              (setq changed t)))))
      (when changed
        (ghostel--set-palette term (apply #'concat (append colors nil)))))))

(advice-add 'ghostel--apply-palette :after #'rex--theme-palette)

(defun rex--keep-theme ()
  "Keep the block's colors when this Emacs becomes its owner.
A block takes its colors from its owner, as it does its size, and this
Emacs has none of its own, so it sets the ones the buffer shows."
  (when-let* ((theme (rex--effective-theme)))
    (rex--block-call
     "set_theme"
     (cl-loop for key in '(foreground background cursor scheme palette)
              for value = (alist-get key theme)
              when value
              append (list (intern (format ":%s" key))
                           (if (eq key 'palette) (vconcat value) value))))))

;;;; Opening screen

(defconst rex--format-args
  '(:format "vt" :max_bytes 900000
    :extra_cursor t :extra_modes t :extra_keyboard t :extra_kitty_keyboard t
    :extra_scrolling_region t :extra_style t :extra_charsets t
    :extra_tabstops t :extra_pwd t :extra_hyperlink t :extra_protection t))

(defun rex--paint ()
  "Fetch the screen as escape sequences and write it before the stream.
The snapshot that opens the stream is in an unstable libghostty format,
so the screen comes from `terminal.format' instead.  The two are not
tied to the same instant: output between them is applied twice."
  (setq rex--painting t)
  (rex--block-call "format" rex--format-args
                   (rex--in-buffer
                    (lambda (result err)
                      (rex--paint-part (alist-get 'content result)
                                       result err nil)))))

(defun rex--paint-part (text result err parts)
  (when text
    (push text parts))
  (cond (err
         (message "rex: could not read the screen: %s" (alist-get 'message err))
         (rex--go-live))
        ((and (alist-get 'id result) (not (alist-get 'eof result)))
         (rex--block-call
          "blob_read"
          (list :id (alist-get 'id result)
                :offset (apply #'+ (mapcar #'string-bytes parts))
                :max_bytes 900000)
          (rex--in-buffer
           (lambda (next err)
             (rex--paint-part (alist-get 'data next) next err parts)))))
        (t
         (rex--write (encode-coding-string
                      (apply #'concat (reverse parts)) 'utf-8-unix t))
         (rex--go-live))))

(defun rex--go-live ()
  (let ((items (nreverse rex--queue)))
    (setq rex--queue nil
          rex--painting nil
          rex--phase 'live)
    (mapc #'rex--apply items))
  (unless rex--owner
    (rex--request-size)))

;;;; Input and size

(defun rex--make-sink (buffer)
  "Return the process ghostel writes keys to for BUFFER.
ghostel sends every key with `process-send-string' to its buffer's
process, so that has to be a real process: `cat' hands the bytes back
to a filter, which forwards them to the server."
  (let ((proc (make-process :name "rex-input" :buffer nil
                            :command '("cat") :coding 'binary
                            :connection-type 'pipe :noquery t
                            :filter #'rex--sink-filter)))
    (process-put proc 'rex-buffer buffer)
    proc))

(defun rex--sink-filter (proc bytes)
  (let ((buffer (process-get proc 'rex-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (rex--input bytes)))))

(defun rex--utf8-cut (bytes)
  "Return where BYTES should be cut so that no UTF-8 sequence is split."
  (let* ((len (length bytes))
         (i (1- len))
         (floor (max 0 (- len 4))))
    (while (and (>= i floor) (= (logand (aref bytes i) #xC0) #x80))
      (cl-decf i))
    (if (and (>= i floor)
             (>= (aref bytes i) #xC0)
             (< (- len i) (cond ((>= (aref bytes i) #xF0) 4)
                                ((>= (aref bytes i) #xE0) 3)
                                (t 2))))
        i
      len)))

(defun rex--input (bytes)
  (unless (equal rex--owner rex--client-id)
    (rex--claim))
  (let* ((bytes (concat rex--input-rest bytes))
         (cut (rex--utf8-cut bytes))
         (text (decode-coding-string (substring bytes 0 cut) 'utf-8-unix)))
    (setq rex--input-rest (substring bytes cut))
    ;; `terminal.write' takes text, so bytes that are not UTF-8 can't be sent.
    (setq text (cl-remove-if (lambda (char) (>= char #x3fff80)) text))
    (unless (string-empty-p text)
      (rex--block-call "write" (list :data text)))))

(defun rex--claim ()
  "Make the block follow this Emacs's size and keep its colors.
A block follows one client, its owner.  Until something is typed here,
the buffer shows the block at the size its current owner gave it."
  (setq rex--owner rex--client-id)
  (rex--call "session.own_block"
             (list :session_id rex--session :block_ids (vector rex--block))
             (rex--in-buffer
              (lambda (_result err)
                (when err
                  (setq rex--owner nil)
                  (message "rex: could not claim the block: %s"
                           (alist-get 'message err))))))
  (setq rex--requested-size nil)
  (rex--request-size)
  (rex--keep-theme))

(defun rex--request-size ()
  "Ask the server to size the block to the windows showing this buffer."
  (when-let* ((windows (get-buffer-window-list (current-buffer) nil t))
              (size (window-adjust-process-window-size-smallest
                     ghostel--process windows)))
    (unless (equal size rex--requested-size)
      (setq rex--requested-size size)
      (rex--block-call "resize" (list :columns (max 1 (car size))
                                      :rows (max 1 (cdr size)))))))

(defun rex--window-size-change (window)
  (with-current-buffer (window-buffer window)
    (when (and rex--block
               (eq rex--phase 'live)
               (or (null rex--owner) (equal rex--owner rex--client-id)))
      (rex--request-size))))

;;;; Lifecycle

(defun rex--detach ()
  "Stop showing the block.  It keeps running on the server."
  (when rex--block
    (remhash rex--block rex--buffers)
    (when rex--data
      (rex--ws-close rex--data))
    (when (and (equal rex--owner rex--client-id)
               (process-live-p rex--control))
      (rex--call "session.disown_block"
                 (list :session_id rex--session
                       :block_ids (vector rex--block))))
    (when (process-live-p ghostel--process)
      (delete-process ghostel--process))
    (setq rex--block nil)))

(defun rex--finish (why)
  "End the buffer's terminal because of WHY."
  (when rex--block
    (message "rex: %s: %s" (buffer-name) why)
    (rex--detach)
    (if ghostel-kill-buffer-on-exit
        (kill-buffer (current-buffer))
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert (format "\n[Rex: %s]\n" why))))))

;;; Commands

(defun rex--describe-block (session block)
  "Return a one-line description of BLOCK, an alist, in SESSION, an alist."
  (let* ((id (alist-get 'block_id block))
         (fg (ignore-errors
               (alist-get 'foreground
                          (rex--call-sync
                           (concat rex--terminal ".process")
                           (list :session_id (alist-get 'session_id session)
                                 :block_id id)))))
         (program (or (alist-get 'script fg) (alist-get 'argv0 fg)
                      (alist-get 'name fg)))
         (cwd (alist-get 'cwd fg)))
    (string-join
     (delq nil (list (alist-get 'label block)
                     (and program (file-name-nondirectory program))
                     (and cwd (abbreviate-file-name cwd))
                     (alist-get 'label session)
                     (substring id -4)))
     "  ")))

(defun rex--read-block ()
  "Read a terminal block with completion and return its ID."
  (rex--connect)
  (let (candidates)
    (dolist (session (alist-get 'sessions (rex--call-sync "session.list")))
      (rex--attach-session (alist-get 'session_id session))
      (dolist (block (alist-get 'blocks
                                (rex--call-sync
                                 "session.list_blocks"
                                 (list :session_id
                                       (alist-get 'session_id session)))))
        (let ((id (alist-get 'block_id block)))
          (when (and (equal (alist-get 'creator_name block) rex--terminal)
                     (not (equal id (getenv "REX_BLOCK"))))
            (push (cons (rex--describe-block session block) id) candidates)))))
    (unless candidates
      (user-error "No other Rex terminals to attach to"))
    (setq candidates (nreverse candidates))
    (cdr (assoc (completing-read "Rex terminal: " candidates nil t)
                candidates))))

;;;###autoload
(defun rex-attach (block)
  "Show the Rex terminal BLOCK, an ID or a label, in a ghostel buffer.
The buffer follows the block at its current size until you type in it,
which makes the block follow this window's size instead.  Killing the
buffer detaches and leaves the block running."
  (interactive (list (rex--read-block)))
  (rex--connect)
  (let* ((found (car (alist-get 'results
                                (rex--call-sync
                                 "target.resolve"
                                 (list :kinds ["block"]
                                       :queries (vector block))))))
         (target (alist-get 'target found))
         (session (alist-get 'session_id target))
         (id (alist-get 'block_id target))
         (existing (and id (gethash id rex--buffers))))
    (unless (equal (alist-get 'status found) "resolved")
      (user-error "No Rex block matches %s" block))
    (when (equal id (getenv "REX_BLOCK"))
      (user-error "That block is the terminal this Emacs runs in"))
    (if (buffer-live-p existing)
        (pop-to-buffer-same-window existing)
      (let ((buffer (generate-new-buffer
                     (format "*rex: %s %s*"
                             (or (alist-get 'label target) "terminal")
                             (substring id -4)))))
        (condition-case err
            (with-current-buffer buffer
              (ghostel--load-module t)
              ;; The real size arrives with the stream's first resize.
              (ghostel--init-buffer buffer 24 80)
              (setq rex--session session
                    rex--block id
                    ghostel--process (rex--make-sink buffer))
              (setq-local ghostel-query-before-killing nil)
              (remove-hook 'window-size-change-functions
                           #'ghostel--adjust-size t)
              (add-hook 'window-size-change-functions
                        #'rex--window-size-change nil t)
              (add-hook 'kill-buffer-hook #'rex--detach nil t)
              (puthash id buffer rex--buffers)
              (rex--attach-session session)
              (rex--data-open))
          (error
           (kill-buffer buffer)
           (signal (car err) (cdr err))))
        (pop-to-buffer-same-window buffer)))))

(provide 'rex)
;;; rex.el ends here
