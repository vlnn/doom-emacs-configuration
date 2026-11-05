;;; my/system/remote.el -*- lexical-binding: t; -*-

(defvar +system-tailscale-program
  (or (executable-find "tailscale")
      "/Applications/Tailscale.app/Contents/MacOS/Tailscale"))

(defvar +system--ssh-target-history nil)

(defun +system--tailscale-status ()
  (with-temp-buffer
    (call-process +system-tailscale-program nil t nil "status" "--json")
    (goto-char (point-min))
    (json-parse-buffer :object-type 'alist)))

(defun +system--tailscale-peer-host (peer)
  (and (eq (alist-get 'Online peer) t)
       (string-remove-suffix "." (alist-get 'DNSName peer))))

(defun +system--tailscale-hosts ()
  (when (file-executable-p +system-tailscale-program)
    (ignore-errors
      (seq-keep (lambda (entry) (+system--tailscale-peer-host (cdr entry)))
                (alist-get 'Peer (+system--tailscale-status))))))

(defun +system--ssh-config-hosts ()
  (seq-remove (lambda (host) (string-match-p "[*?]" host))
              (mapcar #'cadr (tramp-parse-sconfig "~/.ssh/config"))))

(defun +system--known-hosts ()
  (mapcar #'cadr (tramp-parse-shosts "~/.ssh/known_hosts")))

(defun +system--connections ()
  (tramp-parse-connection-properties "ssh"))

(defun +system--ssh-hosts ()
  (seq-uniq (delq nil (append (+system--ssh-config-hosts)
                              (+system--known-hosts)
                              (mapcar #'cadr (+system--connections))
                              (+system--tailscale-hosts)))))

(defun +system--history-user (host history)
  (let ((re (format "\\`/ssh:\\([^@:/]+\\)@%s:" (regexp-quote host))))
    (seq-some (lambda (name) (and (string-match re name) (match-string 1 name)))
              history)))

(defun +system--connection-user (host connections)
  (car (seq-find (lambda (entry) (equal (cadr entry) host)) connections)))

(defun +system--ssh-target (host history connections)
  (if-let* ((user (or (+system--history-user host history)
                      (+system--connection-user host connections))))
      (format "%s@%s" user host)
    host))

(defun +system--ssh-targets ()
  (let ((connections (+system--connections)))
    (mapcar (lambda (host) (+system--ssh-target host file-name-history connections))
            (+system--ssh-hosts))))

(defun +system/find-remote-file ()
  (interactive)
  (require 'tramp)
  (let* ((target (completing-read "Host: " (+system--ssh-targets)
                                  nil nil nil '+system--ssh-target-history))
         (root (format "/ssh:%s:~/" target)))
    (find-file (read-file-name "Find remote file: " root))))

(map! :leader :desc "Find remote file" "<" #'+system/find-remote-file)
