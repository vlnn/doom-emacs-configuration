;;; test/system-test.el -*- lexical-binding: t; -*-

(ert-deftest +system--history-user/latest-user-for-host ()
  (let ((history '("/ssh:bob@gosint:/etc/hosts"
                   "/ssh:alice@gosint:/home/alice/.env"
                   "/ssh:root@gosint.tailnet.ts.net:/tmp/x"
                   "~/notes.org")))
    (ert-info ("the most recent user for the host should win")
      (should (equal "bob" (+system--history-user "gosint" history))))
    (ert-info ("a longer host name sharing the prefix should not match")
      (should-not (+system--history-user "gosint.ts" history)))
    (ert-info ("a host never visited with a user should give nil")
      (should-not (+system--history-user "nowhere" history)))))

(ert-deftest +system--ssh-target/user-from-history-then-connections ()
  (let ((history '("/ssh:bob@gosint:/etc/hosts"))
        (connections '(("alice" "gosint") (nil "bare") ("carol" "stored"))))
    (ert-info ("file history should take precedence over TRAMP's connection history")
      (should (equal "bob@gosint" (+system--ssh-target "gosint" history connections))))
    (ert-info ("TRAMP's connection history should fill in when file history has nothing")
      (should (equal "carol@stored" (+system--ssh-target "stored" history connections))))
    (ert-info ("a host with no known user should be offered bare")
      (should (equal "bare" (+system--ssh-target "bare" history connections))))))

(ert-deftest +system--tailscale-peer-host/online-peers-without-trailing-dot ()
  (ert-info ("an online peer should give its DNS name without the trailing dot")
    (should (equal "gosint.tailnet.ts.net"
                   (+system--tailscale-peer-host '((DNSName . "gosint.tailnet.ts.net.") (Online . t))))))
  (ert-info ("an offline peer should be dropped")
    (should-not (+system--tailscale-peer-host '((DNSName . "away.tailnet.ts.net.") (Online . :false))))))
