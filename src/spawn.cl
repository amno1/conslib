;;; spawn.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Raw async-signal-safe process spawner for multithreaded SBCL on x86-64
;;; Linux (plus a portable fallback elsewhere).  After SYS_fork, the child
;;; touches only pre-allocated flat foreign buffers in SPAWN-SPEC and invokes
;;; raw Linux syscalls before SYS_execve / SYS_exit_group, avoiding Lisp heap,
;;; safepoints, and SBCL stop-the-world GC locks.

;;; Code:

(in-package :consutils.common)


;;; Foreign spawn descriptor constants (all offsets 8-byte aligned)

(defconstant +spawn-ignore-sighup+    #x001)
(defconstant +spawn-set-priority+     #x002)
(defconstant +spawn-reset-signals+    #x004)
(defconstant +spawn-clear-umask+      #x008)
(defconstant +spawn-sh-fallback+      #x010)
(defconstant +spawn-open-devnull+     #x020)
(defconstant +spawn-open-nohup+       #x040)
(defconstant +spawn-nohup-dup-stdout+ #x080)
(defconstant +spawn-nohup-dup-stderr+ #x100)
(defconstant +spawn-setpgid+          #x200)
(defconstant +spawn-chdir+            #x400)
(defconstant +spawn-selinux-exec+     #x800)

(defconstant +spawn-pkt-fatal+        #x00000000)
(defconstant +spawn-pkt-warning+      #x40000000)
(defconstant +spawn-stage-mask+       #x0000ffff)

(defconstant +spawn-stage-dup2+        1)
(defconstant +spawn-stage-open+        2)
(defconstant +spawn-stage-sigaction+   3)
(defconstant +spawn-stage-setpriority+ 4)
(defconstant +spawn-stage-execve+      5)
(defconstant +spawn-stage-nohup-file+  6)
(defconstant +spawn-stage-devnull+     7)
(defconstant +spawn-stage-setpgid+     8)
(defconstant +spawn-stage-chdir+       9)
(defconstant +spawn-stage-sigmask+     10)
(defconstant +spawn-stage-setexeccon+  11)

(defconstant +spawn-off-flags+           0)
(defconstant +spawn-off-candidates+      8)
(defconstant +spawn-off-argv+            16)
(defconstant +spawn-off-envp+            24)
(defconstant +spawn-off-sh-path+         32)
(defconstant +spawn-off-sh-argv+         40)
(defconstant +spawn-off-chdir-path+      48)
(defconstant +spawn-off-fd-ops+          56)
(defconstant +spawn-off-fd-op-count+     64)
(defconstant +spawn-off-openat-ops+      72)
(defconstant +spawn-off-openat-count+    80)
(defconstant +spawn-off-priority+        88)
(defconstant +spawn-off-err-pipe-fd+     96)
(defconstant +spawn-off-read-pipe-fd+    104)
(defconstant +spawn-off-saved-umask+     112)
(defconstant +spawn-off-devnull-path+    120)
(defconstant +spawn-off-nohup-path1+     128)
(defconstant +spawn-off-nohup-path2+     136)
(defconstant +spawn-off-saved-sigmask+   144) ; 8-byte kernel sigset_t (R10 = 8)
(defconstant +spawn-off-all-ones-mask+   152)
(defconstant +spawn-off-parent-sigmask+  160)
(defconstant +spawn-off-default-sigmask+ 168)
(defconstant +spawn-off-ignore-sigmask+  176)
(defconstant +spawn-off-block-sigmask+   184)
(defconstant +spawn-off-sigpipe-mask+    192) ; 1 << 12 (SIGPIPE = 13)
(defconstant +spawn-off-zero-timespec+   200) ; 16-byte struct timespec {0, 0}
(defconstant +spawn-off-exec-con-str+    216)
(defconstant +spawn-off-exec-con-len+    224)
(defconstant +spawn-off-selinux-path1+   232)
(defconstant +spawn-off-selinux-path2+   240)
(defconstant +spawn-off-sigaction-ign+   248) ; 32-byte struct kernel_sigaction
(defconstant +spawn-off-sigaction-dfl+   280) ; 32-byte struct kernel_sigaction
(defconstant +spawn-off-sigaction-old+   312) ; 32-byte struct kernel_sigaction
(defconstant +spawn-off-packet+          344)
(defconstant +spawn-spec-size+           352)

(defconstant +o-cloexec+ #x80000)

#+ (and sbcl x86-64 linux)
(progn
  (defconstant +sys-write+           1)
  (defconstant +sys-close+           3)
  (defconstant +sys-rt-sigaction+    13)
  (defconstant +sys-rt-sigprocmask+  14)
  (defconstant +sys-dup2+            33)
  (defconstant +sys-fork+            57)
  (defconstant +sys-execve+          59)
  (defconstant +sys-fcntl+           72)
  (defconstant +sys-chdir+           80)
  (defconstant +sys-umask+           95)
  (defconstant +sys-setpgid+         109)
  (defconstant +sys-rt-sigtimedwait+ 128)
  (defconstant +sys-setpriority+     141)
  (defconstant +sys-exit-group+      231)
  (defconstant +sys-openat+          257)

  (defconstant +sig-unblock+       1)
  (defconstant +sig-setmask+       2)
  (defconstant +sigpipe-bit+       #x1000)  ; bit 12 -> SIGPIPE (13)
  (defconstant +sigchld-bit+       #x10000) ; bit 16 -> SIGCHLD (17)
  (defconstant +f-setfd+           2)
  (defconstant +o-nohup-flags+     #x441) ; O_CREAT | O_WRONLY | O_APPEND
  (defconstant +nohup-mode+        #o600)
  (defconstant +enoent+            2)
  (defconstant +eintr+             4)
  (defconstant +eio+               5)
  (defconstant +enoexec+           8)
  (defconstant +eacces+            13)
  (defconstant +einval+            22)
  (defconstant +eperm+             1)
  (defconstant +enotdir+           20)
  (defconstant +epipe+             32))


;;; x86-64 Linux Spawn VOP

#+ (and sbcl x86-64 linux)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-c:defknown %raw-spawn (sb-sys:system-area-pointer) (signed-byte 64)
      ()
    :overwrite-fndb-silently t))

#+ (and sbcl x86-64 linux)
(in-package "SB-VM")

#+ (and sbcl x86-64 linux)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (locally (declare (sb-ext:muffle-conditions cl:style-warning))
    (define-vop (consutils.common::%raw-spawn)
      (:policy :fast-safe)
      (:translate consutils.common::%raw-spawn)
      (:args (spec-arg :scs (sap-reg) :target spec))
      (:arg-types system-area-pointer)
      ;; Keep spec in RBX across all syscalls; free it at :eval so RES can pack
      ;; on exit. Preserve R13 (thread base), R12 (NIL), RBP, and RSP.
      (:temporary (:sc sap-reg :offset rbx-offset :from (:argument 0) :to :eval)
                  spec)
      (:temporary (:sc unsigned-reg :offset rax-offset :to (:result 0)) rax)
      (:temporary (:sc unsigned-reg :offset rcx-offset) rcx)
      (:temporary (:sc unsigned-reg :offset rdx-offset) rdx)
      (:temporary (:sc unsigned-reg :offset rsi-offset) rsi)
      (:temporary (:sc unsigned-reg :offset rdi-offset) rdi)
      (:temporary (:sc unsigned-reg :offset r8-offset) r8)
      (:temporary (:sc unsigned-reg :offset r9-offset) r9)
      (:temporary (:sc unsigned-reg :offset r10-offset) r10)
      (:temporary (:sc unsigned-reg :offset r11-offset) r11)
      (:temporary (:sc unsigned-reg :offset r14-offset) s1)
      (:temporary (:sc unsigned-reg :offset r15-offset) s2)
      (:results (res :scs (signed-reg)))
      (:result-types signed-num)
      (:generator 100
        (let ((child (gen-label))
            (done (gen-label))
            (parent-restore (gen-label))
            (after-close-read-fd (gen-label))
            (after-setpgid (gen-label))
            (after-devnull (gen-label))
            (devnull-close (gen-label))
            (after-nohup-open (gen-label))
            (try-nohup-home (gen-label))
            (try-nohup-home-open (gen-label))
            (nohup-both-failed (gen-label))
            (nohup-dup (gen-label))
            (nohup-check-stderr (gen-label))
            (nohup-close-orig (gen-label))
            (nohup-check-fd2 (gen-label))
            (nohup-do-close (gen-label))
            (openat-ops-loop (gen-label))
            (openat-op-check-dup (gen-label))
            (openat-op-dup-done (gen-label))
            (openat-op-dup-fail (gen-label))
            (after-openat-ops (gen-label))
            (fd-ops-loop (gen-label))
            (fd-op-clear-cloexec (gen-label))
            (fd-op-next (gen-label))
            (after-fd-ops (gen-label))
            (after-chdir (gen-label))
            (after-setpriority (gen-label))
            (setprio-warn (gen-label))
            (selinux-opened (gen-label))
            (selinux-write-retry (gen-label))
            (after-selinux (gen-label))
            (sig-loop (gen-label))
            (sig-next (gen-label))
            (after-reset-signals (gen-label))
            (dfl-loop (gen-label))
            (dfl-next (gen-label))
            (after-dfl-signals (gen-label))
            (ign-loop (gen-label))
            (ign-next (gen-label))
            (after-ign-signals (gen-label))
            (exec-loop (gen-label))
            (check-continue-err (gen-label))
            (exec-next (gen-label))
            (exec-exhausted (gen-label))
            (exec-record-err (gen-label))
            (stop-exec-err (gen-label))
            (do-exit (gen-label))
            (fail-setpgid (gen-label))
            (fail-dup2 (gen-label))
            (fail-open (gen-label))
            (fail-open-s2 (gen-label))
            (fail-devnull (gen-label))
            (fail-chdir (gen-label))
            (fail-selinux (gen-label))
            (fail-sigaction (gen-label))
            (fail-sigmask (gen-label))
            (fail-fatal (gen-label)))
        (flet
            ((emit-write-packet (stage err)
               (let ((retry (gen-label))
                     (skip (gen-label)))
                 (inst mov :dword (ea consutils.common::+spawn-off-packet+ spec)
                       stage)
                 (inst mov :dword
                       (ea (+ consutils.common::+spawn-off-packet+ 4) spec)
                       err)
                 (inst mov rdi (ea consutils.common::+spawn-off-err-pipe-fd+
                                   spec))
                 (inst test rdi rdi)
                 (inst jmp :s skip)
                 (emit-label retry)
                 (inst mov rdi (ea consutils.common::+spawn-off-err-pipe-fd+
                                   spec))
                 (inst lea rsi (ea consutils.common::+spawn-off-packet+ spec))
                 (inst mov rdx 8)
                 (inst mov rax consutils.common::+sys-write+)
                 (inst syscall)
                 (inst cmp rax (- consutils.common::+eintr+))
                 (inst jmp :e retry)
                 (inst cmp rax (- consutils.common::+epipe+))
                 (inst jmp :ne skip)
                 ;; Writing to a closed error pipe with signals blocked queues
                 ;; a pending SIGPIPE that would kill the child on unmasking.
                 ;; Drain pending SIGPIPE without altering signal disposition.
                 (inst lea rdi (ea consutils.common::+spawn-off-sigpipe-mask+
                                   spec))
                 (inst xor rsi rsi)
                 (inst lea rdx (ea consutils.common::+spawn-off-zero-timespec+
                                   spec))
                 (inst mov r10 8) ; sigsetsize
                 (inst mov rax consutils.common::+sys-rt-sigtimedwait+)
                 (inst syscall)
                 (emit-label skip))))
          ;; Move SPAWN-SPEC SAP into RBX before touching any scratch register.
          (unless (location= spec spec-arg)
            (inst mov spec spec-arg))

          ;; 1. Block all signals around fork, saving previous mask (R10=8).
          (inst mov rdi consutils.common::+sig-setmask+)
          (inst lea rsi (ea consutils.common::+spawn-off-all-ones-mask+ spec))
          (inst lea rdx (ea consutils.common::+spawn-off-saved-sigmask+ spec))
          (inst mov r10 8) ; sigsetsize
          (inst mov rax consutils.common::+sys-rt-sigprocmask+)
          (inst syscall)

          ;; 2. SYS_fork
          (inst mov rax consutils.common::+sys-fork+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :z child)

          ;; 3. Parent (RAX != 0): stash pid/-errno, keep SIGCHLD blocked when
          ;;    pid > 0 so caught SIGCHLD handlers cannot reap before pipe
          ;;    drain / waitpid, restore remaining signals, and return.
          (inst mov s1 rax)
          (inst mov rax (ea consutils.common::+spawn-off-saved-sigmask+ spec))
          (inst test s1 s1)
          (inst jmp :le parent-restore)
          (inst or rax consutils.common::+sigchld-bit+)
          (emit-label parent-restore)
          (inst mov (ea consutils.common::+spawn-off-parent-sigmask+ spec) rax)
          (inst mov rdi consutils.common::+sig-setmask+)
          (inst lea rsi (ea consutils.common::+spawn-off-parent-sigmask+ spec))
          (inst xor rdx rdx)
          (inst mov r10 8) ; sigsetsize
          (inst mov rax consutils.common::+sys-rt-sigprocmask+)
          (inst syscall)
          (unless (location= res s1)
            (inst mov res s1))
          (inst jmp done)

          ;; 4. Child (RAX == 0)
          (emit-label child)

          ;; Close parent's read end of error pipe in child (also O_CLOEXEC).
          (inst mov rdi (ea consutils.common::+spawn-off-read-pipe-fd+ spec))
          (inst test rdi rdi)
          (inst jmp :s after-close-read-fd)
          (inst mov rax consutils.common::+sys-close+)
          (inst syscall)
          (emit-label after-close-read-fd)

          ;; Optional setpgid(0, 0) in child
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-setpgid+)
          (inst jmp :z after-setpgid)
          (inst xor rdi rdi)
          (inst xor rsi rsi)
          (inst mov rax consutils.common::+sys-setpgid+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-setpgid)
          (emit-label after-setpgid)

          ;; Optional /dev/null -> fd 0
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-open-devnull+)
          (inst jmp :z after-devnull)
          (inst mov rdi -100)
          (inst mov rsi (ea consutils.common::+spawn-off-devnull-path+ spec))
          (inst mov rdx 1) ; O_WRONLY
          (inst xor r10 r10)
          (inst mov rax consutils.common::+sys-openat+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-devnull)
          (inst jmp :z after-devnull)
          (inst mov s1 rax)
          (inst mov rdi s1)
          (inst xor rsi rsi)
          (inst mov rax consutils.common::+sys-dup2+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s devnull-close)
          (inst mov rdi s1)
          (inst mov rax consutils.common::+sys-close+)
          (inst syscall)
          (inst jmp after-devnull)
          (emit-label devnull-close)
          (inst mov s2 rax)
          (inst mov rdi s1)
          (inst mov rax consutils.common::+sys-close+)
          (inst syscall)
          (inst mov rax s2)
          (inst jmp fail-dup2)
          (emit-label after-devnull)

          ;; Optional nohup.out open (primary + $HOME fallback) with umask(0)
          ;; saved/restored around the open so COMMAND never inherits umask 0.
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-open-nohup+)
          (inst jmp :z after-nohup-open)
          (inst xor rdi rdi)
          (inst mov rax consutils.common::+sys-umask+)
          (inst syscall)
          (inst mov (ea consutils.common::+spawn-off-saved-umask+ spec) rax)
          (inst mov rdi -100)
          (inst mov rsi (ea consutils.common::+spawn-off-nohup-path1+ spec))
          (inst mov rdx consutils.common::+o-nohup-flags+)
          (inst mov r10 consutils.common::+nohup-mode+)
          (inst mov rax consutils.common::+sys-openat+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s try-nohup-home)
          (inst mov s1 rax)
          (inst mov rdi (ea consutils.common::+spawn-off-saved-umask+ spec))
          (inst mov rax consutils.common::+sys-umask+)
          (inst syscall)
          (emit-write-packet
           (+ consutils.common::+spawn-pkt-warning+
              consutils.common::+spawn-stage-nohup-file+)
           0)
          (inst jmp nohup-dup)

          (emit-label try-nohup-home)
          (inst neg rax)
          (inst mov s2 rax) ; s2 = err1
          (inst mov rsi (ea consutils.common::+spawn-off-nohup-path2+ spec))
          (inst test rsi rsi)
          (inst jmp :nz try-nohup-home-open)
          (inst mov rdi (ea consutils.common::+spawn-off-saved-umask+ spec))
          (inst mov rax consutils.common::+sys-umask+)
          (inst syscall)
          (inst jmp fail-open-s2)
          (emit-label try-nohup-home-open)
          (inst mov rdi -100)
          (inst mov rdx consutils.common::+o-nohup-flags+)
          (inst mov r10 consutils.common::+nohup-mode+)
          (inst mov rax consutils.common::+sys-openat+)
          (inst syscall)
          (inst mov s1 rax)
          (inst mov rdi (ea consutils.common::+spawn-off-saved-umask+ spec))
          (inst mov rax consutils.common::+sys-umask+)
          (inst syscall)
          (inst test s1 s1)
          (inst jmp :s nohup-both-failed)
          (emit-write-packet
           (+ consutils.common::+spawn-pkt-warning+
              consutils.common::+spawn-stage-nohup-file+)
           1)
          (inst jmp nohup-dup)

          (emit-label nohup-both-failed)
          (inst mov rax s1)
          (inst neg rax)
          (inst mov s1 rax) ; s1 = err2
          (emit-write-packet
           (+ consutils.common::+spawn-pkt-warning+
              consutils.common::+spawn-stage-open+)
           s2)
          (inst mov rax s1)
          (inst neg rax)
          (inst jmp fail-open)

          (emit-label nohup-dup) ; s1 = opened nohup fd
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-nohup-dup-stdout+)
          (inst jmp :z nohup-check-stderr)
          (inst cmp s1 1)
          (inst jmp :e nohup-check-stderr)
          (inst mov rdi s1)
          (inst mov rsi 1)
          (inst mov rax consutils.common::+sys-dup2+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-dup2)

          (emit-label nohup-check-stderr)
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-nohup-dup-stderr+)
          (inst jmp :z nohup-close-orig)
          (inst cmp s1 2)
          (inst jmp :e nohup-close-orig)
          (inst mov rdi s1)
          (inst mov rsi 2)
          (inst mov rax consutils.common::+sys-dup2+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-dup2)

          (emit-label nohup-close-orig)
          (inst cmp s1 2)
          (inst jmp :g nohup-do-close)
          (inst cmp s1 1)
          (inst jmp :ne nohup-check-fd2)
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-nohup-dup-stdout+)
          (inst jmp :z nohup-do-close)
          (inst jmp after-nohup-open)
          (emit-label nohup-check-fd2)
          (inst cmp s1 2)
          (inst jmp :ne nohup-do-close)
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-nohup-dup-stderr+)
          (inst jmp :nz after-nohup-open)
          (emit-label nohup-do-close)
          (inst mov rdi s1)
          (inst mov rax consutils.common::+sys-close+)
          (inst syscall)
          (emit-label after-nohup-open)

          ;; Apply openat-ops: { path, oflags, mode, dst_fd } (32 bytes each)
          ;; Mandatory umask(0) save/restore around each openat.
          (inst mov s1 (ea consutils.common::+spawn-off-openat-ops+ spec))
          (inst mov s2 (ea consutils.common::+spawn-off-openat-count+ spec))
          (emit-label openat-ops-loop)
          (inst test s2 s2)
          (inst jmp :le after-openat-ops)
          (inst xor rdi rdi)
          (inst mov rax consutils.common::+sys-umask+)
          (inst syscall)
          (inst mov (ea consutils.common::+spawn-off-saved-umask+ spec) rax)
          (inst mov rdi -100)
          (inst mov rsi (ea 0 s1))
          (inst mov rdx (ea 8 s1))
          (inst mov r10 (ea 16 s1))
          (inst mov rax consutils.common::+sys-openat+)
          (inst syscall)
          (inst mov r8 rax) ; fd or -errno
          (inst mov rdi (ea consutils.common::+spawn-off-saved-umask+ spec))
          (inst mov rax consutils.common::+sys-umask+)
          (inst syscall)
          (inst test r8 r8)
          (inst jmp :ge openat-op-check-dup)
          (inst mov rax r8)
          (inst jmp fail-open)
          (emit-label openat-op-check-dup)
          (inst mov rsi (ea 24 s1)) ; dst_fd
          (inst test rsi rsi)
          (inst jmp :s openat-op-dup-done)
          (inst cmp r8 rsi)
          (inst jmp :e openat-op-dup-done)
          (inst mov rdi r8)
          (inst mov rax consutils.common::+sys-dup2+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s openat-op-dup-fail)
          (inst mov rdi r8)
          (inst mov rax consutils.common::+sys-close+)
          (inst syscall)
          (inst jmp openat-op-dup-done)
          (emit-label openat-op-dup-fail)
          (inst mov r9 rax)
          (inst mov rdi r8)
          (inst mov rax consutils.common::+sys-close+)
          (inst syscall)
          (inst mov rax r9)
          (inst jmp fail-dup2)
          (emit-label openat-op-dup-done)
          (inst add s1 32)
          (inst dec s2)
          (inst jmp openat-ops-loop)
          (emit-label after-openat-ops)

          ;; Apply fd-ops: (src, dst) int64 pairs
          (inst mov s1 (ea consutils.common::+spawn-off-fd-ops+ spec))
          (inst mov s2 (ea consutils.common::+spawn-off-fd-op-count+ spec))
          (emit-label fd-ops-loop)
          (inst test s2 s2)
          (inst jmp :le after-fd-ops)
          (inst mov rdi (ea 0 s1))
          (inst mov rsi (ea 8 s1))
          (inst cmp rdi rsi)
          (inst jmp :e fd-op-clear-cloexec)
          (inst mov rax consutils.common::+sys-dup2+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-dup2)
          (inst jmp fd-op-next)
          (emit-label fd-op-clear-cloexec)
          (inst mov rsi consutils.common::+f-setfd+)
          (inst xor rdx rdx)
          (inst mov rax consutils.common::+sys-fcntl+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-dup2)
          (emit-label fd-op-next)
          (inst add s1 16)
          (inst dec s2)
          (inst jmp fd-ops-loop)
          (emit-label after-fd-ops)

          ;; Optional chdir(chdir_path)
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-chdir+)
          (inst jmp :z after-chdir)
          (inst mov rdi (ea consutils.common::+spawn-off-chdir-path+ spec))
          (inst mov rax consutils.common::+sys-chdir+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-chdir)
          (emit-label after-chdir)

          ;; Apply setpriority if requested
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-set-priority+)
          (inst jmp :z after-setpriority)
          (inst xor rdi rdi) ; PRIO_PROCESS
          (inst xor rsi rsi) ; who = 0
          (inst mov rdx (ea consutils.common::+spawn-off-priority+ spec))
          (inst mov rax consutils.common::+sys-setpriority+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :ge after-setpriority)
          (inst neg rax)
          (inst cmp rax consutils.common::+eacces+)
          (inst jmp :e setprio-warn)
          (inst cmp rax consutils.common::+eperm+)
          (inst jmp :e setprio-warn)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-setpriority+)
          (inst jmp fail-fatal)
          (emit-label setprio-warn)
          (inst mov s1 rax)
          (emit-write-packet
           (+ consutils.common::+spawn-pkt-warning+
              consutils.common::+spawn-stage-setpriority+)
           s1)
          (emit-label after-setpriority)

          ;; Optional SELinux exec context write (/proc/thread-self/attr/exec ->
          ;; fallback /proc/self/attr/exec); hard failure if missing/unwritable.
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-selinux-exec+)
          (inst jmp :z after-selinux)
          (inst mov rdi -100)
          (inst mov rsi (ea consutils.common::+spawn-off-selinux-path1+ spec))
          (inst mov rdx 1) ; O_WRONLY
          (inst xor r10 r10)
          (inst mov rax consutils.common::+sys-openat+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :ge selinux-opened)
          (inst mov rdi -100)
          (inst mov rsi (ea consutils.common::+spawn-off-selinux-path2+ spec))
          (inst mov rdx 1) ; O_WRONLY
          (inst xor r10 r10)
          (inst mov rax consutils.common::+sys-openat+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-selinux)
          (emit-label selinux-opened)
          (inst mov s1 rax) ; fd
          (emit-label selinux-write-retry)
          (inst mov rdi s1)
          (inst mov rsi (ea consutils.common::+spawn-off-exec-con-str+ spec))
          (inst mov rdx (ea consutils.common::+spawn-off-exec-con-len+ spec))
          (inst mov rax consutils.common::+sys-write+)
          (inst syscall)
          (inst cmp rax (- consutils.common::+eintr+))
          (inst jmp :e selinux-write-retry)
          (inst mov s2 rax) ; bytes written or -errno
          (inst mov rdi s1)
          (inst mov rax consutils.common::+sys-close+)
          (inst syscall)
          (inst mov rax s2)
          (inst test rax rax)
          (inst jmp :s fail-selinux)
          (inst cmp rax (ea consutils.common::+spawn-off-exec-con-len+ spec))
          (inst jmp :e after-selinux)
          (inst mov s1 consutils.common::+eio+)
          (inst mov s2 consutils.common::+spawn-stage-setexeccon+)
          (inst jmp fail-fatal)
          (emit-label after-selinux)

          ;; Signals step 1: Reset caught SBCL handlers (1..64, skip 9/19)
          (inst mov rax (ea consutils.common::+spawn-off-flags+ spec))
          (inst test rax consutils.common::+spawn-reset-signals+)
          (inst jmp :z after-reset-signals)
          (inst mov s1 1)
          (emit-label sig-loop)
          (inst cmp s1 64)
          (inst jmp :g after-reset-signals)
          (inst cmp s1 9)  ; SIGKILL
          (inst jmp :e sig-next)
          (inst cmp s1 19) ; SIGSTOP
          (inst jmp :e sig-next)
          (inst mov rdi s1)
          (inst xor rsi rsi)
          (inst lea rdx (ea consutils.common::+spawn-off-sigaction-old+ spec))
          (inst mov r10 8)
          (inst mov rax consutils.common::+sys-rt-sigaction+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-sigaction)
          (inst mov rax (ea consutils.common::+spawn-off-sigaction-old+ spec))
          (inst cmp rax 1) ; SIG_DFL (0) or SIG_IGN (1)
          (inst jmp :be sig-next)
          (inst mov rdi s1)
          (inst lea rsi (ea consutils.common::+spawn-off-sigaction-dfl+ spec))
          (inst xor rdx rdx)
          (inst mov r10 8)
          (inst mov rax consutils.common::+sys-rt-sigaction+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-sigaction)
          (emit-label sig-next)
          (inst inc s1)
          (inst jmp sig-loop)
          (emit-label after-reset-signals)

          ;; Signals step 2: Apply default-sigmask -> SIG_DFL
          (inst mov s2 (ea consutils.common::+spawn-off-default-sigmask+ spec))
          (inst mov s1 1)
          (emit-label dfl-loop)
          (inst test s2 s2)
          (inst jmp :z after-dfl-signals)
          (inst test s2 1)
          (inst jmp :z dfl-next)
          (inst cmp s1 9)
          (inst jmp :e dfl-next)
          (inst cmp s1 19)
          (inst jmp :e dfl-next)
          (inst mov rdi s1)
          (inst lea rsi (ea consutils.common::+spawn-off-sigaction-dfl+ spec))
          (inst xor rdx rdx)
          (inst mov r10 8)
          (inst mov rax consutils.common::+sys-rt-sigaction+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-sigaction)
          (emit-label dfl-next)
          (inst shr s2 1)
          (inst inc s1)
          (inst cmp s1 64)
          (inst jmp :le dfl-loop)
          (emit-label after-dfl-signals)

          ;; Signals step 3: Apply ignore-sigmask -> SIG_IGN (overrides 1-2)
          (inst mov s2 (ea consutils.common::+spawn-off-ignore-sigmask+ spec))
          (inst mov s1 1)
          (emit-label ign-loop)
          (inst test s2 s2)
          (inst jmp :z after-ign-signals)
          (inst test s2 1)
          (inst jmp :z ign-next)
          (inst cmp s1 9)
          (inst jmp :e ign-next)
          (inst cmp s1 19)
          (inst jmp :e ign-next)
          (inst mov rdi s1)
          (inst lea rsi (ea consutils.common::+spawn-off-sigaction-ign+ spec))
          (inst xor rdx rdx)
          (inst mov r10 8)
          (inst mov rax consutils.common::+sys-rt-sigaction+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-sigaction)
          (emit-label ign-next)
          (inst shr s2 1)
          (inst inc s1)
          (inst cmp s1 64)
          (inst jmp :le ign-loop)
          (emit-label after-ign-signals)

          ;; Signals step 4 & 5: OR block-sigmask into child saved-sigmask and
          ;; restore via SYS_rt_sigprocmask(SIG_SETMASK, modified-mask, 0, 8).
          (inst mov rax (ea consutils.common::+spawn-off-saved-sigmask+ spec))
          (inst or rax (ea consutils.common::+spawn-off-block-sigmask+ spec))
          (inst mov (ea consutils.common::+spawn-off-saved-sigmask+ spec) rax)
          (inst mov rdi consutils.common::+sig-setmask+)
          (inst lea rsi (ea consutils.common::+spawn-off-saved-sigmask+ spec))
          (inst xor rdx rdx)
          (inst mov r10 8)
          (inst mov rax consutils.common::+sys-rt-sigprocmask+)
          (inst syscall)
          (inst test rax rax)
          (inst jmp :s fail-sigmask)

          ;; Execute candidate paths with execve(candidate, argv, envp)
          (inst mov s1 (ea consutils.common::+spawn-off-candidates+ spec))
          (inst xor s2 s2) ; saved non-ENOENT errno
          (emit-label exec-loop)
          (inst mov rdi (ea 0 s1))
          (inst test rdi rdi)
          (inst jmp :z exec-exhausted)
          (inst mov rsi (ea consutils.common::+spawn-off-argv+ spec))
          (inst mov rdx (ea consutils.common::+spawn-off-envp+ spec))
          (inst mov rax consutils.common::+sys-execve+)
          (inst syscall)
          (inst neg rax)
          (inst cmp rax consutils.common::+enoexec+)
          (inst jmp :ne check-continue-err)
          ;; Mandatory ENOEXEC /bin/sh fallback matching execvp(3):
          ;; sh_argv[1] = candidate; execve(sh_path, sh_argv, envp).
          (inst mov r8 (ea 0 s1))
          (inst mov rsi (ea consutils.common::+spawn-off-sh-argv+ spec))
          (inst mov (ea 8 rsi) r8)
          (inst mov rdi (ea consutils.common::+spawn-off-sh-path+ spec))
          (inst mov rdx (ea consutils.common::+spawn-off-envp+ spec))
          (inst mov rax consutils.common::+sys-execve+)
          (inst syscall)
          (inst neg rax)
          (inst jmp stop-exec-err)

          (emit-label check-continue-err)
          (inst cmp rax consutils.common::+enoent+)
          (inst jmp :e exec-next)
          (inst cmp rax consutils.common::+enotdir+)
          (inst jmp :e exec-record-err)
          (inst cmp rax consutils.common::+eacces+)
          (inst jmp :ne stop-exec-err)
          (emit-label exec-record-err)
          (inst test s2 s2)
          (inst jmp :nz exec-next)
          (inst mov s2 rax)
          (emit-label exec-next)
          (inst add s1 8)
          (inst jmp exec-loop)

          ;; Exhausted candidates
          (emit-label exec-exhausted)
          (inst mov rax s2)
          (inst test rax rax)
          (inst jmp :nz stop-exec-err)
          (inst mov rax consutils.common::+enoent+)

          (emit-label stop-exec-err)
          (inst mov s1 rax)
          (emit-write-packet consutils.common::+spawn-stage-execve+ s1)
          (inst mov rdi 126)
          (inst cmp s1 consutils.common::+enoent+)
          (inst jmp :ne do-exit)
          (inst mov rdi 127)
          (emit-label do-exit)
          (inst mov rax consutils.common::+sys-exit-group+)
          (inst syscall)
          (inst ud2)

          ;; Setup failure handlers (write packet and exit 125)
          (emit-label fail-setpgid)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-setpgid+)
          (inst jmp fail-fatal)

          (emit-label fail-chdir)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-chdir+)
          (inst jmp fail-fatal)

          (emit-label fail-selinux)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-setexeccon+)
          (inst jmp fail-fatal)

          (emit-label fail-dup2)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-dup2+)
          (inst jmp fail-fatal)

          (emit-label fail-open)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-open+)
          (inst jmp fail-fatal)

          (emit-label fail-open-s2)
          (inst mov s1 s2)
          (inst mov s2 consutils.common::+spawn-stage-open+)
          (inst jmp fail-fatal)

          (emit-label fail-devnull)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-devnull+)
          (inst jmp fail-fatal)

          (emit-label fail-sigaction)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-sigaction+)
          (inst jmp fail-fatal)

          (emit-label fail-sigmask)
          (inst neg rax)
          (inst mov s1 rax)
          (inst mov s2 consutils.common::+spawn-stage-sigmask+)

          (emit-label fail-fatal)
          (emit-write-packet s2 s1)
          (inst mov rdi 125)
          (inst mov rax consutils.common::+sys-exit-group+)
          (inst syscall)
          (inst ud2)

          (emit-label done)))))))

(in-package :consutils.common)

#+ (and sbcl x86-64 linux)
(defun %raw-spawn (spec)
  "Fork and run child setup + execve via the x86-64 %RAW-SPAWN VOP."
  (declare (type sb-sys:system-area-pointer spec))
  (%raw-spawn spec))


;;; Raw byte-string & environment helpers

(defun %arg->octets (arg)
  "Convert string or octet vector ARG to a simple (UNSIGNED-BYTE 8) vector."
  (etypecase arg
    ((simple-array (unsigned-byte 8) (*)) arg)
    ((vector (unsigned-byte 8)) (coerce arg '(simple-array (unsigned-byte 8) (*))))
    (string (system-octets arg))))

(defun %sap-octets (sap)
  "Copy NUL-terminated bytes at SAP into a fresh octet vector, or NIL for NULL."
  (declare (type sb-sys:system-area-pointer sap))
  (when (zerop (sb-sys:sap-int sap))
    (return-from %sap-octets nil))
  (let* ((len (loop for i of-type fixnum from 0
                    until (zerop (sb-sys:sap-ref-8 sap i))
                    finally (return i)))
         (buf (make-array len :element-type '(unsigned-byte 8))))
    (dotimes (i len buf)
      (setf (aref buf i) (sb-sys:sap-ref-8 sap i)))))

(defun %env-entry-match-p (entry-oct key-oct)
  "True if ENTRY-OCT starts with KEY-OCT followed by #\\=."
  (let ((klen (length key-oct)))
    (and (> (length entry-oct) klen)
         (= (aref entry-oct klen) #.(char-code #\=))
         (not (mismatch entry-oct key-oct :end1 klen)))))

(defun read-environ-octets ()
  "Read C `environ' entries as a fresh list of simple (UNSIGNED-BYTE 8) vectors."
  (let ((envp %c-environ))
    (unless (zerop (sb-sys:sap-int envp))
      (loop for i of-type fixnum from 0
            for ptr = (sb-sys:sap-ref-sap envp (* i sb-vm:n-word-bytes))
            until (zerop (sb-sys:sap-int ptr))
            collect (%sap-octets ptr)))))

(defun envp-get (entries name)
  "Return the value octets for NAME in environment list ENTRIES, or NIL."
  (let* ((key (%arg->octets name))
         (klen (length key)))
    (dolist (e entries)
      (let ((oct (%arg->octets e)))
        (when (%env-entry-match-p oct key)
          (return (subseq oct (1+ klen))))))))

(defun envp-set (entries name value)
  "Return a new environment list from ENTRIES with NAME set to VALUE."
  (let* ((key (%arg->octets name))
         (val (%arg->octets value))
         (klen (length key))
         (vlen (length val))
         (entry (make-array (+ klen 1 vlen) :element-type '(unsigned-byte 8)))
         (replaced nil))
    (replace entry key)
    (setf (aref entry klen) #.(char-code #\=))
    (replace entry val :start1 (1+ klen))
    (let ((out (loop for e in entries
                     for oct = (%arg->octets e)
                     if (%env-entry-match-p oct key)
                       do (setf replaced t) and collect entry
                     else collect oct)))
      (if replaced out (nconc out (list entry))))))

(defun envp-unset (entries name)
  "Return a new environment list from ENTRIES with NAME removed."
  (let ((key (%arg->octets name)))
    (loop for e in entries
          for oct = (%arg->octets e)
          unless (%env-entry-match-p oct key)
            collect oct)))

(defun %getenv-octets (name)
  "Return the raw byte value of environment variable NAME, or NIL."
  (let* ((key (%arg->octets name))
         (klen (length key))
         (envp %c-environ))
    (unless (zerop (sb-sys:sap-int envp))
      (loop for i of-type fixnum from 0
            for ptr = (sb-sys:sap-ref-sap envp (* i sb-vm:n-word-bytes))
            until (zerop (sb-sys:sap-int ptr))
            do (let ((match t))
                 (dotimes (j klen)
                   (when (/= (sb-sys:sap-ref-8 ptr j) (aref key j))
                     (setf match nil)
                     (return)))
                 (when (and match (= (sb-sys:sap-ref-8 ptr klen)
                                     #.(char-code #\=)))
                   (return (%sap-octets (sb-sys:sap+ ptr (1+ klen))))))))))

(defun %split-octets (octets byte)
  "Split OCTETS on BYTE, preserving empty segments."
  (loop with len = (length octets)
        for start = 0 then (1+ end)
        for end = (position byte octets :start start)
        collect (subseq octets start (or end len))
        while end))

(defun %concat-path-octets (dir prog)
  "Join directory octet vector DIR and PROG with #\\/, avoiding empty DIR or //."
  (let ((dlen (length dir))
        (plen (length prog)))
    (cond
      ((zerop dlen)
       (let ((out (make-array (+ 2 plen) :element-type '(unsigned-byte 8))))
         (setf (aref out 0) #.(char-code #\.)
               (aref out 1) #.(char-code #\/))
         (replace out prog :start1 2)
         out))
      ((= (aref dir (1- dlen)) #.(char-code #\/))
       (let ((out (make-array (+ dlen plen) :element-type '(unsigned-byte 8))))
         (replace out dir)
         (replace out prog :start1 dlen)
         out))
      (t
       (let ((out (make-array (+ dlen 1 plen) :element-type '(unsigned-byte 8))))
         (replace out dir)
         (setf (aref out dlen) #.(char-code #\/))
         (replace out prog :start1 (1+ dlen))
         out)))))

(defun %find-path-in-env-list (entries)
  "Extract PATH bytes from an explicit list of environment strings/octet vectors."
  (dolist (e entries)
    (let ((oct (%arg->octets e)))
      (when (and (>= (length oct) 5)
                 (= (aref oct 0) #.(char-code #\P))
                 (= (aref oct 1) #.(char-code #\A))
                 (= (aref oct 2) #.(char-code #\T))
                 (= (aref oct 3) #.(char-code #\H))
                 (= (aref oct 4) #.(char-code #\=)))
        (return (subseq oct 5))))))

(defun resolve-command-candidates (program &optional (environment nil env-supplied-p))
  "Return a list of candidate executable octet vectors for PROGRAM.
If PROGRAM contains #\\/, returns (LIST PROG-BYTES); otherwise expands $PATH
from ENVIRONMENT (explicit empty list yields default /bin:/usr/bin; omitted
uses current `environ'), treating empty segments as \".\"."
  (let ((prog (%arg->octets program)))
    (cond
      ((zerop (length prog)) (list (make-array 0 :element-type '(unsigned-byte 8))))
      ((position #.(char-code #\/) prog) (list prog))
      (t
       (let* ((path-bytes (if env-supplied-p
                              (%find-path-in-env-list environment)
                              (%getenv-octets "PATH")))
              (dirs (if path-bytes
                        (%split-octets path-bytes #.(char-code #\:))
                        (list #.(string-bytes "/bin")
                              #.(string-bytes "/usr/bin")))))
         (loop for d in dirs
               collect (%concat-path-octets d prog)))))))


;;; Foreign buffer helpers & status packet decoding

(defun %alloc-c-byte-string (octets)
  "Allocate a foreign NUL-terminated char array from OCTETS. Returns alien."
  (let* ((n (length octets))
         (buf (sb-alien:make-alien sb-alien:unsigned-char (1+ n)))
         (sap (sb-alien:alien-sap buf)))
    (dotimes (i n)
      (setf (sb-sys:sap-ref-8 sap i) (aref octets i)))
    (setf (sb-sys:sap-ref-8 sap n) 0)
    buf))

(defun %alloc-c-byte-array (octet-list pool)
  "Allocate NULL-terminated char** for OCTET-LIST, pushing aliens onto POOL.
Returns (VALUES PTRS-SAP NEW-POOL)."
  (let* ((n (length octet-list))
         (ptrs (sb-alien:make-alien sb-sys:system-area-pointer (1+ n)))
         (ptrs-sap (sb-alien:alien-sap ptrs)))
    (push ptrs pool)
    (loop for oct in octet-list
          for i of-type fixnum from 0
          for buf = (%alloc-c-byte-string oct)
          do (push buf pool)
             (setf (sb-sys:sap-ref-sap ptrs-sap (* i 8))
                   (sb-alien:alien-sap buf)))
    (setf (sb-sys:sap-ref-sap ptrs-sap (* n 8)) (sb-sys:int-sap 0))
    (values ptrs-sap pool)))

(defun %stage-keyword (code)
  "Map numeric packet stage CODE to a keyword."
  (case code
    (#.+spawn-stage-dup2+ :dup2)
    (#.+spawn-stage-open+ :open)
    (#.+spawn-stage-sigaction+ :sigaction)
    (#.+spawn-stage-setpriority+ :setpriority)
    (#.+spawn-stage-execve+ :execve)
    (#.+spawn-stage-nohup-file+ :nohup-file)
    (#.+spawn-stage-devnull+ :devnull)
    (#.+spawn-stage-setpgid+ :setpgid)
    (#.+spawn-stage-chdir+ :chdir)
    (#.+spawn-stage-sigmask+ :sigmask)
    (#.+spawn-stage-setexeccon+ :setexeccon)
    (t :unknown)))

(define-condition spawn-child-already-reaped (error)
  ((pid :initarg :pid :reader spawn-child-already-reaped-pid))
  (:report (lambda (c s)
             (format s "Child process ~d was already reaped (ECHILD)"
                     (spawn-child-already-reaped-pid c)))))

(defun %read-exact-packet (fd buf-sap)
  "Read one 8-byte status packet from FD into BUF-SAP. Returns T on packet or NIL on EOF."
  (loop with got of-type fixnum = 0
        while (< got 8)
        do (let ((n (%read fd (sb-sys:sap+ buf-sap got) (- 8 got))))
             (cond
               ((> n 0) (incf got n))
               ((= n 0) (return nil))
               ((/= (errno) sb-posix:eintr) (return nil))))
        finally (return t)))

(defun wait-process (pid &key (error-on-echild nil))
  "Wait for child PID to exit.
Returns (VALUES STATUS SIGNAL WAIT-ERRNO) where STATUS is 0..255 on normal
exit, 128+SIGNAL on signal termination, or NIL when waitpid fails.
When waitpid fails with ECHILD: signals SPAWN-CHILD-ALREADY-REAPED if
ERROR-ON-ECHILD is true, else returns (VALUES NIL :ALREADY-REAPED ECHILD)."
  (sb-alien:with-alien ((status sb-alien:int 0))
    (let ((sap (sb-alien:alien-sap (sb-alien:addr status))))
      (loop
        (let ((r (%waitpid pid sap 0)))
          (cond
            ((>= r 0)
             (let* ((st (sb-sys:signed-sap-ref-32 sap 0))
                    (termsig (logand st #x7f)))
               (return
                 (cond
                   ((zerop termsig)
                    (values (ldb (byte 8 8) st) nil nil))
                   ((< termsig #x7f)
                    (values (+ 128 termsig) termsig nil))
                   (t (values 1 nil nil))))))
            ((/= (errno) sb-posix:eintr)
             (let ((e (errno)))
               (when (= e sb-posix:echild)
                 (if error-on-echild
                     (error 'spawn-child-already-reaped :pid pid)
                     (return (values nil :already-reaped e))))
               (return (values nil nil e))))))))))


;;; Safe Lisp spawn wrapper

(defun %assert-no-nuls (octets label)
  "Signal an error if OCTETS contains an embedded NUL byte."
  (assert (not (find 0 octets)) (octets)
          "~a contains an embedded NUL byte" label)
  octets)

(defun %validate-spawn-inputs (command argv0 flags default-sigmask
                               ignore-sigmask block-sigmask)
  "Validate boundary invariants for SPAWN-PROCESS and compute effective masks
and flags."
  (assert (consp command) (command)
          "COMMAND must be a non-empty list of strings or octet vectors, got ~S"
          command)
  (let* ((prog (first command))
         (prog-oct (%assert-no-nuls (%arg->octets prog) "command[0]")))
    (assert (plusp (length prog-oct)) (command)
            "COMMAND[0] must be non-null and non-empty, got ~S" prog)
    (check-type default-sigmask (unsigned-byte 64))
    (check-type ignore-sigmask (unsigned-byte 64))
    (check-type block-sigmask (unsigned-byte 64))
    (let ((eff-ign (if (logtest flags +spawn-ignore-sighup+)
                       (logior ignore-sigmask 1)
                       ignore-sigmask)))
      (assert (zerop (logand default-sigmask eff-ign))
              (default-sigmask ignore-sigmask)
              "Signals cannot appear in both DEFAULT-SIGMASK (#x~x) and ~
               IGNORE-SIGMASK (#x~x)"
              default-sigmask eff-ign)
      (let ((argv-octs
              (loop for arg in command
                    for idx of-type fixnum from 0
                    for oct = (%assert-no-nuls
                               (%arg->octets
                                (if (and (zerop idx) argv0) argv0 arg))
                               (format nil "argv[~d]" idx))
                    collect oct)))
        (values prog-oct argv-octs eff-ign)))))

(defun %drain-status-pipe (read-fd pkt-sap)
  "Read all 8-byte status packets from READ-FD into PKT-SAP.
Returns (VALUES WARNINGS FATAL-STAGE FATAL-ERRNO)."
  (let ((warnings nil)
        (fatal-stage nil)
        (fatal-errno nil))
    (loop while (%read-exact-packet read-fd pkt-sap)
          do (let* ((word (sb-sys:signed-sap-ref-32 pkt-sap 0))
                    (val (sb-sys:signed-sap-ref-32 pkt-sap 4))
                    (tag (%stage-keyword (logand word +spawn-stage-mask+))))
               (if (logtest word +spawn-pkt-warning+)
                   (push (cons tag val) warnings)
                   (setf fatal-stage tag
                         fatal-errno val))))
    (values (nreverse warnings) fatal-stage fatal-errno)))

(defconstant +f-dupfd-cloexec+ #+linux 1030 #-linux sb-posix:f-dupfd)

(defun %relocate-fd-above-2 (fd)
  "Move FD to >= 3 with FD_CLOEXEC if FD < 3.
Returns (VALUES NEW-FD ERRNO)."
  (if (>= fd 3)
      (values fd 0)
      (multiple-value-bind (new-fd err)
          (handler-case (values (sb-posix:fcntl fd +f-dupfd-cloexec+ 3) 0)
            (sb-posix:syscall-error (c)
              (values -1 (sb-posix:syscall-errno c))))
        #-linux
        (when (>= new-fd 0)
          (handler-case (sb-posix:fcntl new-fd sb-posix:f-setfd 1)
            (sb-posix:syscall-error (c)
              (%close new-fd)
              (setf new-fd -1
                    err (sb-posix:syscall-errno c)))))
        (%close fd)
        (values new-fd err))))

(defun %open-status-pipe (pipe-sap)
  "Create a CLOEXEC pipe with both endpoints at FD >= 3.
Returns (VALUES READ-FD WRITE-FD ERRNO)."
  (when (< (%pipe2 pipe-sap +o-cloexec+) 0)
    (return-from %open-status-pipe (values -1 -1 (errno))))
  (let ((r (sb-sys:signed-sap-ref-32 pipe-sap 0))
        (w (sb-sys:signed-sap-ref-32 pipe-sap 4)))
    (multiple-value-bind (r2 er) (%relocate-fd-above-2 r)
      (when (< r2 0)
        (%close w)
        (return-from %open-status-pipe (values -1 -1 er)))
      (multiple-value-bind (w2 ew) (%relocate-fd-above-2 w)
        (when (< w2 0)
          (%close r2)
          (return-from %open-status-pipe (values -1 -1 ew)))
        (values r2 w2 0)))))

(defun %alloc-exec-tables (prog-oct argv-octs environment env-supplied-p pool)
  "Allocate NUL-terminated foreign tables for candidates, argv, envp, and /bin/sh.
Returns (VALUES CAND-SAP ARGV-SAP ENVP-SAP SH-PATH-SAP SH-ARGV-SAP POOL)."
  (let* ((cand-octs
           (mapcar (lambda (c) (%assert-no-nuls c "candidate"))
                   (if env-supplied-p
                       (resolve-command-candidates prog-oct environment)
                       (resolve-command-candidates prog-oct))))
         (env-octs
           (mapcar (lambda (e) (%assert-no-nuls e "environment"))
                   (if env-supplied-p
                       (mapcar #'%arg->octets environment)
                       (read-environ-octets))))
         (sh-oct #.(string-bytes "/bin/sh"))
         (sh-buf (%alloc-c-byte-string sh-oct))
         (sh-list (list* sh-oct #() (rest argv-octs))))
    (push sh-buf pool)
    (multiple-value-bind (cand-sap pool1) (%alloc-c-byte-array cand-octs pool)
      (multiple-value-bind (argv-sap pool2) (%alloc-c-byte-array argv-octs pool1)
        (multiple-value-bind (envp-sap pool3) (%alloc-c-byte-array env-octs pool2)
          (multiple-value-bind (sh-argv-sap pool4)
              (%alloc-c-byte-array sh-list pool3)
            (values cand-sap argv-sap envp-sap
                    (sb-alien:alien-sap sh-buf) sh-argv-sap pool4)))))))

#+ (and sbcl x86-64 linux)
(defun %unblock-sigchld ()
  "Unblock SIGCHLD in the calling thread via sigprocmask(SIG_UNBLOCK)."
  (sb-alien:with-alien ((mask (array (sb-alien:unsigned 64) 16)))
    (let ((sap (sb-alien:alien-sap mask)))
      (dotimes (i 16)
        (setf (sb-sys:sap-ref-64 sap (* i 8)) 0))
      (setf (sb-sys:sap-ref-64 sap 0) +sigchld-bit+)
      (%sigprocmask +sig-unblock+ sap (sb-sys:int-sap 0)))))

#+ (and sbcl x86-64 linux)
(defun spawn-process (command &key (flags +spawn-reset-signals+)
                                   (priority 0)
                                   argv0
                                   chdir
                                   fd-ops
                                   openat-ops
                                   devnull-path
                                   nohup-path1
                                   nohup-path2
                                   (environment nil env-supplied-p)
                                   (default-sigmask 0)
                                   (ignore-sigmask 0)
                                   (block-sigmask 0)
                                   exec-context
                                   (wait nil))
  "Spawn COMMAND cleanly in a child process without holding GC or heap locks.

COMMAND must be a non-empty list of strings or octet vectors whose first
element is non-empty; embedded NUL bytes are rejected at the Lisp boundary.
FLAGS combines +SPAWN-*+ bitmask constants; ENOEXEC always falls back to
/bin/sh identically to execvp(3). +SPAWN-IGNORE-SIGHUP+ is folded into bit 0
of IGNORE-SIGMASK; DEFAULT-SIGMASK and IGNORE-SIGMASK must be disjoint.
ARGV0 overrides argv[0] passed to the child without altering command lookup.
CHDIR changes directory in the child before execve.
FD-OPS is a list of (SRC-FD . DST-FD) cons pairs applied in the child.
OPENAT-OPS is a list of (PATH OFLAGS MODE DST-FD) specs opened in the child
with mandatory save/restore of umask around each open.
ENVIRONMENT is a list of VAR=VAL strings/octet vectors, or NIL to inherit.
EXEC-CONTEXT is an SELinux context string for /proc/{thread-self,self}/attr/exec.
WAIT controls whether SPAWN-PROCESS waits for the child via WAIT-PROCESS
\(defaults to NIL, returning immediately once execve succeeds or fails).
Blocking SIGCHLD across fork + pipe drain + waitpid protects against a caught
SIGCHLD handler on the calling thread (not SIG_IGN / SA_NOCLDWAIT / other
threads).

Returns 4 values:
- When spawn fails (including :FORK EAGAIN/ENOMEM, :SETPGID, :CHDIR, :SIGMASK,
  :SETEXECCON, :EXECVE, etc.): (VALUES NIL STAGE ERRNO WARNINGS), with any
  failed child reaped.
- When WAIT is NIL and spawn succeeds: (VALUES PID NIL NIL WARNINGS).
- When WAIT is T and spawn succeeds: (VALUES STATUS SIGNAL WAIT-ERRNO WARNINGS)
  from WAIT-PROCESS plus WARNINGS."
  (multiple-value-bind (prog-oct argv-octs eff-ign)
      (%validate-spawn-inputs command argv0 flags default-sigmask
                              ignore-sigmask block-sigmask)
    (let ((eff-flags flags))
      (when chdir
        (setf eff-flags (logior eff-flags +spawn-chdir+)))
      (when exec-context
        (setf eff-flags (logior eff-flags +spawn-selinux-exec+)))
      (sb-alien:with-alien ((pipe-fds (array sb-alien:int 2))
                            (pkt (array (sb-alien:unsigned 8) 8)))
        (let ((pipe-sap (sb-alien:alien-sap pipe-fds))
              (pkt-sap (sb-alien:alien-sap pkt))
              (read-fd -1)
              (write-fd -1)
              (unblock-sigchld-p nil)
              (pool nil))
          (multiple-value-bind (rfd wfd perr) (%open-status-pipe pipe-sap)
            (when (< rfd 0)
              (return-from spawn-process (values nil :pipe perr nil)))
            (setf read-fd rfd write-fd wfd))
          (unwind-protect
               (let* ((spec (sb-alien:make-alien (sb-alien:unsigned 64)
                                                 (/ +spawn-spec-size+ 8)))
                      (spec-sap (sb-alien:alien-sap spec)))
                 (push spec pool)
                 (dotimes (i (/ +spawn-spec-size+ 8))
                   (setf (sb-sys:sap-ref-64 spec-sap (* i 8)) 0))
                 (multiple-value-bind
                       (cand-sap argv-sap envp-sap sh-path-sap sh-argv-sap
                        next-pool)
                     (%alloc-exec-tables prog-oct argv-octs environment
                                         env-supplied-p pool)
                   (setf pool next-pool
                         (sb-sys:sap-ref-64 spec-sap +spawn-off-candidates+)
                         (sb-sys:sap-int cand-sap)
                         (sb-sys:sap-ref-64 spec-sap +spawn-off-argv+)
                         (sb-sys:sap-int argv-sap)
                         (sb-sys:sap-ref-64 spec-sap +spawn-off-envp+)
                         (sb-sys:sap-int envp-sap)
                         (sb-sys:sap-ref-64 spec-sap +spawn-off-sh-path+)
                         (sb-sys:sap-int sh-path-sap)
                         (sb-sys:sap-ref-64 spec-sap +spawn-off-sh-argv+)
                         (sb-sys:sap-int sh-argv-sap)))
                 (when fd-ops
                   (let* ((cnt (length fd-ops))
                          (ops (sb-alien:make-alien (sb-alien:signed 64)
                                                    (* 2 cnt)))
                          (ops-sap (sb-alien:alien-sap ops)))
                     (push ops pool)
                     (loop for (src . dst) in fd-ops
                           for i of-type fixnum from 0
                           do (setf (sb-sys:signed-sap-ref-64 ops-sap (* i 16))
                                    src
                                    (sb-sys:signed-sap-ref-64
                                     ops-sap (+ (* i 16) 8))
                                    dst))
                     (setf (sb-sys:sap-ref-64 spec-sap +spawn-off-fd-ops+)
                           (sb-sys:sap-int ops-sap)
                           (sb-sys:sap-ref-64 spec-sap +spawn-off-fd-op-count+)
                           cnt)))
                 (when openat-ops
                   (let* ((cnt (length openat-ops))
                          (ops (sb-alien:make-alien (sb-alien:unsigned 64)
                                                    (* 4 cnt)))
                          (ops-sap (sb-alien:alien-sap ops)))
                     (push ops pool)
                     (loop for (path oflags mode dst-fd) in openat-ops
                           for i of-type fixnum from 0
                           for poct = (%assert-no-nuls (%arg->octets path)
                                                       "openat-path")
                           for pbuf = (%alloc-c-byte-string poct)
                           do (push pbuf pool)
                              (setf (sb-sys:sap-ref-64 ops-sap (* i 32))
                                    (sb-sys:sap-int (sb-alien:alien-sap pbuf))
                                    (sb-sys:sap-ref-64 ops-sap (+ (* i 32) 8))
                                    oflags
                                    (sb-sys:sap-ref-64 ops-sap (+ (* i 32) 16))
                                    mode
                                    (sb-sys:signed-sap-ref-64
                                     ops-sap (+ (* i 32) 24))
                                    dst-fd))
                     (setf (sb-sys:sap-ref-64 spec-sap +spawn-off-openat-ops+)
                           (sb-sys:sap-int ops-sap)
                           (sb-sys:sap-ref-64 spec-sap +spawn-off-openat-count+)
                           cnt)))
                 (flet ((alloc-opt-path (path offset label)
                          (when path
                            (let* ((oct (%assert-no-nuls (%arg->octets path)
                                                         label))
                                   (buf (%alloc-c-byte-string oct)))
                              (push buf pool)
                              (setf (sb-sys:sap-ref-64 spec-sap offset)
                                    (sb-sys:sap-int (sb-alien:alien-sap buf)))
                              (length oct)))))
                   (alloc-opt-path chdir +spawn-off-chdir-path+ "chdir")
                   (alloc-opt-path devnull-path +spawn-off-devnull-path+
                                   "devnull-path")
                   (alloc-opt-path nohup-path1 +spawn-off-nohup-path1+
                                   "nohup-path1")
                   (alloc-opt-path nohup-path2 +spawn-off-nohup-path2+
                                   "nohup-path2")
                   (when (logtest eff-flags +spawn-selinux-exec+)
                     (let ((clen (alloc-opt-path exec-context
                                                 +spawn-off-exec-con-str+
                                                 "exec-context")))
                       (setf (sb-sys:sap-ref-64 spec-sap +spawn-off-exec-con-len+)
                             (1+ (or clen 0))))
                     (alloc-opt-path "/proc/thread-self/attr/exec"
                                     +spawn-off-selinux-path1+ "selinux-path1")
                     (alloc-opt-path "/proc/self/attr/exec"
                                     +spawn-off-selinux-path2+ "selinux-path2")))
                 (setf (sb-sys:sap-ref-64 spec-sap +spawn-off-flags+) eff-flags
                       (sb-sys:signed-sap-ref-64 spec-sap +spawn-off-priority+)
                       priority
                       (sb-sys:signed-sap-ref-64 spec-sap +spawn-off-err-pipe-fd+)
                       write-fd
                       (sb-sys:signed-sap-ref-64 spec-sap +spawn-off-read-pipe-fd+)
                       read-fd
                       (sb-sys:sap-ref-64 spec-sap +spawn-off-all-ones-mask+)
                       #xffffffffffffffff
                       (sb-sys:sap-ref-64 spec-sap +spawn-off-default-sigmask+)
                       default-sigmask
                       (sb-sys:sap-ref-64 spec-sap +spawn-off-ignore-sigmask+)
                       eff-ign
                       (sb-sys:sap-ref-64 spec-sap +spawn-off-block-sigmask+)
                       block-sigmask
                       (sb-sys:sap-ref-64 spec-sap +spawn-off-sigpipe-mask+)
                       +sigpipe-bit+
                       (sb-sys:sap-ref-64 spec-sap +spawn-off-sigaction-ign+) 1
                       (sb-sys:sap-ref-64 spec-sap +spawn-off-sigaction-dfl+) 0)
                 (let ((pid (%raw-spawn spec-sap)))
                   (when (> pid 0)
                     (setf unblock-sigchld-p
                           (zerop (logand (sb-sys:sap-ref-64
                                           spec-sap +spawn-off-saved-sigmask+)
                                          +sigchld-bit+))))
                   (dolist (a pool)
                     (sb-alien:free-alien a))
                   (setf pool nil)
                   (when (>= write-fd 0)
                     (%close write-fd)
                     (setf write-fd -1))
                   (when (< pid 0)
                     (return-from spawn-process (values nil :fork (- pid) nil)))
                   (when (logtest eff-flags +spawn-setpgid+)
                     (clear-errno)
                     (when (< (%setpgid pid pid) 0)
                       (let ((e (errno)))
                         (unless (or (= e sb-posix:eacces)
                                     (= e sb-posix:eperm)
                                     (= e sb-posix:esrch))
                           (%drain-status-pipe read-fd pkt-sap)
                           (wait-process pid)
                           (return-from spawn-process
                             (values nil :setpgid e nil))))))
                   (multiple-value-bind (warnings fatal-stage fatal-errno)
                       (%drain-status-pipe read-fd pkt-sap)
                     (cond
                       (fatal-stage
                        (wait-process pid)
                        (values nil fatal-stage fatal-errno warnings))
                       (wait
                        (multiple-value-bind (status sig werr)
                            (wait-process pid)
                          (values status sig werr warnings)))
                       (t
                        (values pid nil nil warnings))))))
            (when unblock-sigchld-p
              (%unblock-sigchld))
            (dolist (a pool)
              (sb-alien:free-alien a))
            (when (>= write-fd 0) (%close write-fd))
            (when (>= read-fd 0) (%close read-fd))))))))

#- (and sbcl x86-64 linux)
(defun spawn-process (command &key (flags +spawn-reset-signals+)
                                   (priority 0)
                                   argv0
                                   chdir
                                   fd-ops
                                   openat-ops
                                   devnull-path
                                   nohup-path1
                                   nohup-path2
                                   (environment nil env-supplied-p)
                                   (default-sigmask 0)
                                   (ignore-sigmask 0)
                                   (block-sigmask 0)
                                   exec-context
                                   (wait nil))
  "Portable fallback spawner using FORK-SINGLE-THREADED and status pipe.
See the x86-64 Linux SPAWN-PROCESS docstring for the WAIT and return contract."
  (multiple-value-bind (prog-oct argv-octs eff-ign)
      (%validate-spawn-inputs command argv0 flags default-sigmask
                              ignore-sigmask block-sigmask)
    (sb-alien:with-alien ((pipe-fds (array sb-alien:int 2))
                          (pkt (array (sb-alien:unsigned 8) 8)))
      (let ((pipe-sap (sb-alien:alien-sap pipe-fds))
            (pkt-sap (sb-alien:alien-sap pkt))
            (read-fd -1)
            (write-fd -1)
            (pool nil))
        (multiple-value-bind (rfd wfd perr) (%open-status-pipe pipe-sap)
          (when (< rfd 0)
            (return-from spawn-process (values nil :pipe perr nil)))
          (setf read-fd rfd write-fd wfd))
        (flet ((write-pkt (stage code warn-p)
                 (setf (sb-sys:signed-sap-ref-32 pkt-sap 0)
                       (logior stage (if warn-p +spawn-pkt-warning+ 0))
                       (sb-sys:signed-sap-ref-32 pkt-sap 4) code)
                 (%write write-fd pkt-sap 8)))
          (unwind-protect
               (multiple-value-bind
                     (cand-sap argv-sap envp-sap sh-path-sap sh-argv-sap
                      next-pool)
                   (%alloc-exec-tables prog-oct argv-octs environment
                                       env-supplied-p pool)
                 (setf pool next-pool)
                 (let ((pid (fork-single-threaded)))
                   (cond
                     ((< pid 0)
                      (return-from spawn-process (values nil :fork (errno) nil)))
                     ((zerop pid)
                      (when (>= read-fd 0) (%close read-fd))
                      (handler-case
                          (progn
                            (when (logtest flags +spawn-setpgid+)
                              (when (< (%setpgid 0 0) 0)
                                (write-pkt +spawn-stage-setpgid+ (errno) nil)
                                (sb-ext:exit :code 125 :abort t)))
                            (when (and (logtest flags +spawn-open-devnull+)
                                       devnull-path)
                              (let ((fd (%open devnull-path 1 0)))
                                (when (< fd 0)
                                  (write-pkt +spawn-stage-devnull+ (errno) nil)
                                  (sb-ext:exit :code 125 :abort t))
                                (when (/= fd 0)
                                  (when (< (%dup2 fd 0) 0)
                                    (write-pkt +spawn-stage-dup2+ (errno) nil)
                                    (sb-ext:exit :code 125 :abort t))
                                  (%close fd))))
                            (when (and (logtest flags +spawn-open-nohup+)
                                       nohup-path1)
                              (let ((saved-umask (sb-posix:umask 0))
                                    (fd -1)
                                    (idx 0)
                                    (e1 0))
                                (unwind-protect
                                     (progn
                                       (setf fd (%open nohup-path1 #x441 #o600))
                                       (when (< fd 0)
                                         (setf e1 (errno))
                                         (if nohup-path2
                                             (progn
                                               (setf fd (%open nohup-path2 #x441 #o600)
                                                     idx 1)
                                               (when (< fd 0)
                                                 (let ((e2 (errno)))
                                                   (write-pkt +spawn-stage-open+ e1 t)
                                                   (write-pkt +spawn-stage-open+ e2 nil)
                                                   (sb-ext:exit :code 125 :abort t))))
                                             (progn
                                               (write-pkt +spawn-stage-open+ e1 nil)
                                               (sb-ext:exit :code 125 :abort t)))))
                                  (sb-posix:umask saved-umask))
                                (write-pkt +spawn-stage-nohup-file+ idx t)
                                (when (logtest flags +spawn-nohup-dup-stdout+)
                                  (when (/= fd 1) (%dup2 fd 1)))
                                (when (logtest flags +spawn-nohup-dup-stderr+)
                                  (when (/= fd 2) (%dup2 fd 2)))
                                (unless (or (and (= fd 1)
                                                 (logtest flags +spawn-nohup-dup-stdout+))
                                            (and (= fd 2)
                                                 (logtest flags +spawn-nohup-dup-stderr+)))
                                  (%close fd))))
                            (dolist (spec openat-ops)
                              (destructuring-bind (path oflags mode dst-fd) spec
                                (let ((saved-umask (sb-posix:umask 0))
                                      (fd -1))
                                  (unwind-protect
                                       (setf fd (%open path oflags mode))
                                    (sb-posix:umask saved-umask))
                                  (when (< fd 0)
                                    (write-pkt +spawn-stage-open+ (errno) nil)
                                    (sb-ext:exit :code 125 :abort t))
                                  (when (and (>= dst-fd 0) (/= fd dst-fd))
                                    (when (< (%dup2 fd dst-fd) 0)
                                      (%close fd)
                                      (write-pkt +spawn-stage-dup2+ (errno) nil)
                                      (sb-ext:exit :code 125 :abort t))
                                    (%close fd)))))
                            (dolist (pair fd-ops)
                              (let ((src (car pair))
                                    (dst (cdr pair)))
                                (if (= src dst)
                                    (sb-posix:fcntl src sb-posix:f-setfd 0)
                                    (when (< (%dup2 src dst) 0)
                                      (write-pkt +spawn-stage-dup2+ (errno) nil)
                                      (sb-ext:exit :code 125 :abort t)))))
                            (when chdir
                              (handler-case (sb-posix:chdir chdir)
                                (sb-posix:syscall-error (c)
                                  (write-pkt +spawn-stage-chdir+
                                             (sb-posix:syscall-errno c) nil)
                                  (sb-ext:exit :code 125 :abort t))))
                            (when (logtest flags +spawn-set-priority+)
                              (clear-errno)
                              (when (= (%setpriority 0 0 priority) -1)
                                (let ((e (errno)))
                                  (cond
                                    ((or (= e sb-posix:eacces)
                                         (= e sb-posix:eperm))
                                     (write-pkt +spawn-stage-setpriority+ e t))
                                    (t
                                     (write-pkt +spawn-stage-setpriority+ e nil)
                                     (sb-ext:exit :code 125 :abort t))))))
                            (when exec-context
                              (let ((con-fd (%open "/proc/thread-self/attr/exec" 1 0)))
                                (when (< con-fd 0)
                                  (setf con-fd (%open "/proc/self/attr/exec" 1 0)))
                                (when (< con-fd 0)
                                  (write-pkt +spawn-stage-setexeccon+ (errno) nil)
                                  (sb-ext:exit :code 125 :abort t))
                                (let* ((coct (%assert-no-nuls (%arg->octets exec-context)
                                                              "exec-context"))
                                       (cbuf (make-array (1+ (length coct))
                                                         :element-type '(unsigned-byte 8)
                                                         :initial-element 0)))
                                  (replace cbuf coct)
                                  (multiple-value-bind (nw werr)
                                      (sb-sys:with-pinned-objects (cbuf)
                                        (loop for n = (%write con-fd
                                                              (sb-sys:vector-sap cbuf)
                                                              (length cbuf))
                                              for e = (if (< n 0) (errno) 0)
                                              while (and (< n 0) (= e sb-posix:eintr))
                                              finally (return (values n e))))
                                    (%close con-fd)
                                    (unless (= nw (length cbuf))
                                      (write-pkt +spawn-stage-setexeccon+
                                                 (if (< nw 0) werr sb-posix:eio)
                                                 nil)
                                      (sb-ext:exit :code 125 :abort t))))))
                            (when (logtest flags +spawn-reset-signals+)
                              (sb-alien:with-alien ((old (array (sb-alien:unsigned 8) 152)))
                                (let ((old-sap (sb-alien:alien-sap old)))
                                  (loop for s from 1 to 64
                                        when (and (/= s 9) (/= s 19)
                                                  (zerop (%sigaction s (sb-sys:int-sap 0)
                                                                     old-sap)))
                                          do (let ((h (sb-sys:sap-int
                                                       (sb-sys:sap-ref-sap old-sap 0))))
                                               (when (> h 1)
                                                 (%signal s (sb-sys:int-sap 0))))))))
                            (loop for s from 1 to 64
                                  when (and (/= s 9) (/= s 19)
                                            (logbitp (1- s) default-sigmask))
                                    do (%signal s (sb-sys:int-sap 0)))
                            (loop for s from 1 to 64
                                  when (and (/= s 9) (/= s 19)
                                            (logbitp (1- s) eff-ign))
                                    do (%signal s (sb-sys:int-sap 1)))
                            (when (plusp block-sigmask)
                              (sb-alien:with-alien ((bmask (array (sb-alien:unsigned 64) 16)))
                                (let ((bsap (sb-alien:alien-sap bmask)))
                                  (%sigemptyset bsap)
                                  (loop for s from 1 to 64
                                        when (logbitp (1- s) block-sigmask)
                                          do (%sigaddset bsap s))
                                  (when (< (%sigprocmask 0 bsap (sb-sys:int-sap 0)) 0)
                                    (write-pkt +spawn-stage-sigmask+ (errno) nil)
                                    (sb-ext:exit :code 125 :abort t)))))
                            (let ((saved-err nil)
                                  (final-err nil))
                              (loop for i of-type fixnum from 0
                                    for cpath = (sb-sys:sap-ref-sap
                                                 cand-sap (* i sb-vm:n-word-bytes))
                                    until (zerop (sb-sys:sap-int cpath))
                                    do (%execve cpath argv-sap envp-sap)
                                       (let ((e (errno)))
                                         (cond
                                           ((= e sb-posix:enoexec)
                                            (setf (sb-sys:sap-ref-sap
                                                   sh-argv-sap sb-vm:n-word-bytes)
                                                  cpath)
                                            (%execve sh-path-sap sh-argv-sap envp-sap)
                                            (setf final-err (errno))
                                            (return))
                                           ((= e sb-posix:enoent))
                                           ((or (= e sb-posix:enotdir)
                                                (= e sb-posix:eacces))
                                            (unless saved-err
                                              (setf saved-err e)))
                                           (t
                                            (setf final-err e)
                                            (return)))))
                              (let ((err (or final-err saved-err sb-posix:enoent)))
                                (write-pkt +spawn-stage-execve+ err nil)
                                (sb-ext:exit :code (if (= err sb-posix:enoent)
                                                       127 126)
                                             :abort t))))
                        (error ()
                          (sb-ext:exit :code 125 :abort t))))
                     (t
                      (dolist (a pool)
                        (sb-alien:free-alien a))
                      (setf pool nil)
                      (when (>= write-fd 0) (%close write-fd) (setf write-fd -1))
                      (multiple-value-bind (warnings fatal-stage fatal-errno)
                          (%drain-status-pipe read-fd pkt-sap)
                        (cond
                          (fatal-stage
                           (wait-process pid)
                           (values nil fatal-stage fatal-errno warnings))
                          (wait
                           (multiple-value-bind (status sig werr)
                               (wait-process pid)
                             (values status sig werr warnings)))
                          (t
                           (values pid nil nil warnings))))))))
            (dolist (a pool)
              (sb-alien:free-alien a))
            (when (>= write-fd 0) (%close write-fd))
            (when (>= read-fd 0) (%close read-fd))))))))

;;; spawn.cl ends here
