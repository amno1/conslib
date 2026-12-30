;;; filesystems.cl -- the file system types of Linux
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

;;; The magic numbers that statfs gives, with the names coreutils has for them,
;;; and which of them coreutils takes to be remote.

;;; Code:

(in-package #:conslib.filesystems)

(declaim (optimize (speed 3) (safety 1)))

(defparameter *filesystem-names*
  (let ((ht (make-hash-table :test #'eql)))
    (loop for (magic . name)
            in '((#x5A3C69F0 . "aafs") (#x61636673 . "acfs")
                 (#xADF5 . "adfs") (#xADFF . "affs") (#x5346414F . "afs")
                 (#x09041934 . "anon-inode FS") (#x61756673 . "aufs")
                 (#x0187 . "autofs") (#x13661366 . "balloon-kvm-fs")
                 (#xCA451A4E . "bcachefs") (#x42465331 . "befs")
                 (#x62646576 . "bdevfs") (#x1BADFACE . "bfs")
                 (#x6C6F6F70 . "binderfs") (#xCAFE4A11 . "bpf_fs")
                 (#x42494E4D . "binfmt_misc") (#x9123683E . "btrfs")
                 (#x73727279 . "btrfs_test") (#x00C36400 . "ceph")
                 (#x0027E0EB . "cgroupfs") (#x63677270 . "cgroup2fs")
                 (#xFF534D42 . "cifs") (#x73757245 . "coda")
                 (#x012FF7B7 . "coh") (#x62656570 . "configfs")
                 (#x28CD3D45 . "cramfs") (#x453DCD28 . "cramfs-wend")
                 (#x64646178 . "daxfs") (#x64626720 . "debugfs")
                 (#x1373 . "devfs") (#x454D444D . "devmem")
                 (#x1CD1 . "devpts") (#x444D4142 . "dma-buf-fs")
                 (#xF15F . "ecryptfs") (#xDE5E81E4 . "efivarfs")
                 (#x00414A53 . "efs") (#xE0F5E1E2 . "erofs")
                 (#x2011BAB0 . "exfat") (#x45584653 . "exfs")
                 (#x5DF5 . "exofs") (#x137D . "ext") (#xEF53 . "ext2/ext3")
                 (#xEF51 . "ext2") (#xF2F52010 . "f2fs")
                 (#x4641494C . "failfs") (#x4006 . "fat")
                 (#x19830326 . "fhgfs") (#x65735546 . "fuse")
                 (#x65735543 . "fusectl") (#x0BAD1DEA . "futexfs")
                 (#x01161970 . "gfs/gfs2") (#x47504653 . "gpfs")
                 (#x474D454D . "guest-memfd") (#x4244 . "hfs")
                 (#x482B . "hfs+") (#x4858 . "hfsx") (#x00C0FFEE . "hostfs")
                 (#xF995E849 . "hpfs") (#x958458F6 . "hugetlbfs")
                 (#x11307854 . "inodefs") (#x013111A8 . "ibrix")
                 (#x2BAD1DEA . "inotifyfs") (#x9660 . "isofs")
                 (#x4004 . "isofs") (#x4000 . "isofs") (#x07C0 . "jffs")
                 (#x72B6 . "jffs2") (#x3153464A . "jfs")
                 (#x6B414653 . "k-afs") (#xC97E8168 . "logfs")
                 (#x0BD00BD0 . "lustre") (#x5346314D . "m1fs")
                 (#x137F . "minix") (#x138F . "minix (30 char.)")
                 (#x2468 . "minix v2") (#x2478 . "minix v2 (30 char.)")
                 (#x4D5A . "minix3") (#x19800202 . "mqueue")
                 (#x4D44 . "msdos") (#x564C . "novell") (#x6969 . "nfs")
                 (#x6E667364 . "nfsd") (#x3434 . "nilfs")
                 (#x6E736673 . "nsfs") (#x5346544E . "ntfs")
                 (#x4E554C4C . "nullfs") (#x9FA1 . "openprom")
                 (#x7461636F . "ocfs2") (#x794C7630 . "overlayfs")
                 (#xAAD7AAEA . "panfs") (#x50494446 . "pidfs")
                 (#x50495045 . "pipefs") (#xC7571590 . "ppc-cmm-fs")
                 (#x7C7C6673 . "prl_fs") (#x9FA0 . "proc")
                 (#x6165676C . "pstorefs") (#x002F . "qnx4")
                 (#x68191122 . "qnx6") (#x858458F6 . "ramfs")
                 (#x07655821 . "rdt") (#x52654973 . "reiserfs")
                 (#x7275 . "romfs") (#x67596969 . "rpc_pipefs")
                 (#x5DCA2DF5 . "sdcardfs") (#x5345434D . "secretmem")
                 (#x73636673 . "securityfs") (#xF97CFF8C . "selinux")
                 (#x43415D53 . "smackfs") (#x517B . "smb")
                 (#xFE534D42 . "smb2") (#xBEEFDEAD . "snfs")
                 (#x534F434B . "sockfs") (#x73717368 . "squashfs")
                 (#x62656572 . "sysfs") (#x012FF7B6 . "sysv2")
                 (#x012FF7B5 . "sysv4") (#x01021994 . "tmpfs")
                 (#x74726163 . "tracefs") (#x24051905 . "ubifs")
                 (#x15013346 . "udf") (#x00011954 . "ufs")
                 (#x54190100 . "ufs") (#x9FA2 . "usbdevfs")
                 (#x01021997 . "v9fs") (#x786F4256 . "vboxsf")
                 (#xBACBACBC . "vmhgfs") (#xA501FCF5 . "vxfs")
                 (#x565A4653 . "vzfs") (#x53464846 . "wslfs")
                 (#xABBA1974 . "xenfs") (#x012FF7B4 . "xenix")
                 (#x58465342 . "xfs") (#x012FD16D . "xia")
                 (#x0033 . "z3fold") (#x2FC12FC1 . "zfs")
                 (#x5A4F4653 . "zonefs") (#x58295829 . "zsmallocfs"))
          do (setf (gethash magic ht) name))
    ht))

;; Others may change the files on these, and then the kernel does not tell.
(defparameter *remote-filesystems*
  '(#x0BD00BD0 #x013111A8 #x01161970 #x19830326 #x4641494C #x47504653
    #x474D454D #x5346414F #x0000564C #x61636673 #x61756673 #x6B414653
    #x00006969 #x6E667364 #x4E554C4C #x7461636F #x794C7630 #xAAD7AAEA
    #x50495045 #x7C7C6673 #x0000517B #xFE534D42 #xBEEFDEAD #x786F4256
    #xBACBACBC #xA501FCF5 #x65735543 #x65735546 #x73757245 #xFF534D42
    #x00C36400))

(defun filesystem-name (magic)
  "Return the name of the file system type MAGIC, or NIL if it is unknown."
  (gethash magic *filesystem-names*))

(defun local-filesystem-p (magic)
  "True if the file system type MAGIC is one that is known to be local."
  (and (filesystem-name magic)
       (not (member magic *remote-filesystems*))))

;;; filesystems.cl ends here
