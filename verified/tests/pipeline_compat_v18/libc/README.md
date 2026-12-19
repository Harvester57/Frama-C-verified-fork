# Wave 1D share/libc Reproducers and Controls

C reproducers and passing controls for all 7 Bucket 3 `share/libc` soundness fixes merged into [`../../libc_soundness_v18.patch`](../../libc_soundness_v18.patch):

| Defect | Header | Reproducer | Control |
| :--- | :--- | :--- | :--- |
| `#44` (`strlcat` contract) | `share/libc/string.h` | [`./bug_44_strlcat.c`](./bug_44_strlcat.c) | [`./ctl_44_strlcat.c`](./ctl_44_strlcat.c) |
| `#72` (`pclose` / `is_open_pipe`) | `share/libc/stdio.h` | [`./bug_72_pclose.c`](./bug_72_pclose.c) | [`./ctl_72_pclose.c`](./ctl_72_pclose.c) |
| `#93` (`realpath` behaviors) | `share/libc/stdlib.h` | [`./bug_93_realpath.c`](./bug_93_realpath.c) | [`./ctl_93_realpath.c`](./ctl_93_realpath.c) |
| `#96` (`freopen` / `fdopen` assigns) | `share/libc/stdio.h` | [`./bug_96_freopen.c`](./bug_96_freopen.c) | [`./ctl_96_freopen.c`](./ctl_96_freopen.c) |
| `#97` (`iconv.h` `\from` / `\result` / assigns) | `share/libc/iconv.h` | [`./bug_97_iconv.c`](./bug_97_iconv.c) | [`./ctl_97_iconv.c`](./ctl_97_iconv.c) |
| `#101` (`format_length` `reads` clause) | `share/libc/stdio.h` | [`./bug_101_format_length.c`](./bug_101_format_length.c) | [`./ctl_101_format_length.c`](./ctl_101_format_length.c) |
| `#102` (`wformat_length` `reads` clause) | `share/libc/wchar.h` | [`./bug_102_wformat_length.c`](./bug_102_wformat_length.c) | [`./ctl_102_wformat_length.c`](./ctl_102_wformat_length.c) |
