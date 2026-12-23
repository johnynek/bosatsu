#include "bosatsu_runtime.h"

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(void);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout(void);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_stderr(void);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(BValue h, BValue max_chars);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(BValue h, BValue s);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(BValue h, BValue max_bytes);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(BValue h, BValue bytes);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(BValue h, BValue chunk_size);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_copy__bytes(BValue src, BValue dst, BValue chunk_size, BValue max_total);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_flush(BValue h);
BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_close(BValue h);
