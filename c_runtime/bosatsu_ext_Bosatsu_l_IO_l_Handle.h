#include "bosatsu_runtime.h"

BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_stdin(void);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_stdout(void);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_stderr(void);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_read__utf8(BValue h, BValue max_chars);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_write__utf8(BValue h, BValue s);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_read__bytes(BValue h, BValue max_bytes);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_write__bytes(BValue h, BValue bytes);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_read__all__bytes(BValue h, BValue chunk_size);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_copy__bytes(BValue src, BValue dst, BValue chunk_size, BValue max_total);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_flush(BValue h);
BValue ___bsts_g_Bosatsu_l_IO_l_Handle_l_close(BValue h);
