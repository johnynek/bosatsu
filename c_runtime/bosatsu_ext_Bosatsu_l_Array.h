#ifndef BOSATSU_EXT_BOSATSU_L_ARRAY_H
#define BOSATSU_EXT_BOSATSU_L_ARRAY_H

#include "bosatsu_runtime.h"

BValue bsts_glob_Bosatsu_l_Array_l_empty__Array(void);

BValue bsts_glob_Bosatsu_l_Array_l_oversized__range(BValue n);

BValue bsts_glob_Bosatsu_l_Array_l_tabulate__Array(BValue n, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_list__to__Array(BValue items);

BValue bsts_glob_Bosatsu_l_Array_l_array__to__List(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_length__Array(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_get__map__Array(BValue array, BValue index, BValue default_fn, BValue map_fn);

BValue bsts_glob_Bosatsu_l_Array_l_get__or__Array(BValue array, BValue index, BValue default_fn);

BValue bsts_glob_Bosatsu_l_Array_l_foldl__with__index__Array(BValue array, BValue init, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_foldl__Array(BValue array, BValue init, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_foldr__Array(BValue array, BValue fn, BValue init);

BValue bsts_glob_Bosatsu_l_Array_l_map__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_map__with__index__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_filter__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_flat__map__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_zip__map__Array(BValue left, BValue right, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_zip__foldl__Array(BValue left, BValue right, BValue init, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_zip__sumf__Array(BValue left, BValue right, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_sumf__Array(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_sumsqf__Array(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_dotf__Array(BValue left, BValue right);

BValue bsts_glob_Bosatsu_l_Array_l_set__or__self__Array(BValue array, BValue index, BValue value);
BValue bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(BValue array, BValue index, BValue item);
BValue bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(BValue array, BValue index);
BValue bsts_glob_Bosatsu_l_Array_l_append__Array(BValue array, BValue item);

BValue bsts_glob_Bosatsu_l_Array_l_sort__Array(BValue array, BValue cmp_fn);

BValue bsts_glob_Bosatsu_l_Array_l_concat__all__Array(BValue arrays);

BValue bsts_glob_Bosatsu_l_Array_l_slice__Array(BValue array, BValue start, BValue end);

BValue bsts_glob_Bosatsu_l_Array_l_char__Array__to__String(BValue array);

#endif
