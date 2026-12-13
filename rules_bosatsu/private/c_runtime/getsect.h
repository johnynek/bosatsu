/* The part of <mach-o/getsect.h> that BDWGC uses, for macOS toolchains that
 * ship libSystem headers without it, such as zig's. Each declaration matches
 * the macOS SDK's; libSystem defines the functions. rules_bosatsu puts this
 * file only on BDWGC's own include path. */
#ifndef RULES_BOSATSU_MACH_O_GETSECT_H
#define RULES_BOSATSU_MACH_O_GETSECT_H

#include <mach-o/loader.h>

#ifdef __cplusplus
extern "C" {
#endif

extern unsigned long get_etext(void);
extern unsigned long get_end(void);
extern const struct section *getsectbynamefromheader(
    const struct mach_header *mhp, const char *segname, const char *sectname);
extern const struct section_64 *getsectbynamefromheader_64(
    const struct mach_header_64 *mhp, const char *segname,
    const char *sectname);

#ifdef __cplusplus
}
#endif

#endif
