/* The window size of a terminal, for Tendril.Term.Tty (DESIGN.md §5.7).
 *
 * TIOCGWINSZ fills in a struct, which Haskell would read through a pointer;
 * tendril holds no raw pointer (§10.6), so the four fields come back packed
 * into one integer instead. */
#ifndef TENDRIL_TTY_H
#define TENDRIL_TTY_H

#include <stdint.h>

/* The size of the terminal open on fd: its rows in bits 0-15, its columns in
 * 16-31, its width in pixels in 32-47 and its height in pixels in 48-63, as
 * the kernel holds them. UINT64_MAX when the ioctl fails (fd is no
 * terminal). */
uint64_t tendril_tty_size(int fd);

#endif
