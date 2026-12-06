/* Test.Tendril.Term.Tty: set a pseudo-terminal's window size, which tendril
 * itself never does. 0 on success, -1 on failure. */
#include <sys/ioctl.h>

int tendril_test_set_size(int fd, unsigned short rows, unsigned short cols,
                          unsigned short xpixel, unsigned short ypixel) {
  struct winsize ws = {.ws_row = rows, .ws_col = cols, .ws_xpixel = xpixel, .ws_ypixel = ypixel};
  return ioctl(fd, TIOCSWINSZ, &ws);
}
