/* See tendril_tty.h. */
#include "tendril_tty.h"

#include <sys/ioctl.h>

uint64_t tendril_tty_size(int fd) {
  struct winsize ws;
  if (ioctl(fd, TIOCGWINSZ, &ws) != 0) {
    return UINT64_MAX;
  }
  return (uint64_t)ws.ws_row | (uint64_t)ws.ws_col << 16 | (uint64_t)ws.ws_xpixel << 32 |
         (uint64_t)ws.ws_ypixel << 48;
}
