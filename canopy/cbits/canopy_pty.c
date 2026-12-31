/* See canopy_pty.h. */
#define _GNU_SOURCE /* posix_spawn_file_actions_add{chdir,closefrom}_np, ptsname_r */

#include "canopy_pty.h"

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <stdlib.h>
#include <sys/ioctl.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#include <termios.h>
#include <unistd.h>

/* GHC's runtime holds descriptors without O_CLOEXEC (a pipe, at 9.12.4), so
 * the child closes every descriptor above its own, which needs glibc 2.34's
 * addclosefrom_np. musl has none: DESIGN.md §14.2's open musl check. */
#if !defined(__GLIBC__) || !__GLIBC_PREREQ(2, 34)
#error "canopy_pty.c needs posix_spawn_file_actions_addclosefrom_np (glibc 2.34)"
#endif

/* The fd a side channel's read end has in the child (DESIGN.md §7.5). */
enum { CHANNEL_FD = 3 };

static void close_if_open(int fd) {
  if (fd >= 0) {
    close(fd);
  }
}

static int set_nonblocking(int fd) {
  int flags = fcntl(fd, F_GETFL);
  if (flags == -1 || fcntl(fd, F_SETFL, flags | O_NONBLOCK) == -1) {
    return errno;
  }
  return 0;
}

/* Canopy reaps each child with waitpid, which an ignored SIGCHLD or
 * SA_NOCLDWAIT defeats: the kernel then reaps children itself, and waitpid
 * waits for every child and fails with ECHILD. Both survive exec, so canopy
 * may have been started with them (DESIGN.md §6.2). Canopy installs no
 * SIGCHLD handler; a handler someone else installed is kept, without
 * SA_NOCLDWAIT. */
static int keep_children(void) {
  struct sigaction sa;
  if (sigaction(SIGCHLD, NULL, &sa) != 0) {
    return errno;
  }
  if (!(sa.sa_flags & SA_SIGINFO) && sa.sa_handler == SIG_IGN) {
    sa.sa_handler = SIG_DFL;
  } else if (!(sa.sa_flags & SA_NOCLDWAIT)) {
    return 0;
  }
  sa.sa_flags &= ~SA_NOCLDWAIT;
  return sigaction(SIGCHLD, &sa, NULL) == 0 ? 0 : errno;
}

int canopy_pty_kill(int pidfd, int sig) {
  return syscall(SYS_pidfd_send_signal, pidfd, sig, NULL, 0) == 0 ? 0 : errno;
}

int canopy_pty_set_size(int fd, uint16_t rows, uint16_t cols, uint16_t xpixel, uint16_t ypixel) {
  struct winsize ws = {.ws_row = rows, .ws_col = cols, .ws_xpixel = xpixel, .ws_ypixel = ypixel};
  return ioctl(fd, TIOCSWINSZ, &ws) == 0 ? 0 : errno;
}

/* Open the master's slave, for canopy alone: not as its controlling terminal,
 * and not for a child started meanwhile. */
static int open_slave(int fd) {
  return ioctl(fd, TIOCGPTPEER, O_RDWR | O_NOCTTY | O_CLOEXEC);
}

int canopy_pty_interrupt(int fd) {
  struct termios t;
  if (tcgetattr(fd, &t) != 0) {
    return -errno;
  }
  if (!(t.c_lflag & ISIG) || t.c_cc[VINTR] == _POSIX_VDISABLE) {
    return 0;
  }
  int discarded = 0;
  if (!(t.c_lflag & NOFLSH)) {
    /* What is on its way to the line discipline, then what it holds. Only a
     * flush of the slave reaches the latter, so it is opened for that alone.
     * Not tcsetattr's TCSAFLUSH on the master, which waits for a child that
     * is blocked writing. A flush that fails does not stop the signal. */
    tcflush(fd, TCOFLUSH);
    int slave = open_slave(fd);
    if (slave != -1) {
      discarded = tcflush(slave, TCIFLUSH) == 0;
      close(slave);
    }
  }
  if ((t.c_iflag & IXON) && t.c_cc[VSTART] != _POSIX_VDISABLE) {
    /* The interrupt character also restarts output that Ctrl-S stopped, and
     * TIOCSIG does not. Nothing else does from here (TCOON undoes only a
     * TCOOFF), so the start character is typed; the line discipline consumes
     * it. A write that fails does not stop the signal either. */
    ssize_t n = write(fd, &t.c_cc[VSTART], 1);
    (void)n;
  }
  if (ioctl(fd, TIOCSIG, SIGINT) != 0) {
    return -errno;
  }
  return discarded ? 1 : 2;
}

long canopy_pty_read(int fd, uint8_t *buf, size_t len) {
  for (;;) {
    ssize_t n = read(fd, buf, len);
    if (n >= 0) {
      return (long)n;
    }
    if (errno != EINTR) {
      return -(long)errno;
    }
  }
}

/* Wait until the line discipline has taken what was written to the master,
 * which a worker of the kernel's hands it after the write returns. A poll of
 * the slave does that, if it finds nothing for the child to read. 1 if there
 * is something, when what the line discipline has taken is not known; 0 if
 * not; -1 with errno. */
static int unread_after_flush(int slave) {
  struct pollfd p = {.fd = slave, .events = POLLIN};
  int n;
  do {
    n = poll(&p, 1, 0);
  } while (n == -1 && errno == EINTR);
  return n == -1 ? -1 : (p.revents & POLLIN) != 0;
}

/* Write as much as there is room for: the count, and the errno in *err if it
 * is short. */
static size_t write_some(int fd, const uint8_t *buf, size_t len, int *err) {
  size_t done = 0;
  while (done < len) {
    ssize_t n = write(fd, buf + done, len - done);
    if (n > 0) {
      done += (size_t)n;
    } else if (n == 0 || errno != EINTR) {
      *err = n == 0 ? EAGAIN : errno;
      break;
    }
  }
  return done;
}

long canopy_pty_write_unechoed(int fd, const uint8_t *buf, size_t len) {
  /* What a child that takes its terminal over changes. The same settings as
   * echoingAgain's in Canopy.Child.Pty, which must agree. */
  const tcflag_t watched = ICANON | ISIG | ECHO | ECHONL;
  struct termios t;
  if (tcgetattr(fd, &t) != 0) {
    return -(long)errno;
  }
  if (len == 0 || !(t.c_lflag & ICANON) || !(t.c_lflag & ECHO)) {
    return 0;
  }
  /* Canopy holds the slave open for this call alone, or the terminal would
   * not hang up when the child exits. */
  int slave = open_slave(fd);
  if (slave == -1) {
    return -(long)errno;
  }
  int err = 0;
  size_t done = 0;
  size_t text = buf[len - 1] == '\r' || buf[len - 1] == '\n' ? len - 1 : len;
  int unread = unread_after_flush(slave);
  if (unread != 0) {
    err = unread == 1 ? EAGAIN : errno;
    goto out;
  }
  /* Again: that may have waited a while, and the child, which has read its
   * last line, may have changed its settings, which are not to be undone. */
  if (tcgetattr(fd, &t) != 0) {
    err = errno;
    goto out;
  }
  if (!(t.c_lflag & ICANON) || !(t.c_lflag & ECHO)) {
    goto out;
  }
  if (text > 0) {
    tcflag_t before = t.c_lflag;
    t.c_lflag &= ~(tcflag_t)ECHO;
    if (tcsetattr(fd, TCSANOW, &t) != 0) {
      err = errno;
      goto out;
    }
    done = write_some(fd, buf, text, &err);
    unread_after_flush(slave);
    struct termios now;
    if (tcgetattr(fd, &now) == 0 && (now.c_lflag & watched) == (before & watched & ~(tcflag_t)ECHO)) {
      now.c_lflag |= ECHO;
      tcsetattr(fd, TCSANOW, &now);
    }
  }
  if (done == text && text < len) {
    done += write_some(fd, buf + text, 1, &err);
  }
out:
  close(slave);
  return done > 0 ? (long)done : -(long)err;
}

/* Open the master, unlocked, sized, with IUTF8 set (canopy sends UTF-8, and
 * a cooked child's line discipline erases a whole character only with it),
 * and write the slave's path into slave. */
static int open_master(uint16_t rows, uint16_t cols, uint16_t xpixel, uint16_t ypixel, int *out,
                       char *slave, size_t slave_len) {
  /* O_CLOEXEC at the open, not after it: another thread may spawn between. */
  int fd = posix_openpt(O_RDWR | O_NOCTTY | O_CLOEXEC);
  if (fd == -1) {
    return errno;
  }
  int err;
  struct termios t;
  if (grantpt(fd) != 0 || unlockpt(fd) != 0) {
    goto fail_errno;
  }
  if ((err = ptsname_r(fd, slave, slave_len)) != 0 || (err = set_nonblocking(fd)) != 0 ||
      (err = canopy_pty_set_size(fd, rows, cols, xpixel, ypixel)) != 0) {
    goto fail;
  }
  /* On Linux a master's termios are its slave's. */
  if (tcgetattr(fd, &t) != 0) {
    goto fail_errno;
  }
  t.c_iflag |= IUTF8;
  if (tcsetattr(fd, TCSANOW, &t) != 0) {
    goto fail_errno;
  }
  *out = fd;
  return 0;

fail_errno:
  err = errno;
fail:
  close(fd);
  return err;
}

/* A pipe for the side channel: the read end for the child and the write end
 * canopy's, nonblocking. Both O_CLOEXEC. A read end that is 3 already is
 * kept: since glibc 2.29 a dup2 action onto the same fd clears its
 * FD_CLOEXEC in the child. */
static int open_channel(int *read_end, int *write_end) {
  int fds[2];
  if (pipe2(fds, O_CLOEXEC) != 0) {
    return errno;
  }
  int err = set_nonblocking(fds[1]);
  if (err != 0) {
    close(fds[0]);
    close(fds[1]);
    return err;
  }
  *read_end = fds[0];
  *write_end = fds[1];
  return 0;
}

int canopy_pty_spawn(const char *file, char *const argv[], char *const envp[], const char *dir,
                     uint16_t rows, uint16_t cols, uint16_t xpixel, uint16_t ypixel,
                     int side_channel, int *master, pid_t *pid, int *pidfd, int *channel) {
  int err = keep_children();
  if (err != 0) {
    return err;
  }
  char slave[PATH_MAX];
  int m = -1;
  err = open_master(rows, cols, xpixel, ypixel, &m, slave, sizeof slave);
  if (err != 0) {
    return err;
  }
  int read_end = -1;
  int write_end = -1;
  if (side_channel && (err = open_channel(&read_end, &write_end)) != 0) {
    close(m);
    return err;
  }

  posix_spawn_file_actions_t actions;
  posix_spawnattr_t attr;
  if ((err = posix_spawn_file_actions_init(&actions)) != 0) {
    goto out_fds;
  }
  if ((err = posix_spawnattr_init(&attr)) != 0) {
    goto out_actions;
  }

  sigset_t all;
  sigset_t none;
  sigfillset(&all);
  sigemptyset(&none);

  /* The channel first: opening the slave as fd 0 would close a read end that
   * happened to be 0. Then the slave, opened by path after the setsid that
   * SETSID does before the file actions, which makes it the controlling
   * terminal; then every descriptor above the child's own is closed, and the
   * working directory set (the slave's path is absolute). */
  if ((read_end >= 0 &&
       (err = posix_spawn_file_actions_adddup2(&actions, read_end, CHANNEL_FD)) != 0) ||
      (err = posix_spawn_file_actions_addopen(&actions, STDIN_FILENO, slave, O_RDWR, 0)) != 0 ||
      (err = posix_spawn_file_actions_adddup2(&actions, STDIN_FILENO, STDOUT_FILENO)) != 0 ||
      (err = posix_spawn_file_actions_adddup2(&actions, STDIN_FILENO, STDERR_FILENO)) != 0 ||
      (err = posix_spawn_file_actions_addclosefrom_np(
           &actions, read_end >= 0 ? CHANNEL_FD + 1 : STDERR_FILENO + 1)) != 0 ||
      (err = posix_spawn_file_actions_addchdir_np(&actions, dir)) != 0 ||
      (err = posix_spawnattr_setflags(&attr, POSIX_SPAWN_SETSID | POSIX_SPAWN_SETSIGDEF |
                                                 POSIX_SPAWN_SETSIGMASK)) != 0 ||
      (err = posix_spawnattr_setsigdefault(&attr, &all)) != 0 ||
      (err = posix_spawnattr_setsigmask(&attr, &none)) != 0) {
    goto out_attr;
  }

  err = posix_spawnp(pid, file, &actions, &attr, argv, envp);
  if (err == 0) {
    /* The child is not reaped until canopy waits for it, so its pid is still
     * its own here. pidfd_open's descriptor is O_CLOEXEC. */
    int fd = (int)syscall(SYS_pidfd_open, *pid, 0);
    if (fd == -1) {
      err = errno;
      kill(*pid, SIGKILL);
      while (waitpid(*pid, NULL, 0) == -1 && errno == EINTR) {
      }
    } else {
      *pidfd = fd;
    }
  }

out_attr:
  posix_spawnattr_destroy(&attr);
out_actions:
  posix_spawn_file_actions_destroy(&actions);
out_fds:
  close_if_open(read_end);
  if (err != 0) {
    close(m);
    close_if_open(write_end);
    return err;
  }
  *master = m;
  *channel = write_end;
  return 0;
}
