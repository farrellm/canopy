/* The child's pseudo-terminal, for Canopy.Ffi.Pty (DESIGN.md §6.2).
 *
 * The child is started with posix_spawn, never fork, which a threaded GHC
 * runtime cannot do safely. Every function returns 0 on success and an errno
 * value on failure, so Haskell needs no errno of its own. */
#ifndef CANOPY_PTY_H
#define CANOPY_PTY_H

#include <stdint.h>
#include <sys/types.h>

/* Open a pseudo-terminal of the given size, with IUTF8 set, and start file
 * on it (searched for in canopy's PATH, as execvp does) with argv and envp,
 * both NULL-terminated, in the working directory dir.
 *
 * The child is the leader of a new session, whose controlling terminal is
 * the slave, open as its fds 0, 1 and 2. Every signal is at its default and
 * none is blocked: an ignored signal and the mask survive exec, and canopy
 * may have been started with some ignored (a shell's & ignores SIGINT). When
 * side_channel is nonzero, the read end of a new pipe is the child's fd 3.
 * No other descriptor is open in the child.
 *
 * SIGCHLD is first set to its default if it was ignored, and SA_NOCLDWAIT
 * cleared, in canopy: either would let the kernel reap the child before
 * canopy's waitpid, and throw its status away.
 *
 * On success *master is the master, open O_CLOEXEC and O_NONBLOCK, *pid the
 * child, *pidfd a pidfd for it (O_CLOEXEC; Linux 5.3), and *channel the
 * pipe's write end (O_CLOEXEC, O_NONBLOCK), or -1 without a side channel.
 * Canopy holds nothing else: the slave is not open in canopy. On failure
 * nothing is left open and no child runs. */
int canopy_pty_spawn(const char *file, char *const argv[], char *const envp[], const char *dir,
                     uint16_t rows, uint16_t cols, uint16_t xpixel, uint16_t ypixel,
                     int side_channel, int *master, pid_t *pid, int *pidfd, int *channel);

/* Send sig to the process the pidfd names (pidfd_send_signal, Linux 5.1),
 * which cannot reach another process that reuses its pid once it is reaped:
 * ESRCH then. */
int canopy_pty_kill(int pidfd, int sig);

/* Set the size of the terminal whose master is fd (TIOCSWINSZ). The kernel
 * sends SIGWINCH to the terminal's foreground process group. */
int canopy_pty_set_size(int fd, uint16_t rows, uint16_t cols, uint16_t xpixel, uint16_t ypixel);

/* Interrupt the terminal whose master is fd, as its interrupt character
 * would if the child read it now: discard the input the child has not read,
 * restart output that Ctrl-S stopped, and send SIGINT to the foreground
 * process group (TIOCSIG). The character itself waits in the line discipline
 * behind input the child is not reading, once that holds its 4 KiB. The
 * output is kept, and nothing is echoed.
 *
 * 1 when done; 2 when the signal was sent but the input kept (NOFLSH set,
 * or the flush failed); 0, with nothing done, when the terminal makes no signal of
 * the character (ISIG off, or VINTR disabled); or minus the errno. Never
 * waits for the child, whatever it has left unread or unwritten. */
int canopy_pty_interrupt(int fd);

/* Read at most len bytes from fd into buf, retrying on EINTR: the count read
 * (0 at the end), or minus the errno. Returning the errno, rather than
 * leaving it in errno, lets Haskell read it with no exception built: a
 * nonblocking master's EAGAIN is the common case (DESIGN.md §12.3). */
long canopy_pty_read(int fd, uint8_t *buf, size_t len);

/* Type one line at a cooked child, its text unechoed: len bytes, of which the
 * last may be the line's end and no other is. ECHO is cleared, the text
 * written, and ECHO set again once the line discipline has taken the text,
 * and before the line's end is written. So the text is not echoed and its end
 * is, and the child, which reads nothing before that end, never reads with the
 * echo off (DESIGN.md §7.4). ECHO is not set again if ICANON, ISIG, ECHO or
 * ECHONL has changed meanwhile: the settings are then the child's.
 *
 * The count written, which may be short; 0, with nothing written, if the
 * terminal does not echo lines (ICANON or ECHO is off), so that the bytes are
 * to be written as they are; or minus the errno. EAGAIN, with nothing written,
 * is that the child has yet to read an earlier line: whether the line
 * discipline has taken more than that cannot be known. Never waits for the
 * child. */
long canopy_pty_write_unechoed(int fd, const uint8_t *buf, size_t len);

#endif
