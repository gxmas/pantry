/* The width of a terminal, for Pantry.Color.widthFor. */

#ifndef _WIN32
#include <sys/ioctl.h>
#endif

/* Returns the number of columns of the terminal on fd, or -1 when fd
   isn't a terminal or the terminal doesn't say. */
int pantry_terminal_width(int fd)
{
#if defined(_WIN32) || !defined(TIOCGWINSZ)
  (void)fd;
  return -1;
#else
  struct winsize ws;
  if (ioctl(fd, TIOCGWINSZ, &ws) == -1 || ws.ws_col == 0)
    return -1;
  return ws.ws_col;
#endif
}
