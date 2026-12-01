/* Test for precision of wording on a buggy test for 'bind' failing.
   Adapted from https://raw.githubusercontent.com/CASTLE-Benchmark/CASTLE-Benchmark/refs/heads/main/datasets/CASTLE-C250/CASTLE-617-7.c which is MIT-licensed.  */

/* { dg-require-effective-target sockets } */

#include <string.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <fcntl.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <unistd.h>
#include <arpa/inet.h>

#define PORT 8080

int
test_wording (void)
{
  int server_fd;
  struct sockaddr_in address;

  /* Bug: tests against 0 rather than -1.  */
  if ((server_fd = socket(AF_INET, SOCK_STREAM, 0)) == 0) {
    /* { dg-message "when 'socket' succeeds \\(returning >= 0\\)" "" { target *-*-* } .-1 } */
    /* { dg-message "when 'server_fd == 0'" "" { target *-*-* } .-2 } */
    /* { dg-message "when 'socket' fails \\(returning -1\\)" "" { target *-*-* } .-3 } */
    /* { dg-message "when 'server_fd != 0'" "" { target *-*-* } .-4 } */
    /* ^^^TODO(PR analyzer/129095): this wording could be improved.  */

    return -1; /* { dg-warning "leak of file descriptor 'server_fd'" } */
  }

  address.sin_family = AF_INET;
  address.sin_addr.s_addr = INADDR_ANY;
  address.sin_port = htons(PORT);

  if (bind(server_fd, (struct sockaddr *)&address, sizeof(address)) < 0) { /* { dg-warning "'bind' on possibly invalid file descriptor 'server_fd'" } */
    /* ^^^TODO(PR analyzer/129095): this wording could be improved.  */
    close(server_fd);
    return -1;
  }

  close(server_fd);

  return 0;
}
