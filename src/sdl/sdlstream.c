/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2025, SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

#ifdef __WINDOWS__
#include <winsock2.h>
/* <h/kernel.h> defines send() as sendPCE() */
static int
socket_send(SOCKET s, const char *buf, int len)
{ return send(s, buf, len, 0);
}
#else
#include <sys/socket.h>		/* must be first to avoid conflict on send() */
#endif
#include <h/kernel.h>
#include <h/unix.h>
#include <gra/graphical.h>
#include <txt/terminal.h>
#include <unx/process.h>
#include <unx/socket.h>
#include <unx/stream.h>
#include <errno.h>
#include "sdlstream.h"
#include "sdlinput.h"
#ifdef __WINDOWS__
#include "../msw/mswin.h"
#endif
#ifdef HAVE_POLL
#include <poll.h>
#endif

#ifndef SHUT_RD
#define SHUT_RD SD_RECEIVE
#define SHUT_WR SD_SEND
#endif

#ifdef __WINDOWS__
#define SOCK(fd) ((SOCKET)(fd))
#define closesock(fd) closesocket(SOCK(fd))
#else
#define SOCK(fd) ((int)(fd))
#define closesock(fd) close((int)(fd))
#endif

static bool
is_socket(Stream s)
{ return instanceOfObject(s, ClassSocket);
}

#ifdef __WINDOWS__
/* On Windows the fds of a process are Win32 handles: rdfd is the
 * overlapped read end of a pipe, wrfd a normal pipe handle.  See
 * openProcess() in msw/msprocess.c.
 */

static bool
is_process(Stream s)
{ return instanceOfObject(s, ClassProcess);
}

static void process_terminated(Process p, FDWatch *watch);
#endif

static FDWatch *
getStreamWatch(Stream s)
{ return s->ws_ref;
}

static void
setStreamWatch(Stream s, FDWatch *watch)
{ s->ws_ref = watch;
}


/* The input that made the watcher post an event may have been read in
 * the meantime by reapChildProcesses().  Then the read would block.
 */

static bool
stream_readable(Stream s)
{
#if defined(HAVE_POLL) && !defined(__WINDOWS__)
  struct pollfd pfd = { .fd = (int)s->rdfd, .events = POLLIN };

  return ( s->rdfd >= 0 && poll(&pfd, 1, 0) > 0 &&
	   (pfd.revents & (POLLIN|POLLHUP|POLLERR)) );
#else
  return true;
#endif
}

bool
sdl_stream_event(SDL_Event *event)
{ if ( event->type == MY_EVENT_FD_READY )
  { FDWatch *watch = event->user.data1;

    /* The slot may have been removed and reused while this event was
       queued.  Taking it over would steal the new owner's pending state,
       so its own event is dropped and its input is never processed.
       Only compare: data2 may point to a freed object. */
    if ( event->user.data2 != watch->userdata )
      return true;
    if ( !cmp_and_set_watch(watch, WATCH_PENDING, WATCH_PROCESSING) )
      return true;		/* watch was removed */

    if ( event->user.code != FD_READY_DISPATCH )
      DEBUG(NAME_stream, Cprintf("Data on %d (code = %d)\n",
				 watch->fd, event->user.code));

    if ( event->user.code == FD_READY_STREAM_INPUT )
    { Stream s = event->user.data2;
      if ( !onFlag(s, F_FREED|F_FREEING) && stream_readable(s) )
      { assert(instanceOfObject(s, ClassStream));
	pceMTLock();
	DEBUG(NAME_stream, Cprintf("handleInputStream(%s)\n", pp(s)));
	bool rc = handleInputStream(s);
	pceMTUnlock();
	if ( !rc )
	  ws_no_input_stream(s);
      }
      processed_fd_watch(watch);
    } else if ( event->user.code == FD_READY_STREAM_ACCEPT )
    { Socket s = event->user.data2;
      if ( !onFlag(s, F_FREED|F_FREEING) )
      { assert(instanceOfObject(s, ClassSocket));
	pceMTLock();
	acceptSocket(s);
	pceMTUnlock();
      }
      processed_fd_watch(watch);
    } else if ( event->user.code == FD_READY_CHILD )
    { pceMTLock();
#ifdef __WINDOWS__
      process_terminated(event->user.data2, watch);
#else
      reapChildProcesses(watch->fd);
#endif
      pceMTUnlock();
      processed_fd_watch(watch);
    } else if ( event->user.code == FD_READY_TERMINAL )
    { TerminalImage ti = event->user.data2;
      if ( !onFlag(ti, F_FREED|F_FREEING) )
      { assert(instanceOfObject(ti, ClassTerminalImage));
	FrameObj ofr = setUpdatingFrame(getFrameGraphical((Graphical)ti));
	receiveTerminalImage(ti);
	setUpdatingFrame(ofr);
      }
      processed_fd_watch(watch);
    }

    return true;
  }

  return false;
}

/**
 * Close the input side of the specified stream.
 *
 * @param s Pointer to the Stream object to close.
 */
void
ws_close_input_stream(Stream s)
{
#ifdef __WINDOWS__
  FDWatch *watch;

  /* The watcher thread may have a ReadFile() pending on the pipe.  Let
     it close the pipe when it is done with it. */
  if ( is_process(s) && (watch = getStreamWatch(s)) )
  { setStreamWatch(s, NULL);
    remove_fd_watch_and_close(watch);
    s->rdfd = -1;
  }
#endif
  ws_no_input_stream(s);

  if ( s->rdstream )
  { fclose(s->rdstream);
    s->rdstream = NULL;
  }

  if ( s->rdfd >= 0 )
  {
#ifdef __WINDOWS__
    if ( is_process(s) )
    { CloseHandle((HANDLE)s->rdfd);
      s->rdfd = -1;
      return;
    }
#endif
    if ( is_socket(s) )
    { /* A socket has one fd for both sides: the last side closes it */
      if ( s->wrfd == s->rdfd )
	shutdown(SOCK(s->rdfd), SHUT_RD);
      else
	closesock(s->rdfd);
    } else
      close((int)s->rdfd);
    s->rdfd = -1;
  }
}

/**
 * Close the output side of the specified stream.
 *
 * @param s Pointer to the Stream object to close.
 */
void
ws_close_output_stream(Stream s)
{ if ( s->wrfd >= 0 )
  {
#ifdef __WINDOWS__
    if ( is_process(s) )
    { CloseHandle((HANDLE)s->wrfd);
      s->wrfd = -1;
      return;
    }
#endif
    if ( is_socket(s) )
    { if ( s->rdfd == s->wrfd )	/* see ws_close_input_stream() */
	shutdown(SOCK(s->wrfd), SHUT_WR);
      else
	closesock(s->wrfd);
    } else
      close((int)s->wrfd);
    s->wrfd = -1;
  }
}

/**
 * Fully close the specified stream.
 *
 * @param s Pointer to the Stream object to close.
 */
void
ws_close_stream(Stream s)
{
}

/**
 * Prepare the stream to handle new input through messages.
 *
 * @param s Pointer to the Stream object.
 */
void
ws_input_stream(Stream s)
{ if ( s->rdfd >= 0 && !getStreamWatch(s) )
  { FDWatch *watch;
#ifdef __WINDOWS__
    if ( is_process(s) )
      watch = add_pipe_to_watch((HANDLE)s->rdfd, FD_READY_STREAM_INPUT, s);
    else if ( is_socket(s) )
      watch = add_socket_to_watch(SOCK(s->rdfd), FD_READY_STREAM_INPUT, s);
    else
      return;			/* other handles are not waitable */
#else
    watch = add_socket_to_watch(SOCK(s->rdfd), FD_READY_STREAM_INPUT, s);
#endif
    DEBUG(NAME_stream,
	  Cprintf("Registered %s for async input (fd=%d)\n",
		  pp(s), s->rdfd));
    setStreamWatch(s, watch);
  }
}

/**
 * Unprepare the stream.
 *
 * @param s Pointer to the Stream object.
 */
void
ws_no_input_stream(Stream s)
{ FDWatch *watch = getStreamWatch(s);
  if ( watch )
  { remove_fd_watch(watch);
    DEBUG(NAME_stream,
	  Cprintf("Un-registered %s for async input\n", pp(s)));
    setStreamWatch(s, NULL);
  }
}

/**
 * Begin listening on the specified socket for incoming connections or data.
 *
 * @param s Pointer to the Socket object to monitor.
 */
void
ws_listen_socket(Socket s)
{ FDWatch *watch = add_socket_to_watch(SOCK(s->rdfd),
				       FD_READY_STREAM_ACCEPT, s);
  setStreamWatch((Stream)s, watch);
  DEBUG(NAME_stream,
	  Cprintf("Registered %s for async listen (fd=%d)\n",
		  pp(s), s->rdfd));
}

/**
 * Write raw data to the specified stream.
 *
 * @param s Pointer to the Stream object.
 * @param data Pointer to the data buffer.
 * @param len Number of bytes to write.
 * @return SUCCEED on success; otherwise, FAIL.
 */
status
ws_write_stream_data(Stream s, void *data, int len)
{ char *p = data;

  if ( s->wrfd < 0 )
    return errorPce(s, NAME_notOpen);

  while( len > 0 )		/* write() may be partial, e.g., on a pipe */
  {
#ifdef __WINDOWS__
    if ( is_process(s) )
    { DWORD n;

      if ( !WriteFile((HANDLE)s->wrfd, p, len, &n, NULL) )
	return errorPce(s, NAME_ioError, WinStrError(GetLastError()));
      p   += n;
      len -= n;
      continue;
    }
    if ( is_socket(s) )
    { int n = socket_send(SOCK(s->wrfd), p, len);

      if ( n == SOCKET_ERROR )
      { if ( WSAGetLastError() == WSAEWOULDBLOCK )
	{ fd_set wfds;		/* see add_socket_to_watch() */

	  FD_ZERO(&wfds);
	  FD_SET(SOCK(s->wrfd), &wfds);
	  select(0, NULL, &wfds, NULL, NULL);
	  continue;
	}
	return errorPce(s, NAME_ioError, WinStrError(WSAGetLastError()));
      }
      p   += n;
      len -= n;
      continue;
    }
#endif
    ssize_t n = write((int)s->wrfd, p, len);

    if ( n < 0 )
    { if ( errno == EINTR )
	continue;
      return errorPce(s, NAME_ioError, getOsErrorPce(PCE));
    }
    p   += n;
    len -= (int)n;
  }

  succeed;
}

/**
 * Read input  from stream s into  data, which is len  bytes long.  If
 * timeout is not DEFAULT, the read waits at most timeout milliseconds
 * before doing the system read.
 *
 * @param s Pointer to the Stream object.
 * @param data Pointer to the buffer to read into.
 * @param len Number of bytes to read.
 * @param timeout Timeout value in seconds.
 * @return -2: timeout; -1: error; 0: end-of-file; >0: bytes read
 */
int
ws_read_stream_data(Stream s, void *data, int len, Num timeout)
{ if ( s->rdfd < 0 )
  { errno = EINVAL;
    return -1;
  }

#ifdef __WINDOWS__
  /* The watcher thread did the read.  We get here only on its event,
     so there is no reason to wait.  len must be at least
     PIPE_READ_CHUNK (see BLOCKSIZE in unx/stream.c). */
  if ( is_process(s) )
  { FDWatch *watch = getStreamWatch(s);

    if ( !watch )
    { errno = EINVAL;
      return -1;
    }
    return (int)read_watch(watch, data, len);
  }
#endif

  if ( notDefault(timeout) )
  {
#ifdef HAVE_POLL
    double v = valNum(timeout);
    int to = (int)(v*1000.0);
    struct pollfd fds[1];

    fds[0].fd = s->rdfd;
    fds[0].events = POLLIN;
    if ( poll(fds, 1, to) == 0 )
      return -2;
#else
#ifndef __WINDOWS__
    if ( s->rdfd < FD_SETSIZE )
#endif
    { fd_set readfds;
      struct timeval to;
      double v = valNum(timeout);

      to.tv_sec  = (long)v;
      to.tv_usec = (long)(v * 1000000.0) % 1000000;

      FD_ZERO(&readfds);
      FD_SET(SOCK(s->rdfd), &readfds);
      if ( select((int)s->rdfd+1, &readfds, NULL, NULL, &to) == 0 )
	return -2;
    }
#endif
  }

#ifdef __WINDOWS__
  if ( is_socket(s) )
  { int n = recv(SOCK(s->rdfd), data, len, 0);

    if ( n == SOCKET_ERROR )		/* see add_socket_to_watch() */
      return WSAGetLastError() == WSAEWOULDBLOCK ? -2 : -1;
    return n;
  }
#endif

  return read((int)s->rdfd, data, len);
}

/**
 * Clean up after a completed process.
 *
 * @param p Pointer to the Process object to finalize.
 */
void
ws_done_process(Process p)
{
#ifdef __WINDOWS__
  FDWatch *watch = find_fd_watch(FD_READY_CHILD, p);

  if ( watch )
    remove_fd_watch_and_close(watch);	/* closes the process handle */
#endif
}

#ifdef __WINDOWS__
/* A process on Windows is watched through its handle, which becomes
 * signalled when the process terminates.  The watch owns the handle
 * and closes it when it is removed.
 */

void
ws_watch_process(Process p, void *hProcess)
{ if ( !add_fd_to_watch(hProcess, FD_READY_CHILD, p) )
  { Cprintf("%s: cannot watch for termination\n", pp(p));
    CloseHandle(hProcess);
  }
}

void
ws_kill_process(Process p, int sig)
{ FDWatch *watch = find_fd_watch(FD_READY_CHILD, p);

  if ( !watch )				/* already terminated */
    return;

  if ( sig == 1 ||
       sig == 9 ||
       sig == 15 )
  { TerminateProcess(watch->fd, sig);
  } else if ( sig == 3 )
  { GenerateConsoleCtrlEvent(CTRL_C_EVENT, valInt(p->pid));
  } else
    Cprintf("%s: process->kill only supports INT, KILL\n", pp(p));
}

/* Report the termination of p.  <-code holds the outcome: the name of
 * the signal if we killed it (see killProcess()) or the exit status.
 */

static void
report_process_outcome(Process p)
{ Any code = p->code;

  if ( isName(code) )
    send(p, NAME_killed, code, EAV);
  else
    send(p, NAME_exited, isInteger(code) ? code : ZERO, EAV);
}

/* p terminated.  If its output is still open, there may be output we
 * did not yet handle, which the terminate message may rely on.  Then
 * ws_end_of_output_process() reports the termination.
 */

static void
process_terminated(Process p, FDWatch *watch)
{ if ( !isName(p->code) )		/* not killed by us */
  { DWORD rc;

    if ( !GetExitCodeProcess(watch->fd, &rc) )
      rc = 1;
    assign(p, code, toInt(rc));
  }
  remove_fd_watch_and_close(watch);

  DEBUG(NAME_process, Cprintf("%s: terminated (%s)\n",
			      pp(p), pp(p->code)));
  if ( p->rdfd < 0 )
    report_process_outcome(p);
}

/* Called at the end of the output of p.  If p already terminated,
 * process_terminated() left the reporting to us.
 */

void
ws_end_of_output_process(Process p)
{ if ( p->status == NAME_running && !find_fd_watch(FD_READY_CHILD, p) )
    report_process_outcome(p);
}
#endif /*__WINDOWS__*/

/**
 * Watch fd, the read end of the pipe the SIGCHLD handler writes to,
 * and call reapChildProcesses() from the main thread if it is readable.
 */
void
ws_watch_child_processes(int fd)
{
#ifndef __WINDOWS__
  if ( !add_fd_to_watch(fd, FD_READY_CHILD, NULL) )
    Cprintf("Cannot watch for terminated processes\n");
#endif
}

		 /*******************************
		 *	  SDL_IOStream WRAPPER	*
		 *******************************/

typedef struct
{ IOSTREAM *fd;
} SDLIOStreamData;

static Sint64 SDLCALL
iostream_size(void *userdata)
{ SDLIOStreamData *d = userdata;
  return Ssize(d->fd);
}

static Sint64 SDLCALL
iostream_seek(void *userdata, Sint64 offset, SDL_IOWhence whence)
{ SDLIOStreamData *d = userdata;
  if ( Sseek64(d->fd, offset, (int)whence) == 0 )
    return Stell64(d->fd);
  return -1;
}

static size_t SDLCALL
iostream_read(void *userdata, void *ptr, size_t size, SDL_IOStatus *status)
{ SDLIOStreamData *d = userdata;
  size_t n = Sfread(ptr, 1, size, d->fd);
  if ( n < size )
  { if ( Sfeof(d->fd) )
      *status = SDL_IO_STATUS_EOF;
    else
      *status = SDL_IO_STATUS_ERROR;
  }
  return n;
}

static size_t SDLCALL
iostream_write(void *userdata, const void *ptr, size_t size, SDL_IOStatus *status)
{ SDLIOStreamData *d = userdata;
  size_t n = Sfwrite(ptr, 1, size, d->fd);
  if ( n < size )
    *status = SDL_IO_STATUS_ERROR;
  return n;
}

static bool SDLCALL
iostream_flush(void *userdata, SDL_IOStatus *status)
{ SDLIOStreamData *d = userdata;
  if ( Sflush(d->fd) == 0 )
    return true;
  *status = SDL_IO_STATUS_ERROR;
  return false;
}

static bool SDLCALL
iostream_close(void *userdata)
{ free(userdata);
  return true;
}

/**
 * Wrap an XPCE/SWI-Prolog IOSTREAM as an SDL_IOStream.
 *
 * The returned SDL_IOStream delegates all I/O to `fd`.  The caller
 * retains ownership of `fd`; the underlying stream is NOT closed when
 * SDL_CloseIO() is called on the returned object.  The stream is put
 * into binary (ENC_OCTET) mode before wrapping.
 *
 * @param fd The IOSTREAM to wrap.
 * @return A new SDL_IOStream, or NULL on allocation failure.
 */
SDL_IOStream *
IOSTREAM_to_SDL_IOStream(IOSTREAM *fd)
{ SDLIOStreamData *d = malloc(sizeof(*d));
  if ( !d )
    return NULL;
  d->fd = fd;
  fd->encoding = ENC_OCTET;

  SDL_IOStreamInterface iface;
  SDL_INIT_INTERFACE(&iface);
  iface.size  = iostream_size;
  iface.seek  = iostream_seek;
  iface.read  = iostream_read;
  iface.write = iostream_write;
  iface.flush = iostream_flush;
  iface.close = iostream_close;

  SDL_IOStream *io = SDL_OpenIO(&iface, d);
  if ( !io )
    free(d);
  return io;
}
