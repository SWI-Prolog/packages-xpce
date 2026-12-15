/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org/packages/xpce/
    Copyright (c)  1985-2002, University of Amsterdam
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

#if defined(__linux__) || defined(__GLIBC__) || defined(__GNU__)
#define _XOPEN_SOURCE 500 /* GNU glibc grantpt() prototypes */
#define _DEFAULT_SOURCE 1  /* syscall() for close_range() */
#endif
#include <h/kernel.h>

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Portability issues

The initial version of this module  was   based  on Unix.  It depends on
four notions in Unix: pipes, pseudo-terminals, the fork/exec combination
to create a new process and  the   kill  mechanims  to communicate in an
asynchronous manner between processes.

This class subsumes from class stream, that implements the communication
to  the  exernal  process.  In  Unix,    pipes   are  sockets  and  this
communication is thus uniform. In Win32   it appears there are different
types for these things that all require their own communicaton.

Win32 doesn't know about pseudo  terminals.  Pipe()/Fork()/exec() may be
simulated using CreatePipe() and CreateProcess().  The kill mechanism is
reduced to the facility to terminate the inferior process.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef __unix__
#define HAVE_FORK	1
#define HAVE_PTYS	1
#define HAVE_KILL	1
#define HAVE_WAIT	1
#define HAVE_SYS_WAIT_H	1
#define HAVE_SYS_IOCTL_H 1
#define USE_SIGCHLD	1
#endif

#include <h/unix.h>
#include <h/interface.h>
#include <unx/process.h>
#include <txt/str.h>
#include <txt/i18n.h>
#include <unx/directory.h>
#include <unx/stream.h>
#include <win/displaymgr.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <signal.h>
#include <fcntl.h>
#ifdef HAVE_SYS_TIME_H
#include <sys/time.h>
#endif
#ifdef HAVE_UNISTD_H
#include <unistd.h>
#endif
#ifdef HAVE_CRT_EXTERNS_H
#include <crt_externs.h>
#endif
#ifdef __linux__
#include <sys/syscall.h>
#endif

#ifdef HAVE_TERMIOS_H
#include <termios.h>
#else
#ifdef HAVE_TERMIO_H
#include <termio.h>
#endif
#endif
#ifdef HAVE_SYS_WAIT_H
#include <sys/wait.h>
#endif
#ifdef USE_SIGCHLD
#include <poll.h>
#endif
#ifdef HAVE_SYS_IOCTL_H
/* MacOS 15 (beta) sys/ioctl.h pulls in socket.h */
#undef send
#include <sys/ioctl.h>
#define send sendPCE
#endif

#ifdef __WINDOWS__
#include <msw/msprocess.h>
#define environ _environ	/* declared in STDLIB.H */
#else
#ifdef HAVE__NSGETENVIRON
#define environ (*_NSGetEnviron())
#else
extern char **environ;		/* Unix version */
#endif
#endif
					/* this fixes RS6000/AIX problems */
#if !defined(TCGETS) && defined(HAVE_TERMIO_H)
#include <termio.h>
#endif
					/* NetBSD-1.5.2 hacks */
#if !defined(TCSETS) && defined(TIOCSETA)
#define TCSETS TIOCSETA
#endif

#ifdef HAVE_GRANTPT
#define USE_GRANTPT 1
#ifdef HAVE_STROPTS_H			/* prototypes are now in stdlib.h */
#include <stropts.h>
#endif
#ifdef __mips__				/* These prototypes are nowhere!? */
extern int   grantpt(int filedes);
extern char *ptsname(int fildes);
extern int   unlockpt(int fildes);
#endif
#endif

static status closeInputProcess(Process p);
static status	killProcess(Process p, Any sig);

#define OsError() getOsErrorPce(PCE)

#ifdef HAVE_PTYS
#ifndef USE_GRANTPT
forwards int		getSlave(Process p, const char *line);
static int		getPseudoTTY(Process p, char *line,
				     int *master, int *slave);
#endif
forwards status		copyTty(Process, char *, int);
#endif

static Chain		ProcessChain;	/* running process objects */
static int		initialised;	/* signals initialised */

static Name signames[] =
{ NAME_null,				/* 0 is not defined */
  NAME_hup,				/* 1 */
  NAME_int,				/* 2 */
  NAME_quit,				/* 3 */
  NAME_ill,				/* 4 */
  NAME_trap,				/* 5 */
  NAME_abrt,				/* 6 */
  NAME_emt,				/* 7 */
  NAME_fpe,				/* 8 */
  NAME_kill,				/* 9 */
  NAME_bus,				/* 10 */
  NAME_segv,				/* 11 */
  NAME_sys,				/* 12 */
  NAME_pipe,				/* 13 */
  NAME_alrm,				/* 14 */
  NAME_term,				/* 15 */
  NAME_urg,				/* 16 */
  NAME_stop,				/* 17 */
  NAME_tstp,				/* 18 */
  NAME_cont,				/* 19 */
  NAME_chld,				/* 20 */
  NAME_ttin,				/* 21 */
  NAME_ttou,				/* 22 */
  NAME_io,				/* 23 */
  NAME_xcpu,				/* 24 */
  NAME_xfsz,				/* 25 */
  NAME_vtalrm,				/* 26 */
  NAME_prof,				/* 27 */
  NAME_winch,				/* 28 */
  NAME_lost,				/* 29 */
  NAME_usr1,				/* 30 */
  NAME_usr2,				/* 31 */
  NULL
};


#ifdef USE_SIGCHLD

#ifdef HAVE_SIGINFO_H
#include <siginfo.h>
#endif

#ifndef SA_NOMASK
#define SA_NOMASK 0
#endif
#ifndef SA_RESTART
#define SA_RESTART 0
#endif
#ifndef SA_NOCLDWAIT
#define SA_NOCLDWAIT 0
#endif
#ifndef SA_NOCLDSTOP
#define SA_NOCLDSTOP 0
#endif
#ifndef SA_SIGINFO
#define SA_SIGINFO 0
#endif

/* SIGCHLD may arrive in any thread at any moment, so the handler only
 * writes a byte to child_pipe.  Its read end is watched by the window
 * system, which calls reapChildProcesses() from the main thread's event
 * loop.  Sending ->exited from the handler itself ran Prolog and window
 * system code in the middle of whatever the main thread was doing.
 */

static int child_pipe[2] = {-1, -1};

static void
child_changed(int sig)
{ int saved_errno = errno;

  if ( child_pipe[1] >= 0 )
  { ssize_t rc = write(child_pipe[1], "c", 1);
    (void)rc;			/* pipe full: a wakeup is pending */
  }

  errno = saved_errno;
}

static bool
make_child_pipe(void)
{ if ( pipe(child_pipe) != 0 )
    return false;

  for(int i=0; i<2; i++)
  { fcntl(child_pipe[i], F_SETFD, FD_CLOEXEC);
    fcntl(child_pipe[i], F_SETFL, fcntl(child_pipe[i], F_GETFL)|O_NONBLOCK);
  }

  return true;
}

/* A child terminated.  Everything it wrote is in the pipe, so handle
 * that input before reporting the termination: the terminate message
 * may rely on having seen all output.  We only read what is available,
 * as the output may be held open by a process the child started.  At
 * the end of the output handleInputStream() closes the input.
 */

static void
drain_input_process(Process p)
{ for(int i=0; i<1000 && p->rdfd >= 0 && !onFlag(p, F_FREED|F_FREEING); i++)
  { struct pollfd pfd = { .fd = (int)p->rdfd, .events = POLLIN };

    if ( poll(&pfd, 1, 0) <= 0 || !(pfd.revents & (POLLIN|POLLHUP|POLLERR)) )
      break;
    handleInputStream((Stream)p);
  }
}

/* Called from the main thread after child_changed() wrote to fd, the
 * read end of child_pipe.  Empty the pipe before reaping, such that a
 * child that changes later wakes us again.
 */

void
reapChildProcesses(int fd)
{ char buf[64];
  Process p;

  while( read(fd, buf, sizeof(buf)) > 0 )
    ;

  DEBUG(NAME_process, Cprintf("reapChildProcesses()\n"));

  for_chain(ProcessChain, p,
	    { int pid = valInt(p->pid);
	      int status;
	      Any rstat = NIL;
	      Name sel = NIL;

	      if ( waitpid(pid, &status, WNOHANG|WUNTRACED) == pid )
	      { if ( WIFSTOPPED(status) )
		{ sel   = NAME_stopped;
		  rstat = signames[WSTOPSIG(status)];
		} else if ( WIFSIGNALED(status) )
		{ sel   = NAME_killed;
		  rstat = signames[WTERMSIG(status)];
		} else if ( WIFEXITED(status) )
		{ sel   = NAME_exited;
		  rstat = toInt(WEXITSTATUS(status));
		}

		if ( notNil(rstat) )
		{ DEBUG(NAME_process, Cprintf("Posting %s->%s: %s\n",
				pp(p), pp(sel), pp(rstat)));
		  if ( sel != NAME_stopped )
		    drain_input_process(p);
		  send(p, sel, rstat, EAV);
		}
	      }
	    });
}

#endif /*USE_SIGCHLD*/

void
killAllProcesses(int status)
{ Cell cell;

  for_cell(cell, ProcessChain)
  { Process p = cell->value;

    errorPce(p, NAME_killedOnExit);
    killProcess(p, NAME_hup);
    killProcess(p, NAME_kill);
  }
}


static void
setupProcesses(void)
{ if ( !initialised )
  {
#if defined(SIGCHLD) && defined(HAVE_WAIT)
    struct sigaction action, oaction;

    if ( make_child_pipe() )
    { ws_watch_child_processes(child_pipe[0]);

      memset((char *) &action, 0, sizeof(action));
      action.sa_handler   = child_changed;
      action.sa_flags     = SA_NOMASK|SA_RESTART;

      sigaction(SIGCHLD, &action, &oaction);
    } else
      Cprintf("Cannot create pipe for SIGCHLD: %s\n", strerror(errno));
#endif
    at_pce_exit(killAllProcesses, ATEXIT_FIFO);
    initialised++;
  }
}


static status
initialiseProcess(Process p, CharArray cmd, int argc, CharArray *argv)
{ initialiseStream((Stream)p, NIL, NIL, NIL, DEFAULT);

  assign(p, name, cmd);
  assign(p, arguments, newObjectv(ClassVector, argc, (Any *)argv));
  assign(p, status, NAME_inactive);
#ifdef HAVE_PTYS
  assign(p, use_tty, ON);
#else
  assign(p, use_tty, OFF);
#endif
  assign(p, directory, DEFAULT);

  succeed;
}


static status
unlinkProcess(Process p)
{ closeInputProcess(p);			/* close input */
  deleteChain(ProcessChain, p);
  if ( notNil(p->pid) )
    killProcess(p, NAME_hup);
  if ( notNil(p->pid) )			/* doesn't listen ... */
    killProcess(p, NAME_kill);
  ws_done_process(p);			/* stop watching it */

  succeed;
}


status					/* exported to msw/msprocess.c */
pidProcess(Process p, Int pid)
{ setupProcesses();

  assign(p, pid, pid);
  appendChain(ProcessChain, p);

  succeed;
}


static status
doneProcess(Process p)
{ ws_done_process(p);

  deleteChain(ProcessChain, p);
  assign(p, pid, NIL);

  succeed;
}


static status
closeInputProcess(Process p)
{ closeInputStream((Stream) p);
  closeOutputStream((Stream) p);

  assign(p, tty, NIL);

  succeed;
}


		 /*******************************
		 *     ENVIRONMENT HANDLING	*
		 *******************************/

#ifndef __WINDOWS__
static void
initEnvironment(Process p)
{ if ( notNil(p->environment) )
  { int i = 0;
    Cell cell;
    char **env;

    env = malloc(sizeof(char *) *
		 (valInt(p->environment->attributes->size) + 1));

    for_cell(cell, p->environment->attributes)
    { Attribute a = cell->value;
      PceString ns = &((CharArray)a->name)->data;
      PceString vs = &((CharArray)a->value)->data;

      if ( isstrA(ns) && isstrA(vs) )
      { int len = ns->s_size + 1 + vs->s_size + 1;
	char *e;

	e = malloc(len);
	memcpy(e, ns->s_textA, ns->s_size);
	e[ns->s_size] = '=';
	memcpy(e+ns->s_size+1, vs->s_textA, vs->s_size);
	e[len-1] = EOS;

	env[i++] = e;
      } else
      { Cprintf("Ignored wide string in environment\n");
      }
    }
    env[i] = NULL;

    environ = env;
  }
}

#endif /*__WINDOWS__*/

static Sheet
getEnvironmentProcess(Process p)
{ if ( isNil(p->environment) )
  { char **env = environ;

    assign(p, environment, newObject(ClassSheet, EAV));
    for(; *env; env++)
    { char *e = *env;
      char *q;

      DEBUG(NAME_environment, Cprintf("env = %s\n", *env));
      if ( (q=strchr(e, '=')) )
      { string ns, vs;

	str_set_n_ascii(&ns, q-e, e);
	str_set_n_ascii(&vs, strlen(q+1), q+1);
	valueSheet(p->environment, StringToName(&ns), StringToName(&vs));
      } else
	valueSheet(p->environment, CtoName(*env), NAME_);
    }
  }

  answer(p->environment);
}


static status
environmentProcess(Process p, Name name, CharArray value)
{ return valueSheet(getEnvironmentProcess(p), name, value);
}


#ifdef HAVE_FORK			/* The Unix fork()/exec one */

		 /*******************************
		 *	       OPEN		*
		 *******************************/

/* Close all file descriptors from low upwards in the child.  Closing
 * them one by one up to getFileDesCount() takes a system call per
 * possible descriptor.  Containers often set RLIMIT_NOFILE to a million
 * or more, which made starting a process take seconds on slow machines.
 */

static void
close_fds_from(int low)
{
#if defined(__linux__) && defined(SYS_close_range)
  if ( syscall(SYS_close_range, (unsigned int)low, ~0U, 0) == 0 )
    return;			/* ENOSYS before Linux 5.9 */
#elif defined(HAVE_CLOSEFROM)
  closefrom(low);
  return;
#endif

  int maxfd = getFileDesCount();
  for(int i=low; i < maxfd; i++)
    close(i);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Solaris stuff with many thanks to Andrew Chittenden, ADT
(asc@concurrent.co.uk)
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define CHILD_BASE		128
#define CHILD_NOPTY		(CHILD_BASE+1)
#define CHILD_NOEXEC		(CHILD_BASE+2)

/* The argument vector for execvp(): the program and its arguments in
 * the encoding of file names, as process_create/3 uses.  It is built
 * before fork(), as the child should not allocate memory.  NULL if a
 * text cannot be encoded or there is no memory.
 */

static void
free_argv(char **argv)
{ for(char **a = argv; *a; a++)
    free(*a);
  free(argv);
}

static char **
process_argv(Process p)
{ int argc = valInt(p->arguments->size);
  char **argv = calloc(argc+2, sizeof(char *));
  char *s;

  if ( !argv )
    return NULL;
  if ( !(s = charArrayToFN((CharArray)p->name)) ||
       !(argv[0] = strdup(s)) )
    goto error;
  for(int i=0; i<argc; i++)
  { if ( !(s = charArrayToFN(p->arguments->elements[i])) ||
	 !(argv[i+1] = strdup(s)) )
      goto error;
  }

  return argv;

error:
  free_argv(argv);
  return NULL;
}


static status
forkProcess(Process p, char **argv)
{ setupProcesses();		/* SIGCHLD of a fast child is lost if */
				/* the handler is installed after fork() */
  if ( p->use_tty == ON )
  { int master = -1, slave = -1;
    int pid;
#if USE_GRANTPT
    char *line = NULL;
#else
    char line[100];
#endif

#if USE_GRANTPT
    if ( (master = open("/dev/ptmx", O_RDWR)) < 0 )
#else
    if ( !getPseudoTTY(p, line, &master, &slave) )
#endif
    { Cprintf("[PCE: Failed to get pseudo tty: %s]\n",
	      strName(OsError()));
      fail;
    }

#ifdef stderr
    DEBUG(NAME_process, fprintf(stderr, "Ready to fork\n"));
#endif

    if ( (pid = fork()) == 0 )	/* child process */
    { if ( notDefault(p->directory) )
	cdDirectory(p->directory);
#ifdef stderr
      DEBUG(NAME_process, fprintf(stderr, "CD ok\n"));
#endif
      initEnvironment(p);
#ifdef stderr
      DEBUG(NAME_process, fprintf(stderr, "Environment initialised\n"));
#endif
#ifdef HAVE_SETSID
      if ( setsid() < 0 )
	Cprintf("[PCE: setsid() failed: %s]\n", strName(OsError()));
#else
    { int fd;

      if ( (fd = open("/dev/tty", 2)) )
      { ioctl(fd, TIOCNOTTY, NULL);	/* detach from controlling tty */
	close(fd);
      }
    }
#endif
#ifdef USE_GRANTPT
      if ( grantpt(master) < 0 ||
	   unlockpt(master) < 0 ||
	   (line = ptsname(master)) == NULL ||
	   (slave = open(line, O_RDWR)) < 0 )
      { Cprintf("[PCE: failed to get slave pty: %s]\n", strName(OsError()));
	exit(1);
      }
#ifdef I_PUSH
      ioctl(slave, I_PUSH, "ptem");	/* don't worry it these fail */
      ioctl(slave, I_PUSH, "ldterm");
      ioctl(slave, I_PUSH, "ttcompat");
#endif
#endif /*USE_GRANTPT*/

      DEBUG(NAME_process, Cprintf("Slave %s at %d\n", line, slave));
      if ( !copyTty(p, line, slave) )
      { Cprintf("[PCE: failed to reset %s: %s]\n", line, strName(OsError()));
	exit(CHILD_NOPTY);
      }
      DEBUG(NAME_process, Cprintf("%s initialised\n", line));

      for(int i=0; i<=2; i++)	/* dup slave to stdin/stdout/stderr */
      { if ( slave != i )
	  dup2(slave, i);
      }

      close_fds_from(3);		/* close remaining open fd's */

#ifdef TIOCSCTTY
      ioctl(0, TIOCSCTTY, NULL);
#endif

      if ( execvp(argv[0], argv) )
      { Cprintf("[PCE: Failed to start %s: %s]\n",
		argv[0], strName(OsError()));
	exit(CHILD_NOEXEC);
      }
    } else				/* parent process  */
    {
#ifndef USE_GRANTPT
      close(slave);
#else
      if ( (line = ptsname(master)) != NULL )
#endif
	assign(p, tty, CtoName(line));
      pidProcess(p, toInt(pid));
      p->rdfd = p->wrfd = master;
      p->rdstream = NULL;
      assign(p, status, NAME_running);
    }
  } else				/* no tty: use pipes */
  { int wrfd[2];
    int rdfd[2];
    int pid;

    if ( pipe(wrfd) )
      return errorPce(p, NAME_noPipe, OsError());
    if ( pipe(rdfd) )
    { close(wrfd[0]);
      close(wrfd[1]);
      return errorPce(p, NAME_noPipe, OsError());
    }

    if ( (pid = fork()) == 0 )	/* child process */
    { if ( notDefault(p->directory) )
	cdDirectory(p->directory);
      initEnvironment(p);

      /* Move our ends above 2 first: if stdin was closed, one of
	 them may be 0, 1 or 2 and dup2() would overwrite it. */
      int in  = fcntl(wrfd[0], F_DUPFD, 3);
      int out = fcntl(rdfd[1], F_DUPFD, 3);

      dup2(in, 0);
      dup2(out, 1);
      dup2(out, 2);
      close_fds_from(3);

      if ( execvp(argv[0], argv) )
      { Cprintf("[PCE: Failed to start %s: %s]\n",
		argv[0], strName(OsError()));
	exit(CHILD_NOEXEC);
      }
    } else
    { close(wrfd[0]);
      close(rdfd[1]);
      pidProcess(p, toInt(pid));
      p->wrfd = wrfd[1];
      p->rdfd = rdfd[0];
      assign(p, status, NAME_running);
    }
  }

  succeed;
}


static status
openProcess(Process p, CharArray cmd, int argc, CharArray *argv)
{ if ( notDefault(cmd) )
  { if ( notNil(p->pid) )
      return errorPce(p, NAME_noChangeAfterOpen);

    assign(p, name, cmd);
    assign(p, arguments, newObjectv(ClassVector, argc, (Any *)argv));
  }

  if ( isNil(p->pid) )
  { char **exec_argv = process_argv(p);
    status rc;

    if ( !exec_argv )
      return errorPce(p, NAME_execError,
		      CtoName("cannot encode the command"));
    rc = forkProcess(p, exec_argv);
    free_argv(exec_argv);
    if ( !rc )
      fail;

    inputStream((Stream)p, DEFAULT);
  }

  succeed;
}

#else /*HAVE_FORK*/
#ifdef __WINDOWS__
extern status openProcess(Process p, CharArray cmd, int argc, CharArray *argv);
#endif
#endif /*HAVE_FORK*/


static status
killProcess(Process p, Any sig)
{ int n;

  if ( isDefault(sig) )
    sig = NAME_term;

  if ( isInteger(sig) )
    n = valInt(sig);
  else
  { for(n=1; signames[n]; n++)
      if ( signames[n] == sig )
	break;
    if ( !signames[n] )
      return errorPce(p, NAME_unknownSignal, sig);
  }

  if ( isNil(p->pid) )
  { if ( n != 1 && n != 9 && n != 15 )
      errorPce(p, NAME_notOpen);
    fail;
  }

#ifdef HAVE_KILL
  kill(valInt(p->pid), n);
#else
  ws_kill_process(p, n);
  if ( p->status == NAME_running && (n == 1 || n == 9 || n == 15) )
    assign(p, code, signames[n]);	/* reported as ->killed */
#endif

  succeed;
}


static status
stoppedProcess(Process p, Name sig)
{ DEBUG(NAME_process, Cprintf("Process %s: stopped on %s\n",
			      pp(p->name), pp(sig)));
  assign(p, status, NAME_stopped);
  assign(p, code, sig);

  succeed;
}


static status
killedProcess(Process p, Name sig)
{ DEBUG(NAME_process, Cprintf("Process %s: killed on %s\n",
			      pp(p->name), pp(sig)));
  assign(p, status, NAME_killed);
  assign(p, code, sig);
  addCodeReference(p);
  doneProcess(p);
  if ( notNil(p->terminate_message) )
    forwardReceiverCodev(p->terminate_message, p, 1, (Any *)&sig);
  delCodeReference(p);

  succeed;
}


static status
exitedProcess(Process p, Int stat)
{ DEBUG(NAME_process, Cprintf("Process %s: exited with status %s\n",
			      pp(p->name), pp(stat)));

  if ( p->status != NAME_exited )
  { addCodeReference(p);

    assign(p, status, NAME_exited);
    assign(p, code, stat);
    doneProcess(p);

#ifdef CHILD_NOPTY
    if ( stat == toInt(CHILD_NOPTY) )
    { errorPce(p, NAME_ptyError);
      closeInputProcess(p);
    } else
#endif
#ifdef CHILD_NOEXEC
    if ( stat == toInt(CHILD_NOEXEC) )
    { closeInputProcess(p);
      errorPce(p, NAME_execError, CtoName(""));
    } else
#endif
    if ( stat != ZERO )
      errorPce(p, NAME_processExitStatus, stat);

    if ( notNil(p->terminate_message) )
      forwardReceiverCodev(p->terminate_message, p, 1, (Any *)&stat);
    delCodeReference(p);
  }

  succeed;
}


/* End of the output of the process.  If we can see the process
 * terminate (USE_SIGCHLD), reapChildProcesses() reports it with its
 * actual status.  The process may continue after closing its output.
 * On Windows, the watch on the process handle reports it, but leaves
 * that to us if the process terminated before the end of its output.
 * Otherwise we take the end of output as normal termination.
 */

static status
endOfFileProcess(Process p)
{ DEBUG(NAME_stream, Cprintf("Process %s: end of input\n", pp(p)));

#ifdef __WINDOWS__
  ws_end_of_output_process(p);
#elif !defined(USE_SIGCHLD)
  send(p, NAME_exited, ZERO, EAV);
#endif

  succeed;
}


/* Wait for the end of the output (as stream->wait) and for the process
 * to terminate, such that <-status and <-code are known.
 */

static status
waitProcess(Process p)
{ while( !onFlag(p, F_FREED|F_FREEING) &&
	 (p->rdfd >= 0 || p->status == NAME_running) )
    dispatchDisplayManager(TheDisplayManager(), DEFAULT, DEFAULT);

  succeed;
}


static status
useTtyProcess(Process p, BoolObj val)
{ if ( notNil(p->pid) )
    return errorPce(p, NAME_noChangeAfterOpen);

  assign(p, use_tty, val);

  succeed;
}


static status
directoryProcess(Process p, Directory dir)
{ if ( notNil(p->pid) )
    return errorPce(p, NAME_noChangeAfterOpen);

  assign(p, directory, dir);
  succeed;
}


		 /*******************************
		 *	 CLASS DECLARATION	*
		 *******************************/

/* Type declarations */

static char *T_open[] =
        { "command=[char_array]", "argument=char_array ..." };
static char *T_initialise[] =
        { "command=char_array", "argument=char_array ..." };
static char *T_environment[] =
        { "name=name", "value=char_array" };

/* Instance Variables */

static vardecl var_process[] =
{ IV(NAME_name, "char_array", IV_GET,
     NAME_command, "Name of command executed"),
  IV(NAME_arguments, "vector", IV_GET,
     NAME_command, "Vector with arguments"),
  IV(NAME_status, "name", IV_GET,
     NAME_status, "Status of the associated process"),
  IV(NAME_code, "name|int*", IV_GET,
     NAME_status, "Signal name or exit status"),
  SV(NAME_useTty, "bool", IV_GET|IV_STORE, useTtyProcess,
     NAME_tty, "Use pseudo-tty (@on) or pipes (@off)"),
  IV(NAME_tty, "name*", IV_GET,
     NAME_tty, "Pseudo-tty used for communication"),
  IV(NAME_terminateMessage, "code*", IV_BOTH,
     NAME_input, "Forwarded when the process terminates"),
  IV(NAME_pid, "int*", IV_GET,
     NAME_status, "Process id of child process"),
  IV(NAME_directory, "[directory]", IV_GET,
     NAME_environment, "Directory to start the child"),
  IV(NAME_environment, "sheet*", IV_NONE,
     NAME_environment, "Environment for the process")
};

/* Send Methods */

static senddecl send_process[] =
{ SM(NAME_initialise, 2, T_initialise, initialiseProcess,
     DEFAULT, "Create process from command and arguments"),
  SM(NAME_unlink, 0, NULL, unlinkProcess,
     DEFAULT, "Cleanup process"),
  SM(NAME_kill, 1, "signal=[1..31|name]", killProcess,
     NAME_control, "Send signal to the [term] process"),
  SM(NAME_open, 2, T_open, openProcess,
     NAME_control, "Start the process [with new command]"),
  SM(NAME_directory, 1, "[directory]", directoryProcess,
     NAME_environment, "Start process in this directory"),
  SM(NAME_environment, 2, T_environment, environmentProcess,
     NAME_environment, "Set environment variable"),
  SM(NAME_endOfFile, 0, NULL, endOfFileProcess,
     NAME_input, "Send when end-of-file is reached"),
  SM(NAME_exited, 1, "status=int", exitedProcess,
     NAME_input, "Process has exited with status"),
  SM(NAME_killed, 1, "signal=name", killedProcess,
     NAME_input, "Process has terminated on named signal"),
  SM(NAME_stopped, 1, "signal=name", stoppedProcess,
     NAME_input, "Process has stopped on named signal"),
  SM(NAME_close, 0, NULL, closeOutputStream,
     NAME_output, "Same as ->close_output"),
  SM(NAME_wait, 0, NULL, waitProcess,
     NAME_control, "Wait for the output to end and the process to terminate")
};

/* Get Methods */

static getdecl get_process[] =
{ GM(NAME_environment, 0, "sheet", NULL, getEnvironmentProcess,
     NAME_environment, "Sheet with process' environment")
};

/* Resources */

#define rc_process NULL
/*
static classvardecl rc_process[] =
{
};
*/

/* Class Declaration */

static Name process_termnames[] = { NAME_name };

ClassDecl(process_decls,
          var_process, send_process, get_process, rc_process,
          1, process_termnames);

status
makeClassProcess(Class class)
{ declareClass(class, &process_decls);

  ProcessChain = globalObject(NAME_runningProcesses, ClassChain, EAV);

  succeed;
}


#ifdef HAVE_PTYS
#ifndef USE_GRANTPT
		/********************************
		*        PROCESS/TTY STUFF	*
		********************************/

#define TTYPA 'a'
#define TTYPZ 'z'

static int
getPseudoTTY(Process p, char *line, int *master, int *slave)
{ char c;
  struct stat stb;
  int i;
  int fd;
  int idx;

  if ( stat("/dev/ptc", &stb) == 0 )
  { int n;

    for(n=0; n<25; n++)
    { sprintf(line, "/dev/ptc/%d", n);
      if ( (fd = open(line, 2)) >= 0 )
      { chmod(line, 0622);

	if ( (*slave = getSlave(p, line)) >= 0 )
	{ *master = fd;
	  return true;
	}

	close(fd);			/* slave is blocked */
      }
    }
  }

  strcpy(line, "/dev/pty");
  idx = strlen(line);

  for (c = TTYPA; c <= TTYPZ; c++)
  { line[idx] = c;
    line[idx+1] = '0';
    line[idx+2] = EOS;

    if ( stat(line, &stb) < 0 )
      continue;

    for (i = 0; i < 16; i++)
    { line[idx+1] = "0123456789abcdef"[i];
      if ( (fd = open(line, 2)) >= 0 )
      { /*chown(line, pwd->pw_uid, pwd->pw_gid);*/
	chmod(line, 0622);

	if ( (*slave = getSlave(p, line)) >= 0 )
	{ *master = fd;
	  return true;
	}

	close(fd);
      }
    }
  }

  return errorPce(p, NAME_outOfPtys);
}

/*  Get the slave side of the psuedo tty.  This is where the child is
    connected to.
*/

static int
getSlave(Process p, const char *line)
{ char slave[100];

  strcpy(slave, line);

  if ( prefixstr(slave, "/dev/pty") )
    slave[strlen("/dev/")] = 't';
  else if ( prefixstr(slave, "/dev/ptc/") )
    slave[strlen("/dev/pt")] = 's';
  else
    return -1;

  /*chown(slave, pwd->pw_uid, pwd->pw_gid);*/
  chmod(slave, 0622);
  DEBUG(NAME_process, Cprintf("Opening slave %s\n", slave));
  return open(slave, 2);
}

#endif /* !USE_GRANTPT */

static status
copyTty(Process p, char *pty, int fd)
{ struct termios buf;

#ifdef COPY_TTY
  int ttyfd;
  int init = true;

  if ( (ttyfd = open("/dev/tty", 0)) < 0 )
  { errorPce(p, NAME_openTty, CtoName("/dev/tty"), OsError());
    init = false;
  }
  if ( init && ioctl(ttyfd, TCGETS, &buf) )
  { errorPce(p, NAME_ioctlGet, CtoName("/dev/tty"), OsError());
    init = false;
  }

  if ( !init )
#endif
#ifndef ECHOCTL
#define ECHOCTL 0
#endif
  { buf.c_iflag = ICRNL|IXON;
    buf.c_oflag = 0;
    buf.c_cflag = CLOCAL|HUPCL|CREAD|CS8|B38400;
    buf.c_lflag = ISIG|ICANON|ECHOCTL;
#ifdef TERMIOS_HAS_C_LINE
    buf.c_line  = 0;
#endif

    buf.c_cc[VINTR]    = Control('C');
    buf.c_cc[VQUIT]    = Control('\\');
    buf.c_cc[VERASE]   = DEL;
    buf.c_cc[VKILL]    = Control('U');
    buf.c_cc[VEOF]     = Control('D');
    buf.c_cc[VEOL]     = Control('@');
#ifdef VEOL2
    buf.c_cc[VEOL2]    = Control('@');
#endif
#ifdef VSWTCH
    buf.c_cc[VSWTCH]   = Control('@');
#endif
    buf.c_cc[VSTART]   = Control('Q');
    buf.c_cc[VSTOP]    = Control('S');
    buf.c_cc[VSUSP]    = Control('Z');
#ifdef VREPRINT
    buf.c_cc[VREPRINT] = Control('R');
#endif
#ifdef VDISCARD
    buf.c_cc[VDISCARD] = Control('O');
#endif
#ifdef VWERASE
    buf.c_cc[VWERASE]  = Control('W');
#endif
#ifdef VLNEXT
    buf.c_cc[VLNEXT]   = Control('V');
#endif
  }

#ifndef TCSETS
#ifdef TCSETATTR
#define TCSETS TCSETATTR
#else
#ifdef TCSETA
#define TCSETS TCSETA
#endif
#endif
#endif

  if ( ioctl(fd, TCSETS, &buf) )
    return errorPce(p, NAME_ioctlSet, CtoName(pty), OsError());

#ifdef COPY_TTY
  close(ttyfd);
#endif

  succeed;
}

#endif /*HAVE_PTYS*/
