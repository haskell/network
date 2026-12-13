#ifndef HSNETDEF_H
#define HSNETDEF_H

/* What the platform offers, decided by the OS.  C compilers define
   __linux__ and the like; GHC's CPP defines only the *_HOST_OS macros. */
#if defined(__linux__) || defined(linux_HOST_OS) || defined(linux_android_HOST_OS)
# define HSNET_LINUX 1
#endif
#if defined(__FreeBSD__) || defined(freebsd_HOST_OS) \
 || defined(__NetBSD__) || defined(netbsd_HOST_OS) \
 || defined(__OpenBSD__) || defined(openbsd_HOST_OS) \
 || defined(__DragonFly__) || defined(dragonfly_HOST_OS)
# define HSNET_BSD 1
#endif
#if defined(__APPLE__) || defined(darwin_HOST_OS) || defined(ios_HOST_OS)
# define HSNET_APPLE 1
#endif

/* accept4(), SOCK_NONBLOCK and SOCK_CLOEXEC */
#if defined(HSNET_LINUX) || defined(HSNET_BSD)
# define HAVE_ADVANCED_SOCKET_FLAGS 1
#endif

/* struct ucred with SO_PEERCRED */
#if defined(HSNET_LINUX)
# define HAVE_STRUCT_UCRED_SO_PEERCRED 1
#endif

/* getpeereid() and sa_len in struct sockaddr */
#if defined(HSNET_BSD) || defined(HSNET_APPLE)
# define HAVE_GETPEEREID 1
# define HAVE_STRUCT_SOCKADDR_SA_LEN 1
#endif

/* stdcall is for Windows 32.
   Haskell FFI does not have a keyword for Windows 64.
   If ccall/stdcall is specified on Windows 64,
   GHC ignores it and use a proper ABI for Windows 64.
   But if stdcall is specified, GHC displays a warning.
   So, let's use ccall for Windows 64.
 */
#if defined(mingw32_HOST_OS)
# if defined(i386_HOST_ARCH)
#  define CALLCONV stdcall
# elif defined(x86_64_HOST_ARCH) || defined(aarch64_HOST_ARCH)
#  define CALLCONV ccall
# else
#  error Unknown mingw32 arch
# endif
#else
# define CALLCONV ccall
#endif


#endif /* HSNETDEF_H */
