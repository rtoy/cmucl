/*
 * Linux-os.c. 
 * From FreeBSD-os.c
 * From osf1-os.c,v 1.1 94/03/27 15:30:51 hallgren Exp $
 *
 * OS-dependent routines.  This file (along with os.h) exports an
 * OS-independent interface to the operating system VM facilities.
 * Suprisingly, this interface looks a lot like the Mach interface
 * (but simpler in some places).  For some operating systems, a subset
 * of these functions will have to be emulated.
 *
 * This is the OSF1 version.  By Sean Hallgren.
 * Much hacked by Paul Werkowski
 * Morfed from the FreeBSD file by Peter Van Eynde (July 1996)
 * GENCGC support by Douglas Crosher, 1996, 1997.
 * Alpha support by Julian Dolby, 1999.
 *
 */

#define _GNU_SOURCE /* for reg_* constants in uc_mcontext.gregs  */
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/param.h>
#include <sys/file.h>
#include <errno.h>
#include "os.h"
#include "arch.h"
#include "globals.h"
#include "interrupt.h"
#include "lispregs.h"
#include "internals.h"
#include <sys/socket.h>
#include <sys/utsname.h>

#include <sys/types.h>
#include <signal.h>
/* #include <sys/sysinfo.h> */
#include <sys/time.h>
#include <sys/stat.h>
#include <unistd.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <link.h>
#include <dlfcn.h>
#include <assert.h>
#include <sys/personality.h>
#ifdef ppc
#include <sys/prctl.h>
#endif

#include "validate.h"
size_t os_vm_page_size;

#if defined GENCGC
#include "gencgc.h"
#endif


/* From personality(2) */
#define CURRENT_PERSONALITY 0xffffffffUL

void
check_personality(struct utsname *name, char *const *argv, char *const *envp)
{
    /* KLUDGE: Disable memory randomization on new Linux kernels
     * by setting a personality flag and re-executing. (We need
     * to re-execute, since the memory maps that can conflict with
     * the CMUCL spaces have already been done at this point).
     */
    int major_version, minor_version, patch_version;
    char *p;
    
    p = name->release;
    major_version = atoi(p);

    /*
     * Try to extract the minor and patch version, but if we can't
     * just set it to zero.  In particular, some Debian systems have a
     * release like "3.7-trunk-686-pae" which is missing the patch
     * version.
     */

    p = strchr(p,'.');
    if (p) {
        minor_version = atoi(p + 1);
        p = strchr(p + 1,'.');
        patch_version = p ? atoi(p + 1) : 0;
    } else {
        minor_version = 0;
        patch_version = 0;
    }

    if ((major_version == 2
         /* Some old kernels will apparently lose unsupported personality flags
          * on exec() */
         && ((minor_version == 6 && patch_version >= 11)
             || (minor_version > 6)
             /* This is what RHEL 3 reports */
             || (minor_version == 4 && patch_version > 20)))
        || major_version >= 3)
        {
            int pers = personality(CURRENT_PERSONALITY);
            if (!(pers & ADDR_NO_RANDOMIZE)) {
                int retval = personality(pers | ADDR_NO_RANDOMIZE);
                /* Allegedly some Linux kernels (the reported case was
                 * "hardened Linux 2.6.7") won't set the new personality,
                 * but nor will they return -1 for an error. So as a
                 * workaround query the new personality...
                 */
                int newpers = personality(CURRENT_PERSONALITY);
                /* ... and don't re-execute if either the setting resulted
                 * in an error or if the value didn't change. Otherwise
                 * this might result in an infinite loop.
                 */
                if (retval != -1 && newpers != pers) {
                    /* Use /proc/self/exe instead of trying to figure out
                     * the executable path from PATH and argv[0], since
                     * that's unreliable. We follow the symlink instead of
                     * executing the file directly in order to prevent top
                     * from displaying the name of the process as "exe". */
                    char runtime[PATH_MAX+1];
                    int i = readlink("/proc/self/exe", runtime, PATH_MAX);
                    if (i != -1) {
                        runtime[i] = '\0';
                        execve(runtime, argv, envp);
                    }
                }
                /* Either changing the personality or execve() failed. Either
                 * way we might as well continue, and hope that the random
                 * memory maps are ok this time around.
                 */
                fprintf(stderr, "WARNING: Couldn't re-execute CMUCL with the proper personality flags"
                        "(maybe /proc isn't mounted?). Trying to continue anyway.\n");
            }
        }
}

/*
 * Check personality here, before we start processing command line
 * args.  (Previously it was done in os_init.)  check_personality
 * can re-exec us, so we end up parsing the command line args
 * twice.  Not usually a problem unless the processing causes
 * output, which can be confusing.
 */

void
os_init0(const char *argv[], const char *envp[])
{
    struct utsname name;
    uname(&name);
        
    check_personality(&name, (char *const *) argv, (char *const *) envp);
}

#ifdef ppc
/*
 * Factor to convert time base ticks to cycles.  This is accessed by
 * Lisp; see CYCLE-COUNT/FLOAT in code/time.lisp.
 */
int cycles_per_tick = 1;

/*
 * The time base on PPC is not a cycle counter, so compute the ratio
 * from the clock and timebase values in /proc/cpuinfo.
 */
static void
timebase_init(void)
{
    FILE *f;
    char line[256];
    double cpu_mhz = 0;
    unsigned long tb_freq = 0;

    f = fopen("/proc/cpuinfo", "r");
    if (f == NULL) {
	return;
    }
    while (fgets(line, sizeof(line), f) != NULL) {
	if (cpu_mhz == 0) {
	    sscanf(line, "clock : %lfMHz", &cpu_mhz);
	}
	if (tb_freq == 0) {
	    sscanf(line, "timebase : %lu", &tb_freq);
	}
    }
    fclose(f);

    if (cpu_mhz > 0 && tb_freq > 0) {
	cycles_per_tick = 0.5 + cpu_mhz * 1e6 / tb_freq;
    }
}
#endif

void
os_init(const char *argv[], const char *envp[])
{
    struct utsname name;

    uname(&name);

    /* We need this for mmap */

    if (name.release[0] < '2') {
	printf("Linux version must be later then 2.0.0!\n");
	exit(2);
    }

    os_vm_page_size = getpagesize();

#ifdef ppc
    /*
     * Linux disables FP exceptions by default.  Enable precise
     * exceptions so that the trap enable bits in the FPSCR work.
     */
    if (prctl(PR_SET_FPEXC, PR_FP_EXC_PRECISE) == -1) {
	perror("prctl(PR_SET_FPEXC)");
    }
    timebase_init();
#endif
}

#ifdef __i386
unsigned long *
os_sigcontext_reg(ucontext_t *scp, int offset)
{
    switch (offset) {
    case 0:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_EAX];
    case 2:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_ECX];
    case 4:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_EDX];
    case 6:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_EBX];
    case 8:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_ESP];
    case 10:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_EBP];
    case 12:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_ESI];
    case 14:
	return (unsigned long *) &scp->uc_mcontext.gregs[REG_EDI];
    case 16:
        return (unsigned long*) &scp->uc_mcontext.gregs[REG_EFL];
    }
    return NULL;
}

unsigned long *
os_sigcontext_pc(ucontext_t *scp)
{
    return (unsigned long *) &scp->uc_mcontext.gregs[REG_EIP];
}

unsigned char *
os_sigcontext_fpu_reg(ucontext_t *scp, int offset)
{
    fpregset_t fpregs = scp->uc_mcontext.fpregs;
    unsigned char *reg = NULL;
    
    if (fpregs) {
        if (offset < 8) {
            reg = (unsigned char *) &fpregs->_st[offset];
        }
#ifdef FEATURE_SSE2
        else {
            struct _fpstate *fpstate;
            fpstate = (struct _fpstate*) scp->uc_mcontext.fpregs;
            if (fpstate->magic != 0xffff) {
                reg = (unsigned char *) &fpstate->_xmm[offset - 8];
            }
        }
#endif
    }
    return reg;
}

unsigned int
os_sigcontext_fpu_modes(ucontext_t *scp)
{
    unsigned int modes;
    unsigned short cw, sw;

    if (scp->uc_mcontext.fpregs == NULL) {
	cw = 0;
	sw = 0x3f;
    } else {
	cw = scp->uc_mcontext.fpregs->cw & 0xffff;
	sw = scp->uc_mcontext.fpregs->sw & 0xffff;
    }

    modes = ((cw & 0x3f) << 7) | (sw & 0x3f);

#ifdef FEATURE_SSE2
    /*
     * Add in the SSE2 part, if we're running the sse2 core.
     */
    if (fpu_mode == SSE2) {
        struct _fpstate *fpstate;
	unsigned long mxcsr;

        fpstate = (struct _fpstate*) scp->uc_mcontext.fpregs;
        if (fpstate->magic == 0xffff) {
            mxcsr = 0;
        } else {
            mxcsr = fpstate->mxcsr;
            DPRINTF(0, (stderr, "SSE2 modes = %08lx\n", mxcsr));
        }

	modes |= mxcsr;
    }
#endif

    modes ^= (0x3f << 7);
    return modes;
}

#elif defined(__x86_64)
unsigned long *
os_sigcontext_reg(ucontext_t *scp, int offset)
{
    switch (offset) {
      case 0:
	  return &scp->uc_mcontext.gregs[REG_RAX];
      case 2:
	  return &scp->uc_mcontext.gregs[REG_RCX];
      case 4:
	  return &scp->uc_mcontext.gregs[REG_RDX];
      case 6:
	  return &scp->uc_mcontext.gregs[REG_RBX];
      case 8:
	  return &scp->uc_mcontext.gregs[REG_RSP];
      case 10:
	  return &scp->uc_mcontext.gregs[REG_RBP];
      case 12:
	  return &scp->uc_mcontext.gregs[REG_RSI];
      case 14:
	  return &scp->uc_mcontext.gregs[REG_RDI];
      case 16:
	  return &scp->uc_mcontext.gregs[REG_R8];
      case 18:
	  return &scp->uc_mcontext.gregs[REG_R9];
      case 20:
	  return &scp->uc_mcontext.gregs[REG_R10];
      case 22:
	  return &scp->uc_mcontext.gregs[REG_R11];
      case 24:
	  return &scp->uc_mcontext.gregs[REG_R12];
      case 26:
	  return &scp->uc_mcontext.gregs[REG_R13];
      case 28:
	  return &scp->uc_mcontext.gregs[REG_R14];
      case 30:
	  return &scp->uc_mcontext.gregs[REG_R15];
    }
    abort();
}

unsigned long *
os_sigcontext_pc(ucontext_t *scp)
{
    return (unsigned long *) &scp->uc_mcontext.gregs[REG_EIP];
}

#elif defined(__arm__)
unsigned long *
os_sigcontext_reg(ucontext_t *scp, int offset)
{
    switch (offset) {
      case 0:
	  return (unsigned long *) &scp->uc_mcontext.arm_r0;
      case 1:
	  return (unsigned long *) &scp->uc_mcontext.arm_r1;
      case 2:
	  return (unsigned long *) &scp->uc_mcontext.arm_r2;
      case 3:
	  return (unsigned long *) &scp->uc_mcontext.arm_r3;
      case 4:
	  return (unsigned long *) &scp->uc_mcontext.arm_r4;
      case 5:
	  return (unsigned long *) &scp->uc_mcontext.arm_r5;
      case 6:
	  return (unsigned long *) &scp->uc_mcontext.arm_r6;
      case 7:
	  return (unsigned long *) &scp->uc_mcontext.arm_r7;
      case 8:
	  return (unsigned long *) &scp->uc_mcontext.arm_r8;
      case 9:
	  return (unsigned long *) &scp->uc_mcontext.arm_r9;
      case 10:
	  return (unsigned long *) &scp->uc_mcontext.arm_r10;
      case 11:
	  return (unsigned long *) &scp->uc_mcontext.arm_fp;
      case 12:
	  return (unsigned long *) &scp->uc_mcontext.arm_ip;
      case 13:
	  return (unsigned long *) &scp->uc_mcontext.arm_sp;
      case 14:
	  return (unsigned long *) &scp->uc_mcontext.arm_lr;
      case 15:
	  return (unsigned long *) &scp->uc_mcontext.arm_pc;
      default:
	  abort();
    }
}

unsigned char *
os_sigcontext_fpu_reg(ucontext_t *scp, int offset)
{
    abort();
}

unsigned int
os_sigcontext_fpu_modes(ucontext_t *scp)
{
    abort();
}
#elif defined(ppc)
/* The sigcontext is accessed directly; see SC_REG in ppc-lispregs.h. */
#else
#error "unknown architecture"
#endif

os_vm_address_t
os_validate(os_vm_address_t addr, os_vm_size_t len)
{
    int flags = MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE;

    if (addr)
      flags |= MAP_FIXED;

    addr = mmap(addr, len, OS_VM_PROT_ALL, flags, -1, 0);

    if (addr == (os_vm_address_t) - 1) {
	perror("mmap");
	return NULL;
    }

    return addr;
}

void
os_invalidate(os_vm_address_t addr, os_vm_size_t len)
{
    DPRINTF(0, (stderr, "os_invalidate %p %d\n", addr, len));

    if (munmap(addr, len) == -1)
	perror("munmap");
}

os_vm_address_t
os_map(int fd, int offset, os_vm_address_t addr, os_vm_size_t len)
{
    addr = mmap(addr, len,
		OS_VM_PROT_ALL,
		MAP_PRIVATE | MAP_FILE | MAP_FIXED, fd, (off_t) offset);

    if (addr == (os_vm_address_t) - 1)
	perror("mmap");

    return addr;
}

void
os_flush_icache(os_vm_address_t address, os_vm_size_t length)
{
#ifdef ppc
    extern void ppc_flush_icache(os_vm_address_t, os_vm_size_t);

    ppc_flush_icache(address, length);
#endif
}

void
os_protect(os_vm_address_t address, os_vm_size_t length, os_vm_prot_t prot)
{
    if (mprotect(address, length, prot) == -1)
	perror("mprotect");
}



static boolean
in_range_p(os_vm_address_t a, lispobj sbeg, size_t slen)
{
    char *beg = (char *) sbeg;
    char *end = (char *) sbeg + slen;
    char *adr = (char *) a;

    return (adr >= beg && adr < end);
}

boolean
valid_addr(os_vm_address_t addr)
{
    if (in_range_p(addr, READ_ONLY_SPACE_START, read_only_space_size)
	|| in_range_p(addr, STATIC_SPACE_START, static_space_size)
	|| in_range_p(addr, DYNAMIC_0_SPACE_START, dynamic_space_size)
	|| in_range_p(addr, DYNAMIC_1_SPACE_START, dynamic_space_size)
	|| in_range_p(addr, (lispobj) control_stack, control_stack_size)
	|| in_range_p(addr, (lispobj) binding_stack, binding_stack_size))
	return TRUE;
    return FALSE;
}


#if defined GENCGC

static void
sigsegv_handle_now(HANDLER_ARGS)
{
    interrupt_handle_now(signal, code, context);
}

static int tramp_signal;
static siginfo_t tramp_code;
static ucontext_t tramp_context;

static void
sigsegv_handler_tramp(void)
{
    sigsegv_handle_now(tramp_signal, &tramp_code, &tramp_context);
    assert(0);
}

void
sigsegv_handler(HANDLER_ARGS)
{
    os_context_t *os_context = (os_context_t *) context;
#if defined(i386) || defined(__x86_64)
    int fault_addr = os_context->uc_mcontext.cr2;
#else
    int fault_addr = (int) code->si_addr;
#endif

#ifdef RED_ZONE_HIT
    if (os_control_stack_overflow((void *) fault_addr, os_context))
	return;
#endif
    if (gc_write_barrier(code->si_addr))
	return;
    DPRINTF(0, (stderr, "sigsegv: PC: %#lx\n", SC_PC(os_context)));

#ifdef RED_ZONE_HIT
    {
	/* Switch back to the normal stack and invoke the Lisp signal
	   handler there.  Global variables are used to pass the context
	   to the other stack. */
	tramp_signal = signal;
	tramp_code = *code;
	tramp_context = *os_context;
	SC_PC(os_context) = (unsigned long) sigsegv_handler_tramp;
	return;
    }
#endif

    sigsegv_handle_now(signal, code, os_context);
}
#else
static void
sigsegv_handler(HANDLER_ARGS)
{
    os_vm_address_t addr;

    DPRINTF(0, (stderr, "sigsegv\n"));
#ifdef i386
    interrupt_handle_now(signal, contextstruct);
#elif defined(__arm__)
    abort();
#else
#define CONTROL_STACK_TOP (((char*) control_stack) + control_stack_size)

    addr = arch_get_bad_addr(signal, code, context);

    if (addr != NULL && context->sc_regs[reg_ALLOC] & (1 << 63)) {
	context->sc_regs[reg_ALLOC] -= (1 << 63);
	interrupt_handle_pending(context);
    } else if (addr > CONTROL_STACK_TOP && addr < (os_vm_address_t)binding_stack) {
	fprintf(stderr, "Possible stack overflow at 0x%08lX!\n", addr);
	/* try to fix control frame pointer */
	while (!((lispobj)control_stack <= *current_control_frame_pointer &&
		 *current_control_frame_pointer <= CONTROL_STACK_TOP))
	    ((char *) current_control_frame_pointer) -= sizeof(lispobj);
	ldb_monitor();
    } else if (!interrupt_maybe_gc(signal, code, context))
	interrupt_handle_now(signal, code, context);
#endif
}
#endif

static void
sigbus_handler(HANDLER_ARGS)
{
    DPRINTF(1, (stderr, "sigbus:\n"));	/* there is no sigbus in linux??? */
    interrupt_handle_now(signal, code, context);
}

void
os_install_interrupt_handlers(void)
{
    interrupt_install_low_level_handler(SIGSEGV, sigsegv_handler);
    interrupt_install_low_level_handler(SIGBUS, sigbus_handler);
}

/* Some symbols, most notably stat and lstat, don't appear at all in
   the glibc .so files as a result of preprocessor and linker magic /
   braindamage.  So, try falling back to a stub in linux-stubs.S that
   will call the proper function if it's one of those. */

static void *
dlsym_fallback(void *handle, const char *name)
{
    char newsym[1024];
    void *sym_addr;

    strcpy(newsym, "PVE_stub_");
    strcat(newsym, name);
    sym_addr = dlsym(handle, newsym);
#ifdef DEBUG
    if (sym_addr == 0) {
	fputs(dlerror(), stderr);
    }
#endif
    return sym_addr;
}

void *
os_dlsym(const char *sym_name, lispobj lib_list)
{
    static void *program_handle;
    void *sym_addr = 0;

    if (!program_handle)
	program_handle = dlopen((void *) 0, RTLD_LAZY | RTLD_GLOBAL);
    if (lib_list != NIL) {
	lispobj lib_list_head;

	for (lib_list_head = lib_list;
	     lib_list_head != NIL; lib_list_head = (CONS(lib_list_head))->cdr) {
	    struct cons *lib_cons = CONS(CONS(lib_list_head)->car);
	    struct sap *dlhandle = (struct sap *) PTR(lib_cons->car);

	    sym_addr = dlsym((void *) dlhandle->pointer, sym_name);
	    if (sym_addr)
		return sym_addr;
	}
    }
    sym_addr = dlsym(program_handle, sym_name);
    if (!sym_addr && dlerror()) {
	return dlsym_fallback(program_handle, sym_name);
    } else {
	return sym_addr;
    }
}

#if defined(i386) || defined(__x86_64)
void
restore_fpu(ucontext_t *context)
{
    if (context->uc_mcontext.fpregs) {
	short cw = context->uc_mcontext.fpregs->cw;
        DPRINTF(0, (stderr, "restore_fpu:  cw = %08x\n", cw));
	__asm__ __volatile__ ("fldcw %0" : : "m" (*&cw));
#ifdef FEATURE_SSE2
        if (fpu_mode == SSE2) {
            struct _fpstate *fpstate;
            unsigned int mxcsr;
            
            fpstate = (struct _fpstate*) context->uc_mcontext.fpregs;
            if (fpstate->magic != 0xffff) {
                mxcsr = fpstate->mxcsr;
                DPRINTF(0, (stderr, "restore_fpu:  mxcsr (raw) = %04x\n", mxcsr));
                __asm__ __volatile__ ("ldmxcsr %0" :: "m" (*&mxcsr));
            }
        }
#endif        
    }
}
#elif defined(__arm__)
void
restore_fpu(ucontext_t *context)
{
    abort();
}
#endif

#ifdef i386
boolean
os_support_sse2(void)
{
    return TRUE;
}
#endif

/*
 * Return a new string containing the path to an OS-dependent location
 * where temporary files/directories can be stored.  The string must
 * end with a slash.  If NULL is returned, such a location could not
 * be found or some other error happened.
 *
 * Caller must call free() on the string returned.
 */
char *
os_temporary_directory(void)
{
    /*
     * If the TMP envvar is set, use that as the temporary directory.
     * Otherwise, just assume "/tmp" will work.
     */
    char *tmp;
    size_t len;
    char *result;

    tmp = getenv("TMP");
    if (tmp == NULL) {
	return strdup("/tmp/");
    }
    len = strlen(tmp);
    if (tmp[len] == '/') {
	return strdup(tmp);
    }
    result = malloc(len + 2);
    if (result) {
	sprintf(result, "%s/", tmp);
    }
    return result;
}
