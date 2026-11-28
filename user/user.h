#pragma once

#include <stddef.h>
#include <stdint.h>

typedef __builtin_va_list va_list;

#ifdef MY_KERNEL
#define my_sleep sleep
#define my_getticks getticks
#define my_malloc malloc
#define my_calloc calloc
#define my_realloc realloc
#define my_free free
#define my_printf printf
#define my_fprintf fprintf
#define my_vfprintf vfprintf
#define my_snprintf snprintf
#define my_vsnprintf vsnprintf
#define my_strcmp strcmp
#define my_strncmp strncmp
#define my_strcasecmp strcasecmp
#define my_strncasecmp strncasecmp
#define my_strchr strchr
#define my_strrchr strrchr
#define my_strstr strstr
#define my_strlen strlen
#define my_strncpy strncpy
#define my_strdup strdup
#define my_toupper toupper
#define my_tolower tolower
#define my_putchar putchar
#define my_puts puts
#define my_memmove memmove
#define my_memcpy memcpy
#define my_atoi atoi
#define my_atof atof
#define my_abs abs
#define my_fabs fabs
#define my_exit exit
#define my_memset memset
#define my_fopen fopen
#define my_fclose fclose
#define my_fread fread
#define my_fwrite fwrite
#define my_fseek fseek
#define my_ftell ftell
#define my_fflush fflush
#define my_system system
#define my_mkdir mkdir
#define my_remove remove
#define my_rename rename
#define my_stderr stderr
#define my_snd_flush snd_flush
#define my_kbd_getkeys kbd_getkeys
#endif

extern void _kbd_getkeys(char* keys);
void my_kbd_getkeys(char* keys);

extern void _snd_flush(char last_index);
void my_snd_flush(char last_index);

extern void _syscall(int no);
extern void _sleep(int ms);
extern uint64_t _getticks();
extern void _printf(const char* format);
extern void _heap_grow();
extern void _exit(int exit_code);
extern void _fopen(const char* path);
extern size_t _fread(void* buffer, size_t size, size_t count, void* stream);
extern void _fseek(void* stream, long offset, int origin);
extern long _ftell(void* stream);
const unsigned short** __ctype_b_loc(void);

void my_sleep(int ms) {
  _sleep(ms);
}

uint64_t my_getticks() {
  return _getticks();
}

// This is the user library.
// It's implementation is driven by Doom.
//
// TODO
//
// - many functions are needed in the kernel too. how can I reuse them?
// - find docs of all functions and fix return value and arguments
// - decide test strategy for user library
// - design memory allocator and syscalls how does that work?
// - design file syscalls
// - what's the minimum? i.e. file write support seems to be needed for demos
// and screenshots. mkdir is used to create config directory

// How would malloc work?
// There is a user heap. From the heap we give out memory as we usually do.
// If there is no memory available we need to grow the heap. This is a syscall.
// It goes to the kernel and allocates new pages for the heap. Let's say one.
// Then it goes back to the user space and tries to allocate.

// malloc allocates memory.
// On failure malloc returns nullptr.
void* my_malloc(size_t size);

// calloc allocates memory for num objects of size size and zeroes it.
// On failure calloc returns nullptr.
void* my_calloc(size_t num, size_t size);

// realloc expands or shrinks an allocation if possible.
// case 1:
// there is space available:
// case 2:
// there is no space: allocate new memory and copy data.
//
// If called with ptr=nullptr it behaves like malloc.
void* my_realloc(void* ptr, size_t new_size);

// Free works as our kernel free. If enough is freed pages should be
// deallocated. This can become tricky if there is fragmentation.
void my_free(void* ptr);

int my_printf(const char* format, ...);
int my_fprintf(void* stream, const char* format, ...);
int my_vfprintf(void* stream, const char* format, va_list vlist);
int my_snprintf(char* buffer, size_t bufsz, const char* format, ...);
int my_vsnprintf(char* buffer, size_t bufsz, const char* format, va_list vlist);

// strcmp compares two null-terminated strings lexicographically.
// Returns
// a negative value if lhs before rhs
// zero if lhs = rhs
// a positive value if lhs after rhs
int my_strcmp(const char* lhs, const char* rhs);

// strncmp behaves like strcmp but only for count characters.
int my_strncmp(const char* lhs, const char* rhs, size_t count);

// strcasecmp behaves like strcmp but ignores case.
int my_strcasecmp(const char* s1, const char* s2);

// strncasecmp behaves like strcasecmp but only for count characters.
int my_strncasecmp(const char* s1, const char* s2, size_t count);

// strchr finds ch inside str after casting to char.
// The terminating null byte can be found.
char* my_strchr(const char* str, int ch);

// strstr finds sunstr in str. The terminating null bytes are not compared.
char* my_strstr(const char* str, const char* substr);

// strlen
size_t my_strlen(const char* str);

// strncpy copies at most count characters from src to dest.
// If count is reached before all of src is copied the resulting string is not
// null-terminated. If count is not reached after copying the null-terminator of
// src then the rest is filled with more null-terminators.
char* my_strncpy(char* dest, const char* src, size_t count);

// strdup allocates new memory and copies the string.
char* my_strdup(const char* str1);

// toupper converts ch to uppercase
int my_toupper(int ch);

int my_tolower(int ch);

// putchar writes ch to stdout
int my_putchar(int ch);

// puts writes every character except the null-terminator of str to stdout.
int my_puts(const char* str);

// memmove copies count characters from src to dest.
// src and dest may overlap.
void* my_memmove(void* dest, const void* src, size_t count);

void* my_memcpy(void* dest, const void* src, size_t count);

// atoi converts byte string str to an integer.
// str can have leading spaces and + or -.
int my_atoi(const char* str);

double my_atof(const char* str);

int my_abs(int n);
double my_fabs(double arg);

// exit terminates the program with exit_code.
// functions registered with atexit are executed.
// C streams are flushed and closed.
// Files created by tmpfile are removed.
void my_exit(int exit_code);

void* my_memset(void* dest, int ch, size_t count);

// fopen opens the file filename and returns a handle.
void* my_fopen(const char* filename, const char* mode);

// fclose closes the file stream and flushes it.
int my_fclose(void* stream);

// fread
size_t my_fread(void* buffer, size_t size, size_t count, void* stream);

// fwrite
size_t my_fwrite(const void* buffer, size_t size, size_t count, void* stream);

// fseek sets the position in the stream to offset starting from origin.
// origin can be
// SEEK_SET
// SEEK_CUR
// SEEK_END
int my_fseek(void* stream, long offset, int origin);

// ftell returns the position in stream stream
long my_ftell(void* stream);

// fflush writes any buffered data in the stream
int my_fflush(void* stream);

// system calls the default shell with the parameter command.
// Returns the return value of the command.
int my_system(const char* command);

int my_mkdir(const char* path, int mode);
int my_remove(const char* path);
int my_rename(const char* oldpath, const char* newpath);
