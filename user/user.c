#include "user.h"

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

#include <stdint.h>

#define _ISupper (1 << 0)
#define _ISlower (1 << 1)
#define _ISalpha (1 << 2)
#define _ISdigit (1 << 3)
#define _ISxdigit (1 << 4)
#define _ISspace (1 << 5)
#define _ISprint (1 << 6)
#define _ISgraph (1 << 7)
#define _ISblank (1 << 8)
#define _IScntrl (1 << 9)
#define _ISpunct (1 << 10)
#define _ISalnum (1 << 11)

static unsigned short my_ctype_table[384];
static int ctype_initialized = 0;

static void init_my_ctype_table(void) {
  for (int i = -128; i < 256; ++i) {
    unsigned short flags = 0;
    unsigned char c = (unsigned char)i;

    if (c >= 'A' && c <= 'Z')
      flags |= _ISupper | _ISalpha | _ISalnum;
    if (c >= 'a' && c <= 'z')
      flags |= _ISlower | _ISalpha | _ISalnum;
    if (c >= '0' && c <= '9')
      flags |= _ISdigit | _ISxdigit | _ISalnum;
    if ((c >= 0x09 && c <= 0x0D) || c == ' ')
      flags |= _ISspace;
    if (c == ' ' || c == '\t')
      flags |= _ISblank;
    if (c >= 0x20 && c <= 0x7E)
      flags |= _ISprint;
    if ((c >= 0x21 && c <= 0x7E))
      flags |= _ISgraph;
    if ((c >= 0x21 && c <= 0x2F) || (c >= 0x3A && c <= 0x40) ||
	(c >= 0x5B && c <= 0x60) || (c >= 0x7B && c <= 0x7E))
      flags |= _ISpunct;
    if (c < 0x20 || c == 0x7F)
      flags |= _IScntrl;

    my_ctype_table[i + 128] = flags;
  }
  ctype_initialized = 1;
}

const unsigned short** __ctype_b_loc(void) {
  static const unsigned short* p = NULL;

  if (!ctype_initialized) {
    init_my_ctype_table();
    p = my_ctype_table + 128;
  }

  return &p;
}

void my_snd_flush(char last_index) {
  _snd_flush(last_index);
}

void my_kbd_getkeys(char* keys) {
  _kbd_getkeys(keys);
}

// How would malloc work?
// There is a user heap. From the heap we give out memory as we usually do.
// If there is no memory available we need to grow the heap. This is a syscall.
// It goes to the kernel and allocates new pages for the heap. Let's say one.
// Then it goes back to the user space and tries to allocate.

typedef struct memory {
  unsigned char checksum;
  unsigned int size;
  void* next;
} memory;

// We need to init this somehow.
memory dummy = {.checksum = 0xee, .size = 0, .next = nullptr};
memory* heap_head = &dummy;
memory** heap = &heap_head;

long long heap_end = 0x00007fffffffffff + 1 - 0x100000000;

/*
  0000000000600000-0000000000800000 0000000000200000 urw
00007ffeffe00000-00007fff00000000 0000000000200000 urw
00007fffffe00000-ffff800000000000 0000000000200000 urw
*/

/* some bug. memory addresses are not on the heap.

   syscall: printf format=malloc: 0xFA048
   syscall: printf format=zone memory: 0xFA048, 0x600000 allocated for zone
   syscall: printf format=malloc: 0x6FA058
*/

void heap_grow() {
  // do a syscall to grow the heap.
  // create a new memory struct to describe new memory

  // let's say for now we always get 2mb more. let's also say we know that we
  // start the heap at X. Then we know how much it grows.
  // X = 0x00007fffffffffff - 4gb (0x100000000)
  _heap_grow();

  // create new memory objetc
  memory* m = (memory*)heap_end;
  m->checksum = 0xee;
  m->size = 5 * 0x200000 - sizeof(memory);
  m->next = nullptr;

  heap_end += 5 * 0x200000;

  memory* cur = *heap;
  while (cur->next != nullptr) {
    cur = cur->next;
  }

  cur->next = m;
}

// malloc allocates memory.
// On failure malloc returns nullptr.
void* my_malloc(size_t size) {
  bool is_first_try = true;

top:
  memory* cur = *heap;
  memory* prev = nullptr;
  while (cur != nullptr) {
    if (cur->size >= size) {
      // big enough
      if (cur->size >= size + sizeof(memory)) {
	// it's big enough to split.
	memory* m = (memory*)((unsigned long)cur + sizeof(memory) + size);
	m->checksum = 0xee;
	// assert >= 0
	m->size = cur->size - size - sizeof(memory);
	m->next = cur->next;

	cur->size = size;
	cur->next = m;
      }

      // remove from list.
      // With the dummy we always have a prev I guess.
      // But in case I implement merging it might be merged away.
      // Can this be a double pointer somehow?
      if (prev != nullptr) {
	prev->next = cur->next;
      }

      // return address after header.
      // my_printf("malloc: %x\n", cur + 1);
      return cur + 1;
    }

    prev = cur;
    cur = cur->next;
  }

  if (is_first_try) {
    // grow heap
    heap_grow();
    is_first_try = false;
    goto top;
  }
  // We have a heap that's a linked list of free memory.
  // In the beginning it's empty.
  // We check if there is something that is big enough to house our size.
  // 1. it would be good if we could immediately know whether there is enough
  // memory and else call grow heap.
  // 2. it would be good to easily find something that is just big enough to not
  // fragment too much. For now we ignore 1 and 2. If there is nothing free, we
  // grow the heap and retry. If we find something it's possibly too big. We
  // want to break it up. When we break it up it needs to be big enough to house
  // another memory header. If not we just return more memory than requested.

  my_printf(
      "OMG OMG OMG WE RETURN 0!!!!!!!!!!!!!!\nOMG OMG OMG WE RETURN "
      "0!!!!!!!!!!!!!!\nOMG OMG OMG WE RETURN 0!!!!!!!!!!!!!!\nOMG OMG OMG WE "
      "RETURN 0!!!!!!!!!!!!!!\nOMG OMG OMG WE RETURN 0!!!!!!!!!!!!!!\nOMG OMG "
      "OMG WE RETURN 0!!!!!!!!!!!!!!\n");

  return 0;
}

// calloc allocates memory for num objects of size size and zeroes it.
// On failure calloc returns nullptr.
void* my_calloc(size_t num, size_t size) {
  void* m = my_malloc(num * size);
  my_memset(m, 0, num * size);
  return m;
}

// realloc expands or shrinks an allocation if possible.
// case 1:
// there is space available:
// case 2:
// there is no space: allocate new memory and copy data.
//
// If called with ptr=nullptr it behaves like malloc.
void* my_realloc(void* ptr, size_t new_size) {
  if (ptr == nullptr) {
    return my_malloc(new_size);
  }

  memory* m = (memory*)ptr - 1;

  if (m->checksum != 0xee) {
    return nullptr;
  }

  my_printf("realloc: size=%d new_size=%d\n", m->size, new_size);

  if (new_size <= m->size) {
    return ptr;
  }

  void* p = my_malloc(new_size);
  my_memcpy(p, ptr, m->size);

  my_free(ptr);

  return p;
}

// Free works as our kernel free. If enough is freed pages should be
// deallocated. This can become tricky if there is fragmentation.
void my_free(void* ptr) {
  //_printf("free");
  //_syscall(103);
}

unsigned char* reverse(unsigned char* buffer, int length) {
  unsigned char* start = buffer;
  unsigned char* end = buffer + length - 1;
  while (start < end) {
    unsigned char tmp = *start;
    *start++ = *end;
    *end-- = tmp;
  }
  return buffer;
}

char digit(int value) {
  // Hack: jumps over ascii values between 9 and A to display hex.
  if (value > 9) {
    return '0' + 7 + value;
  } else {
    return '0' + value;
  }
}

char* itoa(int value, char* buffer, unsigned int base) {
  char* s = buffer;
  // This seems too specific to base 10?
  // Answer from stdlib:
  // If base is 10 and value is negative, the resulting string is preceded with
  // a minus sign (-). With any other base, value is always considered unsigned.
  if (base == 10 && value < 0) {
    *s++ = '-';
    ++buffer;
    value = -value;
  }
  while (value >= base) {
    int remainder = value % base;
    value /= base;
    *s++ = digit(remainder);
  }
  *s++ = digit(value);
  if (base == 16) {
    *s++ = 'x';
    *s++ = '0';
  }
  *s = 0;
  reverse(buffer, s - buffer);
  return buffer;
}

unsigned char* ltoa(long long value, unsigned char* buffer, int base) {
  unsigned char* s = buffer;
  // This seems too specific to base 10?
  // Answer from stdlib:
  // If base is 10 and value is negative, the resulting string is preceded with
  // a minus sign (-). With any other base, value is always considered unsigned.
  if (base == 10 && value < 0) {
    *s++ = '-';
    ++buffer;
    value = -value;
  }
  while (value >= base) {
    // printf("print: base %d, value %d\n", base, value);
    long long remainder = value % base;
    value /= base;
    *s++ = digit(remainder);
  }
  *s++ = digit(value);
  if (base == 16) {
    *s++ = 'x';
    *s++ = '0';
  } else if (base == 2) {
    *s++ = 'b';
    *s++ = '0';
  }
  *s = 0;
  reverse(buffer, s - buffer);
  return buffer;
}

#define va_start(v, l) __builtin_va_start(v, l)
#define va_arg(v, l) __builtin_va_arg(v, l)
#define va_end(v) __builtin_va_end(v)
#define va_copy(d, s) __builtin_va_copy(d, s)

int my_printf(const char* format, ...) {
  // similar to kernel printf, but instead of rendering each character into the
  // video buffer, write it to a local buffer, then send it via syscall.

  char buf[4096] = {};

  va_list args;
  va_start(args, format);
  my_vsnprintf(buf, sizeof(buf), format, args);
  va_end(args);

  _printf(buf);
  return 0;
}

int my_fprintf(void* stream, const char* format, ...) {
  // my_printf("UNIMPLEMENTED fprintf stream=%d\n", stream);

  va_list args;
  va_start(args, format);
  my_vfprintf(stream, format, args);
  va_end(args);
}

int my_vfprintf(void* stream, const char* format, va_list vlist) {
  // _printf("UNIMPLEMENTED vfprintf");

  char buf[4096] = {};

  my_vsnprintf(buf, sizeof(buf), format, vlist);

  _printf(buf);
}

int my_snprintf(char* buffer, size_t bufsz, const char* format, ...) {
  // _printf("snprintf");
  //_printf(format);

  va_list args;
  va_start(args, format);
  my_vsnprintf(buffer, bufsz, format, args);
  va_end(args);

  return 0;
}

const int is_digit(char ch) {
  return ch >= 48 && ch <= 57;
}
int my_vsnprintf(char* buffer,
		 size_t bufsz,
		 const char* format,
		 va_list vlist) {
  unsigned int idx = 0;
  char temp_buf[65];

  if (bufsz == 0)
    return 0;

  while (*format != 0) {
    if (idx >= bufsz - 1)
      break;

    char c = *format;
    if (c == '%') {
      c = *++format;
      if (c == 0)
	break;

      // hacky ad hoc modifier parsing.
      int ignored_length = 0;
      int precision = 0;
      switch (c) {
	case '.':
	  c = *++format;
	  if (c == 0)
	    goto end;
	  switch (c) {
	    case '*':
	      ignored_length = va_arg(vlist, int);
	      break;
	    default:
	      if (is_digit(c)) {
		// may need to parse more than one but for simplicity..
		precision = c - 48;
	      }
	      // panic()
	      break;
	  }
	  c = *++format;
	  if (c == 0)
	    goto end;
	  break;
      }

      const char* str_ptr = nullptr;
      int padding = 0;
      char pad_char = '0';

      switch (c) {
	case 'i':
	case 'd': {
	  int d = va_arg(vlist, int);
	  itoa(d, temp_buf, 10);
	  str_ptr = temp_buf;
	  if (precision > 0) {
	    int len = my_strlen(temp_buf);
	    padding = precision - len;
	  }
	  break;
	}
	case 'c': {
	  char ch = (char)va_arg(vlist, int);
	  temp_buf[0] = ch;
	  temp_buf[1] = 0;
	  str_ptr = temp_buf;
	  break;
	}
	case 's': {
	  str_ptr = va_arg(vlist, char*);
	  if (!str_ptr)
	    str_ptr = "(null)";
	  pad_char = ' ';
	  break;
	}
	case 'x': {
	  int h = va_arg(vlist, int);
	  itoa(h, temp_buf, 16);
	  str_ptr = temp_buf;
	  break;
	}
	case 'p': {
	  long long h = va_arg(vlist, long long);
	  ltoa(h, (unsigned char*)temp_buf, 16);
	  str_ptr = temp_buf;
	  break;
	}
	case 'b':
	  //  u64 b = va_arg(vlist, u64);
	  // print_binary(b);
	  break;
      }

      if (str_ptr) {
	if (padding < 0)
	  padding = 0;

	// write padding (if any)
	while (padding > 0 && idx < bufsz - 1) {
	  buffer[idx++] = pad_char;
	  padding--;
	}

	// write string content
	int count = 0;
	while (*str_ptr && idx < bufsz - 1) {
	  if (c == 's' && precision > 0 && count >= precision)
	    break;
	  buffer[idx++] = *str_ptr++;
	  count++;
	}
      }

    } else {
      // regular character
      if (idx < bufsz - 1) {
	buffer[idx++] = c;
      }
    }
    ++format;
  }

end:
  if (bufsz > 0) {
    if (idx < bufsz) {
      buffer[idx] = 0;
    } else {
      buffer[bufsz - 1] = 0;
    }
  }

  return 0;
}

int __isoc99_sscanf(const char* s, const char* fmt, ...) {}

int my_errno = 0;

int* __errno_location(void) {
  return &my_errno;
}

// strcmp compares two null-terminated strings lexicographically.
// Returns
// a negative value if lhs before rhs
// zero if lhs = rhs
// a positive value if lhs after rhs
int my_strcmp(const char* lhs, const char* rhs) {
  /* _printf("strcmp"); */
  /* _printf(lhs); */
  /* _printf(rhs); */

  while (*lhs && (*lhs == *rhs)) {
    lhs++;
    rhs++;
  }
  return *(unsigned char*)lhs - *(unsigned char*)rhs;
}

// strncmp behaves like strcmp but only for count characters.
int my_strncmp(const char* lhs, const char* rhs, size_t count) {
  /*   _printf("strncmp"); */
  /*   _printf(lhs); */
  /*   _printf(rhs); */

  while (*lhs && count-- > 0) {
    if (*lhs != *rhs) {
      return *lhs - *rhs;
    }

    lhs++;
    rhs++;
  }

  return 0;
}

// strcasecmp behaves like strcmp but ignores case.
int my_strcasecmp(const char* s1, const char* s2) {
  _printf("strcasecmp");
  /* _printf(s1); */
  /* _printf(s2); */

  while (*s1) {
    char l = my_tolower(*s1++);
    char r = my_tolower(*s2++);

    if (l != r) {
      return l - r;
    }
  }

  return 0;
}

/* (lldb) p patchlookup[417] */
/* (int) - 1 */
/*   (lldb) p *texture */
/* (texture_t) { */
/*   name = "TEKWALL4" */
/*   width = 128 */
/*   height = 128 */
/*   index = 0 */
/*   next = NULL */
/*   patchcount = 1 */
/*   patches = { */
/*     [0] = (originx = 0, originy = 0, patch = -1) */
/*   } */
/* } */

// bug? /
// My_Playing: channel=0
// W_GetNumForName: dsdmact�0�f not found!

// My_CloseAudio
// My_QuitSubSystem: flags=16

// strncasecmp behaves like strcasecmp but only for count characters.
int my_strncasecmp(const char* s1, const char* s2, size_t count) {
  while (count-- > 0) {
    char l = my_tolower(*s1++);
    char r = my_tolower(*s2++);

    if (l != r) {
      return l - r;
    }
    if (l == 0) {
      return 0;
    }
  }

  return 0;
}

// strchr finds ch inside str after casting to char.
// The terminating null byte can be found.
char* my_strchr(const char* str, int ch) {
  _printf("UNIMPLEMENTED strchr");
  _printf(str);
  return nullptr;
}

char* my_strrchr(const char* str, int ch) {
  _printf("UNIMPLEMENTED strrchr");
  _printf(str);
  return 0;
}

// strstr finds sunstr in str. The terminating null bytes are not compared.
char* my_strstr(const char* str, const char* substr) {
  _printf("UNIMPLEMENTED strstr");
  _printf(str);
  _printf(substr);
  return 0;
}

// strlen
size_t my_strlen(const char* str) {
  int i = 0;
  while (*str++ != '\0') {
    i++;
  }
  return i;
}

// strncpy copies at most count characters from src to dest.
// If count is reached before all of src is copied the resulting string is not
// null-terminated. If count is not reached after copying the null-terminator of
// src then the rest is filled with more null-terminators.
char* my_strncpy(char* dest, const char* src, size_t count) {
  char* s = dest;
  for (size_t i = 0; i < count; i++) {
    *dest++ = *src++;
  }
  return s;
}

// strdup allocates new memory and copies the string.
char* my_strdup(const char* str1) {
  int l = my_strlen(str1) + 1;
  char* s = my_malloc(l);
  my_memcpy(s, str1, l);
  return s;
}

int my_tolower(int ch) {
  if (ch >= 65 && ch <= 90) {
    return ch + 32;
  }
  return ch;
}

// toupper converts ch to uppercase
int my_toupper(int ch) {
  if (ch >= 97 && ch <= 122) {
    return ch - 32;
  }
  return ch;
}

// putchar writes ch to stdout
int my_putchar(int ch) {}

// puts writes every character except the null-terminator of str to stdout.
int my_puts(const char* str) {}

// memmove copies count characters from src to dest.
// src and dest may overlap.
void* my_memmove(void* dest, const void* src, size_t count) {
  return my_memcpy(dest, src, count);
}

void* my_memcpy(void* dest, const void* src, size_t count) {
  //  my_printf("memcpy: dest=%x src=%x count=%d\n", dest, src, count);
  for (size_t i = 0; i < count; i++) {
    ((unsigned char*)dest)[i] = ((unsigned char*)src)[i];
  }
  return dest;
}

// atoi converts byte string str to an integer.
// str can have leading spaces and + or -.
int my_atoi(const char* str) {}

double my_atof(const char* str) {}

int my_abs(int n) {
  if (n >= 0) {
    return n;
  } else {
    return -n;
  }
}

double my_fabs(double n) {
  if (n >= 0) {
    return n;
  } else {
    return -n;
  }
}

// exit terminates the program with exit_code.
// functions registered with atexit are executed.
// C streams are flushed and closed.
// Files created by tmpfile are removed.
void my_exit(int exit_code) {
  _exit(exit_code);
}

void* my_memset(void* dest, int ch, size_t count) {
  if (dest == NULL) {
    my_printf(
	"OMGOMGMGOGMOGMGOMGOMGOGM ITS NULL\n"
	"OMGOMGMGOGMOGMGOMGOMGOGM ITS NULL\n"
	"OMGOMGMGOGMOGMGOMGOMGOGM ITS NULL\n"
	"OMGOMGMGOGMOGMGOMGOMGOGM ITS NULL\n"
	"OMGOMGMGOGMOGMGOMGOMGOGM ITS NULL\n"
	"OMGOMGMGOGMOGMGOMGOMGOGM ITS NULL\n"
	"OMGOMGMGOGMOGMGOMGOMGOGM ITS NULL\n");
  }

  for (size_t i = 0; i < count; i++) {
    ((char*)dest)[i] = ch;
  }
  return dest;
}

int stderr = 1;

// fopen opens the file filename and returns a handle.
void* my_fopen(const char* filename, const char* mode) {
  // How could I implement this quickly?
  // Rading a whole file and putting it into some buffer seems easiest.
  // So open reads in a file.
  // Who allocates memory?
  // Should be the user program on the heap..
  // If the kernel creates the buffer where do we map it?
  // Not into the heap.. it's a distraction.
  // Is there a separate space for files?
  // Do we keep it in kernel memory until close? Seems insecure.
  //
  // Maybe user reserves space. We tell the kernel the address and map it?
  // It would need to be aligned.
  //
  // Let's ignore security. We allocate it in the kernel and map it to the user
  // somehow.
  //
  // Read will then just read from this location.
  //
  // Close will dealloc the memory.
  //
  // Just for simplicity
  // my_printf("fopen: %s\n", filename);

  // Steps to make this work
  // 1. Change allocator to be able to allocate more than 2mb. wad file is 12
  // mb.
  // 2. Load wad file into allocated memory.
  // 3. Map memory into user space.
  // 4. Read from this.
  // 5. There probably needs to be a file handle registry to know some metadata
  // about the file?
  // Could be a header in memory similar to malloc memory structs.
  _fopen(filename);

  return (void*)0x123;
}

// fclose closes the file stream and flushes it.
int my_fclose(void* stream) {
  _syscall(201);
  return 0;
}

// fread
size_t my_fread(void* buffer, size_t size, size_t count, void* stream) {
  return _fread(buffer, size, count, stream);
}

// fwrite
size_t my_fwrite(const void* buffer, size_t size, size_t count, void* stream) {
  _syscall(203);
}

// fseek sets the position in the stream to offset starting from origin.
// origin can be
// SEEK_SET
// SEEK_CUR
// SEEK_END
int my_fseek(void* stream, long offset, int origin) {
  // my_printf("fseek: stream=%d offset=%d origin=%d\n", stream, offset,
  // origin);
  _fseek(stream, offset, origin);
  return 0;
}

// ftell returns the position in stream stream
long my_ftell(void* stream) {
  //_printf("ftell");
  long ret = _ftell(stream);
  // my_printf("ftell: %d", ret);
  return ret;
}

// fflush writes any buffered data in the stream
int my_fflush(void* stream) {}

// system calls the default shell with the parameter command.
// Returns the return value of the command.
int my_system(const char* command) {
  return 1;
}

int my_mkdir(const char* path, int mode) {}
int my_remove(const char* path) {}
int my_rename(const char* oldpath, const char* newpath) {}
