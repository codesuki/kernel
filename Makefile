KERNEL = kernel.bin
ISO = kernel.iso

ASM_SOURCES = $(wildcard *.s)
OBJECTS = $(ASM_SOURCES:.s=.o)

C_SOURCES = $(wildcard *.c)
OBJECTS += $(C_SOURCES:.c=.o)

# ref: https://make.mad-scientist.net/papers/advanced-auto-dependency-generation/
DEPDIR := .deps
DEPFLAGS = -MT $@ -MMD -MP -MF $(DEPDIR)/$*.d

UNAME := $(shell uname)
ifeq ($(UNAME),Linux)
	LD := ld
	CC := clang
endif
ifeq ($(UNAME),Darwin)
	LD := x86_64-elf-ld
	CC := x86_64-elf-gcc
endif

LDFLAGS = -T linker.ld -nostdlib -z max-page-size=0x1000 -Map kernel.map

# -mgeneral-regs-only disables usage of sse registers, etc.
# We would have to restore them on every context switch. For now I delay this.
# ref: https://gcc.gnu.org/bugzilla/show_bug.cgi?id=70738

# Without -fno-math-errno calling __builtin_sin tries to link against libm.
CFLAGS = -g -Wall -Wextra -ffreestanding -mno-red-zone -std=c23 -mgeneral-regs-only -m64 -mcmodel=kernel -fno-math-errno -fno-stack-protector

AS = nasm
ASFLAGS = -f elf64 -g -F dwarf

.PHONY: all clean run debug bochs lldb

all: $(ISO)

clean:
	@rm -f $(OBJECTS) $(KERNEL) $(ISO) hdd.img
	@rm -rf dist/


QEMU_SHARED = qemu-system-x86_64 -hda hdd.img -cdrom $(ISO) -boot d -no-reboot -no-shutdown

QEMU_DEFAULT = -serial stdio # --trace "*pci*" --trace "*AC97*" --trace "ac97_*" --trace "memory_region_ops_*pci*" --trace "guest_io_*"

#-d int is
# show interrupts/exceptions in short format
# -s is
# shorthand for -gdb tcp::1234
# -S is
# freeze CPU at startup (use 'c' to start execution)
QEMU_DEBUG = -d int -s -S -monitor stdio

#QEMU_NET = -netdev tap,id=vmnet,ifname=tap0,script=no,downscript=no -device rtl8139,netdev=vmnet,mac=52:54:00:12:34:56 -object filter-dump,id=f1,netdev=vmnet,file=dump.dat

QEMU_SOUND = -audiodev pa,id=snd0 -device AC97,audiodev=snd0,addr=0x05

# macos
#-netdev vmnet-shared,id=vmnet -device rtl8139,netdev=vmnet
#-netdev vmnet-bridged,id=vmnet,ifname=en0 -device rtl8139,netdev=vmnet

run: $(ISO)
	$(QEMU_SHARED) $(QEMU_DEFAULT) $(QEMU_NET) $(QEMU_SOUND)

	#-drive id=disk,file=hdd.img,if=none -device ahci,id=ahci -device ide-hd,drive=disk,bus=ahci.0 \
# -machine q35 # for PCIe
	#-netdev vmnet-bridged,id=vmnet,ifname=en0 -device rtl8139,netdev=vmnet \


debug: $(ISO)
	$(QEMU_SHARED) $(QEMU_DEBUG) $(QEMU_NET) $(QEMU_SOUND)


# -netdev bridge,id=vmnet,br=br0 -device rtl8139,netdev=vmnet \
# ./configure --enable-plugins --enable-e1000 --enable-ne2000 --enable-usb --with-sdl2
# ./configure --enable-plugins --enable-e1000 --enable-ne2000 --enable-usb --with-sdl2 --enable-x86-64
# cp * /home/neri/.local/share/fonts
# fc-cache -f -v
run-bochs: $(ISO)
	bochs -f bochs.rc

lldb:
	lldb -o "gdb-remote 1234" --file kernel.bin

$(ISO): $(KERNEL) hdd.img limine.conf
	mkdir -p dist/boot
	cp $(shell limine --print-datadir)/limine-bios-cd.bin dist/
	cp $(shell limine --print-datadir)/limine-uefi-cd.bin dist/
	cp $(shell limine --print-datadir)/limine-bios.sys dist/
	cp limine.conf dist/
	cp $(KERNEL) dist/boot/
	xorriso -as mkisofs -R -r -J -b limine-bios-cd.bin \
	-no-emul-boot -boot-load-size 4 -boot-info-table -hfsplus \
	-apm-block-size 2048 --efi-boot limine-uefi-cd.bin \
	dist/ -o kernel.iso

# $(ISO): $(KERNEL) hdd.img
#	mkdir -p dist/boot/grub
#	cp grub.cfg dist/boot/grub
#	cp $(KERNEL) dist/boot/
#	grub-mkrescue -o $(ISO) dist/

$(KERNEL): $(OBJECTS) linker.ld
	$(LD) $(LDFLAGS) -o $@ $(OBJECTS)

$(KERNEL): linker.ld

%.o: %.s
	$(AS) $(ASFLAGS) $< -o $@

%.o: %.c
%.o: %.c $(DEPDIR)/%.d | $(DEPDIR)
	$(CC) -c $(CFLAGS) $(CPPFLAGS) $(DEPFLAGS) $< -o $@

.PHONY: doom
doom:
	bazel build --platforms=//:my_kernel --extra_execution_platforms=//:my_host --compilation_mode=dbg //applications/doom:doom
	cp -f bazel-bin/applications/doom/doom .

# use mtools to build a fat32 disk image
hdd.img: README.md doom test_app printf_app
	dd if=/dev/zero of=hdd.img bs=512 count=35000
#	mformat -t 2 -h 2 -s 2520 -F -i hdd.img ::
	mformat -F -i hdd.img ::
	mcopy -i hdd.img README.md ::
#	mcopy -i hdd.img test_app ::
#	mcopy -i hdd.img printf_app ::
	mcopy -i hdd.img doom ::
	mcopy -i hdd.img DOOM2.WAD ::


$(DEPDIR): ; @mkdir -p $@

DEPFILES := $(C_SOURCES:%.c=$(DEPDIR)/%.d)
$(DEPFILES):
include $(wildcard $(DEPFILES))
