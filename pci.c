#include "pci.h"
#include "ata.h"
#include "io.h"
#include "lib.h"
#include "memory.h"
#include "print.h"
#include "rtl8139.h"

// PCI vendor
// - device
// 0x8086 Intel
// - 0x1237 440FX - 82441FX PMC [Natoma]
// - 0x7000 82371SB PIIX3 ISA [Natoma/Triton II]
// - 0x2415 Intel ICH
// 0x1234 Bochs
// - 0x1111 Bochs Graphic Adapter
// 0x10ec Realtek
// - 0x8139 RTL-8100/8101L/8139 PCI Fast Ethernet Adapter

// PCI class
// - subclass
// 0x2 Network controller
// - 0x0 Ethernet controller
// 0x3 Display controller
// - 0x0 VGA compatible
// 0x6 Bridge
// - 0x0 Host Bridge
// - 0x1 ISA Bridge
//

// PCI has a configuration space. This space can be read to learn about all PCI
// devices in the computer. A system can have up to 256 busses. Each bus can
// have up to 32 devices. Each device can have up to 8 functions. Each function
// has 256 bytes of space available for configuration. The first 64 bytes are
// standardized.
//
// The OS or BIOS need to configure each functions Base Address Register (BAR)
// to be able to talk to it.
//
// If a read of function 0 returns all bits enabled (0xFFFFFFFF) then the device
// does not exist.
//
// Writing all ones to a BAR will cause the device to respond with the size it
// requires for it's configuration. Each device can have up to 6 BARs that are
// between 16 bytes and 2gb, e.g. a framebuffer. The addresses are often 32 bit
// so need to be under 4gb.
//
// Maybe busses can only be found through bridges that are connected to other
// busses. So if bus 0 does not have a bridge there is just one bus. This is my
// assumption.

u8* pci_vendor_name(u32 vendor) {
  switch (vendor) {
    case 0x8086:
      return "Intel";
  }
  return "unknown";
}

u8* pci_device_name(u32 vendor, u32 device) {
  switch (vendor) {
    case 0x8086:
      switch (device) {
	case 0x1237:
	  return "440FX - 82441FX PMC [Natoma]";
	case 0x7000:
	  return "PIIX3 ISA";
	case 0x7010:
	  return "PIIX3 IDE";
	case 0x7113:
	  return "PIIX4 ACPI";
	case 0x2415:
	  return "ICH";
	case 0x2922:
	  return "82801IR/IO/IH (ICH9R/DO/DH) 6 port SATA Controller [AHCI "
		 "mode]";
      }
    case 0x10ec:
      switch (device) {
	case 0x8139:
	  return "RTL-8100/8101L/8139 PCI Fast Ethernet Adapter";
      }
    case 0x1234:
      switch (device) {
	case 0x1111:
	  return "Bochs Graphic Adapter";
      }
  }
  return "unknown";
}

u8* pci_base_class(u32 class) {
  switch (class) {
    case 0x1:
      return "Mass storage device";
  }
  return "unknown";
}

u8* pci_sub_class(u32 class) {
  switch (class) {
    case 0x1:
      return "IDE controller";
  }
  return "unknown";
}

void sine(u16* b) {
  u32 sample_rate = 48000;
  u32 freq = 400;
  u32 duration = 1;  // in sec
  u32 num_samples = duration * sample_rate;
  u32 pi = 3.14;
  u32 amp = 0x2000;
  // pcm samples are 16bit

  // u16* samples = memory_remove();
  for (u32 i = 0; i < num_samples; i++) {
    int period = sample_rate / freq;
    b[i] = (i % period) < (period / 2) ? amp : -amp;
  }
}

u32 ac97_bar1 = 0;
u64 ac97_buffer_start;
ac97_buffer_descriptor* ac97_descriptors;
ac97_status* ac97_shared_status;

void pci_enumerate() {
  pci_config_address a = {0};
  a.bits.enabled = 1;
  a.bits.bus = 0;
  a.bits.device = 0;
  a.bits.function = 0;
  a.bits.offset = 0;

  // Root bus is apparently always 0 so we could scan from there.
  for (int bus = 0; bus < 256; bus++) {
    if (bus > 1) {
      break;
    }
    // printf("pci: scanning bus %d\n", bus);
    a.bits.bus = bus;
    for (int device = 0; device < 32; device++) {
      a.bits.device = device;
      for (int function = 0; function < 8; function++) {
	a.bits.function = function;

	a.bits.offset = 0;
	outl(PCI_CONFIG_ADDRESS, a.raw);
	pci_config_register_0 h0;
	h0.raw = inl(PCI_CONFIG_DATA);

	if (h0.fields.vendor_id == 0xffff) {
	  continue;
	}
	printf("pci: bus=%d device=%d function=%d\n", bus, device, function);
	printf("pci: vendor=%x device=%x\n", h0.fields.vendor_id,
	       h0.fields.device_id);
	printf("pci: name=%s\n",
	       pci_device_name(h0.fields.vendor_id, h0.fields.device_id));

	a.bits.offset = 0x8;
	outl(PCI_CONFIG_ADDRESS, a.raw);
	pci_config_register_2 h2;
	h2.raw = inl(PCI_CONFIG_DATA);
	printf("pci: class=%x subclass=%x progif=%b\n", h2.fields.class,
	       h2.fields.subclass, h2.fields.prog_if);

	a.bits.offset = 0xc;
	outl(PCI_CONFIG_ADDRESS, a.raw);
	pci_config_register_3 h3;
	h3.raw = inl(PCI_CONFIG_DATA);
	printf("pci: header_type=%x\n", h3.fields.header_type);

	if (h0.fields.vendor_id == PCI_VENDOR_REALTEK &&
	    h0.fields.device_id == 0x8139) {
	  // TODO: should be registered somewhere. pci should not know this
	  // specific thing.
	  rtl8139_configure(a);
	} else if (h0.fields.vendor_id == PCI_VENDOR_INTEL &&
		   h0.fields.device_id == 0x7010) {
	  printf("pci: found ide controller\n");
	  // IDE
	  // read command and status
	  a.bits.offset = 0x4;
	  outl(PCI_CONFIG_ADDRESS, a.raw);
	  pci_config_register_1 h1;
	  h1.raw = inl(PCI_CONFIG_DATA);
	  printf("pci: command=%b status=%b\n", h1.fields.command,
		 h1.fields.status);

	  h1.fields.command_bits.bus_master = 1;
	  printf("pci: writing command=%b\n", h1.fields.command);
	  outl(PCI_CONFIG_ADDRESS, a.raw);
	  outl(PCI_CONFIG_DATA, a.raw);

	  a.bits.offset = 0x40;
	  outl(PCI_CONFIG_ADDRESS, a.raw);
	  u16 ide_timing_register = inw(PCI_CONFIG_DATA);
	  printf("pci: timing_register=%b\n", ide_timing_register);
	  // IDE Decode Enable (IDE) was 1

	  if (h3.fields.header_type == 0x0) {
	    // BAR header

	    // Loop over all bars, write 0xffffffff and read response.
	    // 0x0 response means bar not supported.
	    for (u8 bar = 0; bar < 5; bar++) {
	      a.bits.offset = (4 + bar) * 4;
	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      pci_config_register_4 h4;
	      h4.raw = inl(PCI_CONFIG_DATA);

	      if (h4.io_space.is_io_space) {
		// According to 'info pci' 0xc100 is the right address.
		printf("pci: offset=%x bar=%d uses ports address=%x\n",
		       a.bits.offset, bar, h4.io_space.address << 2);

		// Note: everything in the configuration space is little endian
		u16 io_base = h4.io_space.address << 2;

		// This one actually uses ports
		// Offset     Register
		// 00h        Bus Master IDE Command (primary)
		// 01h        Reserved
		// 02h        Bus Master IDE Status (primary)
		// 03h        Reserved
		// 04-07h    Bus Master IDE Descriptor Table Pointer
		// (primary) 08h        Bus Master IDE Command (secondary)
		// 09h        Reserved
		// 0Ah        Bus Master IDE Status (secondary)
		// 0Bh        Reserved
		// 0C-0Fh    Bus Master IDE Descriptor Table Pointer
		// (secondary)

		// We need to enable bus mastering (bit 2) and io space
		// enable (bit 0) in the command byte

		// 2.7. PCI BUS Master IDE Registers
		// Page 99 describes the operation of the BUS Master
		// ref:
		// https://web.archive.org/web/20170115041945/http://download.intel.com/design/intarch/datashts/29055002.pdf

		// u8 a = inb(ATA_PORT_COMMAND_PRIMARY);
		// printf("pci: ata_command=%b\n", a);

		// u8 b = inb(ATA_PORT_CONTROL_PRIMARY);
		// // TODO: b is u6 but printf reads u64 from stack. Seems
		// // problematic.
		// printf("pci: ata_control=%b\n", b);

		ata_initialize();

	      } else {
		printf("pci: bar=%d uses mmio address=%x\n", bar,
		       h4.memory_space.address);
		// // write FFFFFFFFF.... read back for size
		// outl(PCI_CONFIG_ADDRESS, a.raw);
		// outl(PCI_CONFIG_DATA, 0xffffffff);

		// outl(PCI_CONFIG_ADDRESS, a.raw);
		// pci_config_register_4 answer;
		// answer.raw = inl(PCI_CONFIG_DATA);
		// if (answer.raw == 0x0) {
		//   // This BAR is not supported
		//   continue;
		// }
		// printf("pci: bar=%d size=%d\n", bar, answer.raw);
		// // Now we need to allocate physical memory of the size
		// specified
		// // and write the address to the BAR.
		// // Needs to be in 32 bit range.
		// memory* bar_memory = memory_remove();
		// printf("pci: memory=%x\n", bar_memory->address);

		// outl(PCI_CONFIG_ADDRESS, a.raw);
		// outl(PCI_CONFIG_DATA, (u32)bar_memory->address);

		// outl(PCI_CONFIG_ADDRESS, a.raw);
		// answer.raw = inl(PCI_CONFIG_DATA);
		// printf("pci: bar=%d address=%x\n", bar, answer.raw);
	      }
	    }
	  }
	} else if (h0.fields.vendor_id == PCI_VENDOR_INTEL &&
		   h0.fields.device_id == 0x2415) {
	  // sound

	  if (h3.fields.header_type == 0x0) {
	    a.bits.offset = 4 * 4;
	    outl(PCI_CONFIG_ADDRESS, a.raw);
	    pci_config_register_4 h4;
	    h4.raw = inl(PCI_CONFIG_DATA);

	    if (h4.io_space.is_io_space) {
	      /*
	       * PCI Configuration Map (Audio-D31:F5)
	       *
	       * Offset: 00h-01h
	       * Mnemonic: VID
	       * Register: Vendor Identification
	       * Default: 8086h
	       * Access: RO
	       *
	       * Offset: 02h-03h
	       * Mnemonic: DID
	       * Register: Device Identification
	       * Default: 2415h (ICH: 82801AA), 2425h (ICH0: 82801AB)
	       * Access: RO
	       *
	       * Offset: 04h-05h
	       * Mnemonic: PCICMD
	       * Register: PCI Command
	       * Default: 0000
	       * Access: R/W
	       *
	       * Offset: 06h-07h
	       * Mnemonic: PCISTA
	       * Register: PCI Device Status
	       * Default: 0280h
	       * Access: R/WC
	       *
	       * Offset: 08h
	       * Mnemonic: RID
	       * Register: Revision Identification
	       * Default: Note 1
	       * Access: RO
	       *
	       * Offset: 09h
	       * Mnemonic: PI
	       * Register: Programming Interface
	       * Default: 00
	       * Access: RO
	       *
	       * Offset: 0Ah
	       * Mnemonic: SCC
	       * Register: Sub Class Code
	       * Default: 01h
	       * Access: RO
	       *
	       * Offset: 0Bh
	       * Mnemonic: BCC
	       * Register: Base Class Code
	       * Default: 04h
	       * Access: RO
	       *
	       * Offset: 0Eh
	       * Mnemonic: HEDTPY
	       * Register: Header Type
	       * Default: 00
	       * Access: RO
	       *
	       * Offset: 10h-13h
	       * Mnemonic: NAMBAR
	       * Register: Native Audio Mixer Base Address
	       * Default: 00000001h
	       * Access: R/W
	       *
	       * Offset: 14h-17h
	       * Mnemonic: NABMBAR
	       * Register: Native Audio Bus Mastering Base Address
	       * Default: 00000001h
	       * Access: R/W
	       *
	       * Offset: 18h-1Bh
	       * Mnemonic: ?
	       * Register: Reserved
	       * Default: 00000001h
	       * Access: ?
	       *
	       * Offset: 1Ch-2Bh
	       * Mnemonic: ?
	       * Register: Reserved
	       * Default: ?
	       * Access: ?
	       *
	       * Offset: 2Ch-2Dh
	       * Mnemonic: SVID
	       * Register: Subsystem Vendor ID
	       * Default: 0000h
	       * Access: Write-Once
	       *
	       * Offset: 2Eh-2Fh
	       * Mnemonic: SID
	       * Register: Subsystem ID
	       * Default: 0000h
	       * Access: Write-Once
	       *
	       * Offset: 30h?3Bh
	       * Mnemonic: ?
	       * Register: Reserved
	       * Default: ?
	       * Access: ?
	       *
	       * Offset: 3Ch
	       * Mnemonic: INTR_LN
	       * Register: Interrupt Line
	       * Default: 00h
	       * Access: R/W
	       *
	       * Offset: 3Dh
	       * Mnemonic: INTR_PN
	       * Register: Interrupt Pin
	       * Default: 02h
	       * Access: RO
	       *
	       * Offset: 3Eh-FFh
	       * Mnemonic: -
	       * Register: Reserved
	       * Default: -
	       * Access: -
	       */

	      printf("pci: bar0 uses ports address=%x\n", h4.io_space.address);

	      // I guess first I have to enable IO space and bus mastering
	      // again.

	      // Read command register, enable bus master and io and write back.
	      a.bits.offset = 0x4 * 1;
	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      pci_config_register_1 h1;
	      h1.raw = inl(PCI_CONFIG_DATA);
	      printf("pci capabilities: %x\n",
		     h1.fields.status_bits.capabilities_list);
	      printf("pci status=%b\n", h1.fields.status);

	      h1.fields.command_bits.bus_master = 1;
	      h1.fields.command_bits.io_space = 1;
	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      outl(PCI_CONFIG_DATA, h1.raw);

	      // check if the device supports msi.
	      // find msi register.
	      // write lapic address and interrupt vector to it

	      // try if interrupt hits after playing sine wave

	      pci_config_register_f hf;
	      a.bits.offset = 0x4 * 0xf;
	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      hf.raw = inl(PCI_CONFIG_DATA);
	      // was 11
	      printf("pci: interrupt line=%d\n", hf.fields.interrupt_line);

	      // Now what's next?
	      // 1. Check the volume
	      // 2. Transfer data
	      // Does this work without interrupts? How would I move the idx?

	      // But before all that we need to get the 2 BARs
	      //
	      // Native Audio Mixer Base Address
	      // offset 0x10
	      //
	      // "Native Audio Mixer and Modem codec I/O registers are located
	      // from 00h to 7Fh and reside in the codec."
	      //
	      // ref: 12.1.10 ICH0
	      // https://web.archive.org/web/20070219060141/http://download.intel.com/design/chipsets/datashts/29065503.pdf

	      a.bits.offset = 0x10;
	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      pci_config_register_4_ac97 h4;
	      h4.raw = inl(PCI_CONFIG_DATA);

	      // 0: reset = write any value to perform reset
	      // 2: master volume = set to 0xf0f

	      u32 bar0 =
		  h4.raw & 0xFFFFFFFC;  // h4.io_space.address << 8; // NAMBAR:
					// Native Audio Mixer Base Address
	      printf("ac97: mixer base=%x\n", bar0);

	      outw(bar0 + 0, (u16)255);

	      u16 master_volume = inw(bar0 + 2);

	      printf("master volume=%b\n", master_volume);

	      outw(bar0 + 2, (u16)0x0);

	      master_volume = inw(bar0 + 2);

	      printf("master volume=%b\n", master_volume);

	      u16 pcm_volume = inw(bar0 + 0x18);
	      printf("pcm volume=%b\n", pcm_volume);
	      outw(bar0 + 0x18, pcm_volume & ~(1 << 15));
	      pcm_volume = inw(bar0 + 0x18);
	      printf("pcm volume=%b\n", pcm_volume);

	      u16 ext_audio_ctrl = inw(bar0 + 0x2a);
	      printf("ext audio ctrl=%b", ext_audio_ctrl);
	      if (ext_audio_ctrl & 0x1) {
		printf("variable rate audio enabled\n");
	      }

	      u16 vra = inw(bar0 + 0x2c);
	      printf("vra: hex=%x dec=%d\n", vra, vra);

	      outw(bar0 + 0x2c, 44100);
	      vra = inw(bar0 + 0x2c);
	      printf("vra: hex=%x dec=%d\n", vra, vra);

	      // Native Audio Bus Mastering Base Address
	      // offset 14
	      //
	      // "The Bus Master registers are located from offset + 00h to
	      // offset + 51h and reside in the AC97 controller"
	      a.bits.offset = 0x14;
	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      pci_config_register_4_ac97 h5;
	      h5.raw = inl(PCI_CONFIG_DATA);
	      u32 bar1 =
		  h5.raw &
		  0xFFFFFFFC;  // NABMBAR: Native Audio Bus Mastering Address
	      ac97_bar1 = bar1;
	      printf("Bus Mastering Adress: %x\n", bar1);

	      // The first few registers are interesting. They control the
	      // buffers to send audio data.
	      // There's a status and command register further down. Maybe those
	      // start output?

	      // Let's just play the sound here.

	      // A descriptor consists of an address, a count and a flag that
	      // signals the last descriptor.
	      // It needs to be 64kbyte aligned. Max size for count is 64kbyte.
	      // To send all field must be 0. Smallest size is 1.

	      // Fill with sine wave pcm
	      memory* sm = memory_remove();
	      ac97_buffer_start = sm->address;
	      // This is physical and needs to be mapped to a user space
	      // address.

	      // sine((u16*)physical2virtual((void*)sm->address));

	      // we need to do two things.
	      // allocate a descriptor and allocate the actual sin data.
	      memory* m = memory_remove();
	      // 2mb is enough.
	      // but to make my life easier I can do even 4 mb

	      // We put the shared data at the start
	      ac97_shared_status = physical2virtual((void*)m->address);
	      void* descriptors_physical =
		  (void*)((m->address + sizeof(*ac97_shared_status) + 15) &
			  ~15);
	      ac97_descriptors = (ac97_buffer_descriptor*)physical2virtual(
		  descriptors_physical);

	      // Prepare all descriptors. Fixed for 48000.
	      for (u32 i = 0; i < 32; i++) {
		// *2 because it's 16bit and *2 because it's stereo
		ac97_descriptors->address = sm->address + i * 4096 * 2 * 2;
		// almost 10ms, but this is page aligned. Not sure if necessary.
		ac97_descriptors->count = 8192;
		ac97_descriptors->eot =
		    (u16)(1 << 15 | 1 << 14);  // TODO: make this a bitfield
		ac97_descriptors++;
	      }

	      outl(bar1 + 0x10, (u32)descriptors_physical);

	      u32 a = inl(bar1 + 0x10);
	      printf("buffer descriptor base address: %x\n", a);

	      u16 s = inw(bar1 + 0x16);
	      printf("status: %b\n", s);

	      // set last valid index
	      outb(bar1 + 0x15, 1);

	      // Now start the bus master
	      // Flip bit 0 to 1 in the control register.
	      outb(bar1 + 0x1b, 1 | (1 << 4) | (1 << 2));
	      u8 cmd = inb(bar1 + 0x1b);
	      printf("command: %b\n", cmd);

	      s = inw(bar1 + 0x16);
	      printf("status: %b\n", s);

	      u16 pos = inw(bar1 + 0x16);
	      printf("position: %d\n", pos);

	      // TODO: doom sound. How do I do it? The soundcard sends
	      // interrupts when it finished reading a buffer. I need to keep
	      // track of the read and write positions. For now I don't have a
	      // real user land sound mixer / system. So for now I check every
	      // frame if I have to mix more sound and mix it. For that I need
	      // to expose this info to userland somehow. I can map a sound
	      // struct to a known address so I don't have to do syscalls for
	      // reading this.
	      //
	      // 1. enable the interrupt here.
	      // control register at 0x1b
	      // bit 2: last valid interrupt
	      // bit 4: interrupt on completion enable
	      // 1.1 we probably have to map the interrupt somehow
	      // 1.1.1 we enable message signaled interrupts
	      // 1.1.2 look for capability on pci device. write lapic address
	      // and enable
	      // DONE
	      // 2. write a handler that fills the struct
	      // 3. map the struct somewhere useful
	      // 4. map the audio buffer to userland too.
	    }
	  }
	} else if (h0.fields.vendor_id == PCI_VENDOR_INTEL &&
		   h0.fields.device_id == 0x2922) {
	  // TODO: bochs does not support this so I put it on hold

	  // ahci sata controller
	  // ref:
	  // https://www.intel.com/content/dam/doc/datasheet/io-controller-hub-9-datasheet.pdf
	  // 14.1.30 SATA mode select
	  // 14.2 IDE bus master
	  // 14.4.1.2 GHC—Global ICH9 Control Registe

	  if (h3.fields.header_type == 0x0) {
	    // Before reading the BAR, disable port and mmio in the command
	    // byte.
	    a.bits.offset = 4 * 4;
	    outl(PCI_CONFIG_ADDRESS, a.raw);
	    pci_config_register_4 h4;
	    h4.raw = inl(PCI_CONFIG_DATA);

	    if (h4.io_space.is_io_space) {
	      printf("pci: bar0 uses ports address=%x\n", h4.io_space.address);
	    } else {
	      printf("pci: bar0 uses mmio address=%x\n",
		     h4.memory_space.address);
	      // write FFFFFFFFF.... read back for size
	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      outl(PCI_CONFIG_DATA, 0xffffffff);

	      outl(PCI_CONFIG_ADDRESS, a.raw);
	      pci_config_register_4 answer;
	      answer.raw = inl(PCI_CONFIG_DATA);
	      printf("pci: bar0 size=%d", answer.raw);
	    }
	  }
	} else if (h0.fields.vendor_id == PCI_VENDOR_INTEL &&
		   h0.fields.device_id == 0x7000) {
	  // PIIX3

	  // We can remap IRQs here, but it's unclear how a device is assigned
	  // 0-3. For example the code in qemu said something like function % 4
	  // but function was 4 so should be 0 but was 3. Instead I set the
	  // addr= parameter on the qemu commandline.
	  // ref: 4.1.10. PIRQRC[A:D]—PIRQX ROUTE CONTROL REGISTERS (FUNCTION 0)
	  // https://theretroweb.com/chip/documentation/29056201-64f6fb6fe8db4631654578.pdf
	  // https://github.com/qemu/qemu/blob/cd5a79dc98e3087e7658e643bdbbb0baec77ac8a/include/hw/pci/pci.h#L321

	  // Read offsets 60-63 for IRQ mapping
	  // a.bits.offset = 0x60;
	  // outl(PCI_CONFIG_ADDRESS, a.raw);
	  // u8 irq = inb(PCI_CONFIG_DATA);
	  // printf("PIIX3: irq=%b\n", irq);

	  // a.bits.offset = 0x61;
	  // outl(PCI_CONFIG_ADDRESS, a.raw);
	  // irq = inb(PCI_CONFIG_DATA);
	  // printf("PIIX3: irq=%b\n", irq);

	  // a.bits.offset = 0x62;
	  // outl(PCI_CONFIG_ADDRESS, a.raw);
	  // irq = inb(PCI_CONFIG_DATA);
	  // printf("PIIX3: irq=%b\n", irq);

	  // a.bits.offset = 0x63;
	  // outl(PCI_CONFIG_ADDRESS, a.raw);
	  // irq = inb(PCI_CONFIG_DATA);
	  // printf("PIIX3: irq=%b\n", irq);
	  // outb(PCI_CONFIG_DATA, 0b1010);
	  //__asm__("hlt");
	}
      }
    }
  }
}
