#include "ata.h"
#include "fat32.h"
#include "io.h"
#include "lib.h"
#include "print.h"

void ata_wait_drive_ready() {
  while (true) {
    ata_status_register r;
    r.raw = inb(ATA_PORT_COMMAND_PRIMARY_STATUS);
    // printf("pci: status=%b\n", r.raw);
    if (r.bits.drive_ready) {
      break;
    }
  }
}

void ata_wait_data_request() {
  while (true) {
    ata_status_register r;
    r.raw = inb(ATA_PORT_COMMAND_PRIMARY_STATUS);
    // printf("pci: status=%b\n", r.raw);
    if (r.bits.data_request) {
      break;
    }
  }
}

void ata_enable_lba() {
  ata_drive_register r;
  r.raw = inb(ATA_PORT_COMMAND_PRIMARY_DRIVE);
  r.bits.lba = 1;
  outb(ATA_PORT_COMMAND_PRIMARY_DRIVE, r.raw);
}

void ata_select_drive(u8 drive) {
  ata_drive_register r;
  r.raw = inb(ATA_PORT_COMMAND_PRIMARY_DRIVE);
  if (drive == 0) {
    r.bits.drive = 0;
  } else {
    r.bits.drive = 1;
  }
  outb(ATA_PORT_COMMAND_PRIMARY_DRIVE, r.raw);
}

// TODO: validate that count is <= 256
// If we want 256 we have to set it to 0.
void ata_select_sectors(u32 start_lba, u32 count) {
  if (count > 256) {
    printf("ata: select_sectors failure count=%d too big", count);
  }
  outb(ATA_PORT_COMMAND_PRIMARY_SECTOR, start_lba & 0xff);
  outb(ATA_PORT_COMMAND_PRIMARY_CYLINDER_LOW, (start_lba >> 8) & 0xff);
  outb(ATA_PORT_COMMAND_PRIMARY_CYLINDER_HIGH, (start_lba >> 16) & 0xff);
  ata_drive_register r;
  r.raw = inb(ATA_PORT_COMMAND_PRIMARY_DRIVE);
  r.bits.head_or_lba_high = (start_lba >> 24) & 0xff;
  outb(ATA_PORT_COMMAND_PRIMARY_DRIVE, r.raw);

  outb(ATA_PORT_COMMAND_PRIMARY_SECTOR_COUNT, count == 256 ? 0 : count);
}

// TODO: Sometimes we want to read more than 256 sectors because files are big.
// (fat table for example). I want to support arbitrary sizes bacause otherwise
// every caller need to reinvent the logic.
void ata_read_sectors(u8 drive, u32 lba, u32 num_sectors, u16* buffer) {
  // We need to read in chunks of 256 sectors.
  ata_select_drive(drive);

  // divide and round up
  // what's a bit way to do this?
  // what about just reading max until num-sectors is 0?
  u32 offset = 0;
  u32 current_lba = lba;
  u32 sectors_left = num_sectors;
  while (sectors_left > 0) {
    u32 chunk = sectors_left > 256 ? 256 : sectors_left;
    sectors_left -= chunk;

    ata_select_sectors(current_lba, chunk);
    ata_wait_drive_ready();
    outb(ATA_PORT_COMMAND_PRIMARY_COMMAND, ATA_COMMAND_READ_SECTOR_RETRY);

    // TODO: below we need to loop because it only reads one sector.
    // I don't like the way this works right now. It's block reading and sector
    // reading in one which is incorrect. It also reads the main status which
    // clears it. It should read the secondary status.
    //
    // for (u32 sector = 0; sector < num_sectors; sector++) {
    // TODO: this could also return an error then we will wait forever here.
    // See page 63
    // https://www.karry.cz/files/ata2.pdf

    // This reads a block of data 256*2 byte
    for (u32 i = 0; i < 256 * chunk; i++) {
      ata_wait_data_request();
      buffer[offset++] = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
      // printf("pci: buffer[i]=%x\n", buffer[i]);
      u8 e = inb(ATA_PORT_COMMAND_PRIMARY_ERROR);
      if (e != 0x0) {
	printf("pci: error=%b\n", e);
	__asm__("hlt");
      }
    }
    //  }

    //
    //Crash: I think maybe kernel heap reached stack? or ata read sector logic is broken.

    lba += chunk;
  }

  // then shift lba and set num_sectors.
}

void ata_read_sector(u8 drive, u32 lba, u16* buffer) {
  ata_read_sectors(drive, lba, 1, buffer);
}

void ata_initialize() {
  ata_enable_lba();
  ata_select_drive(0);
  ata_wait_drive_ready();

  // Identify
  // Wait for DRDY
  // ata_wait_drive_ready();
  // outb(ATA_PORT_COMMAND_PRIMARY_COMMAND, ATA_COMMAND_IDENTIFY);

  // ata_wait_data_request();

  // u16 info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // printf("pci: info=%b\n", info);
  // if (info & 0x40) {  // 0b0100.0000
  //   printf("pci: fixed drive\n");
  // }
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // printf("pci: cylinders=%d\n", info);

  // // read reserved
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // printf("pci: heads=%d\n", info);

  // // stuff
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // vendor
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // serial #
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // printf("pci: buffer_type=%b\n", info);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // printf("pci: buffer_size=%x\n", info);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // printf("pci: ecc_bytes=%b\n", info);

  // // Firmware revision (8 ascii)
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // Model number (40 ascii)
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // Capabilities
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // printf("pci: capabilities=%b\n", info);

  // // Reserved
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // # of current cylinders
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // # of current heads
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // # of current sectors per track
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // current capacity in sectors
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // //
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // // Total number of user addressable sectors (LBA-only)
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);
  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // info = inw(ATA_PORT_COMMAND_PRIMARY_DATA);

  // rest is reserved or vendor specific
}
