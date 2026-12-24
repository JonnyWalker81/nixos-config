# Contabo VPS: KVM guest, BIOS boot, one virtio-scsi disk. disko both partitions
# the disk at install time and generates `fileSystems` from this layout.
{ modulesPath, ... }:

{
  imports = [ (modulesPath + "/profiles/qemu-guest.nix") ];

  boot.initrd.availableKernelModules = [ "virtio_pci" "virtio_scsi" "sd_mod" "sr_mod" "ata_piix" ];

  # GRUB, not the systemd-boot the VMs use: this machine has no UEFI. disko
  # points it at the disk because of the EF02 partition below.
  boot.loader.grub.enable = true;
  boot.loader.grub.configurationLimit = 20;

  disko.devices.disk.main = {
    type = "disk";
    device = "/dev/disk/by-id/scsi-0QEMU_QEMU_HARDDISK_drive-scsi0";
    content = {
      type = "gpt";
      partitions = {
        # Where GRUB puts its core image on a GPT disk.
        bios = {
          size = "1M";
          type = "EF02";
        };
        root = {
          size = "100%";
          content = {
            type = "filesystem";
            format = "ext4";
            mountpoint = "/";
          };
        };
      };
    };
  };
}
