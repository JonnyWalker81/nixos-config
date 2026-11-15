# Credit: https://github.com/wegank/nixos-config/tree/main/hardware/parallels-unfree
{ stdenv, lib, makeWrapper, p7zip, gawk, util-linux, libx11, libxcomposite
, libxext, libxi, libxinerama, libxrandr, glib, dbus-glib, zlib, kernel
, libsOnly ? false, fetchurl, undmg, perl, autoPatchelfHook, gnome2, fuse, }:

stdenv.mkDerivation rec {
  version = "26.4.0-57513"; # Driverless version with virtio-vsock (matches host build)
  pname = "prl-tools";

  # We download the full distribution to extract prl-tools-lin.iso from
  # => ${dmg}/Parallels\ Desktop.app/Contents/Resources/Tools/prl-tools-lin.iso
  src = fetchurl {
    url = "https://download.parallels.com/desktop/v${
        lib.versions.major version
      }/${version}/ParallelsDesktop-${version}.dmg";
    sha256 =
      "sha256-Qkul+hZh0J7g8+D+T7RLmfrtK2i90+wlsrfm5tNaYug="; # 26.4.0-57513
  };

  patches = [ ./prlfsmountd-nixos.patch ];

  hardeningDisable = [ "pic" "format" ];

  nativeBuildInputs = [ p7zip undmg perl autoPatchelfHook ]
    ++ lib.optionals (!libsOnly) [ makeWrapper ]
    ++ kernel.moduleBuildDependencies;

  buildInputs = [ libxrandr libxext libx11 libxcomposite libxinerama ]
    ++ lib.optionals (!libsOnly) [
      libxi
      glib
      dbus-glib
      zlib
      gnome2.GConf
      fuse
    ];

  runtimeDependencies = [ glib libxrandr gnome2.GConf ];

  inherit libsOnly;

  unpackPhase = ''
    undmg "${src}"
    export sourceRoot=prl-tools-build
    7z x "Parallels Desktop.app/Contents/Resources/Tools/prl-tools-lin${
      lib.optionalString stdenv.isAarch64 "-arm"
    }.iso" -o$sourceRoot
    # Version 26+ uses driverless virtio-vsock, no kernel modules to extract
    if test -z "$libsOnly" && test -d "$sourceRoot/kmods"; then
      ( cd $sourceRoot/kmods; tar -xaf prl_mod.tar.gz )
    fi
  '';

  kernelVersion = lib.optionalString (!libsOnly) kernel.modDirVersion;
  kernelDir =
    lib.optionalString (!libsOnly) "${kernel.dev}/lib/modules/${kernelVersion}";
  scriptPath = lib.concatStringsSep ":"
    (lib.optionals (!libsOnly) [ "${util-linux}/bin" "${gawk}/bin" ]);

  # No preBuild patch needed for 26.4.0-57513: the guest tools rewrote
  # prlfsmountd.sh (per-share `mount -t fuse.prl_fsd` driven by --sf args),
  # so the old 26.1.x single-mount-all substitution no longer applies. Shared
  # folders are mounted by the prl-fsd-mount systemd service; the read-only
  # /etc/fstab fix is still handled by prlfsmountd-nixos.patch.

  buildPhase = ''
    # Version 26+ uses driverless virtio-vsock, no kernel modules to build
    if test -z "$libsOnly" && test -d "kmods"; then
      ( # kernel modules (only for older versions)
        cd kmods
        make -f Makefile.kmods \
          KSRC=$kernelDir/source \
          HEADERS_CHECK_DIR=$kernelDir/source \
          KERNEL_DIR=$kernelDir/build \
          SRC=$kernelDir/build \
          KVER=$kernelVersion
      )
    fi
  '';

  installPhase = ''
    # Version 26+ uses driverless virtio-vsock, no kernel modules to install
    if test -z "$libsOnly" && test -d "kmods"; then
      ( # kernel modules (only for older versions)
        cd kmods
        mkdir -p $out/lib/modules/${kernelVersion}/extra
        cp prl_fs/SharedFolders/Guest/Linux/prl_fs/prl_fs.ko $out/lib/modules/${kernelVersion}/extra
        cp prl_fs_freeze/Snapshot/Guest/Linux/prl_freeze/prl_fs_freeze.ko $out/lib/modules/${kernelVersion}/extra
        cp prl_tg/Toolgate/Guest/Linux/prl_tg/prl_tg.ko $out/lib/modules/${kernelVersion}/extra
        ${
          lib.optionalString stdenv.isAarch64
          "cp prl_notifier/Installation/lnx/prl_notifier/prl_notifier.ko $out/lib/modules/${kernelVersion}/extra"
        }
      )
    fi
    ( # tools
      cd tools/tools${
        if stdenv.isAarch64 then
          "-arm64"
        else if stdenv.isx86_64 then
          "64"
        else
          "32"
      }
      mkdir -p $out/lib
      if test -z "$libsOnly"; then
        # install binaries
        for i in bin/* sbin/prl_nettool sbin/prl_snapshot; do
          install -Dm755 $i $out/$i
        done
        mkdir -p $out/bin
        install -Dm755 ../../tools/prlfsmountd.sh $out/sbin/prlfsmountd
        wrapProgram $out/sbin/prlfsmountd \
          --prefix PATH ':' "$scriptPath:$out/bin"

        # Wrap GUI tools to add glib to LD_LIBRARY_PATH for dlopen support
        for tool in prlcp prlcc prldnd prlshprof; do
          if test -f "$out/bin/$tool"; then
            wrapProgram "$out/bin/$tool" \
              --prefix LD_LIBRARY_PATH ':' "${
                lib.makeLibraryPath [ glib gnome2.GConf libxrandr ]
              }"
          fi
        done
        for i in lib/libPrl*.0.0; do
          cp $i $out/lib
          ln -s $out/$i $out/''${i%.0.0}
        done
        # Man page only exists in older versions
        if test -f "../mount.prl_fs.8"; then
          mkdir -p $out/share/man/man8
          install -Dm644 ../mount.prl_fs.8 $out/share/man/man8
        fi
        mkdir -p $out/etc/pm/sleep.d
        install -Dm644 ../99prltoolsd-hibernate $out/etc/pm/sleep.d
      fi
    )
  '';

  meta = with lib; {
    description = "Parallels Tools for Linux guests";
    homepage = "https://parallels.com";
    platforms = [ "aarch64-linux" "i686-linux" "x86_64-linux" ];
    license = licenses.unfree;
  };
}
