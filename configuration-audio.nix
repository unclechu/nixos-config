# Author: Viacheslav Lotsmanov
# License: MIT https://raw.githubusercontent.com/unclechu/nixos-config/master/LICENSE
#
# Some optimization tweaks are taken from this page:
# https://nixos.wiki/wiki/JACK
#
# Confirm that you booted the correct NixOS profile (look for checksums):
#
#   readlink -f /run/booted-system
#   readlink -f /run/current-system
#   readlink -f /nix/var/nix/profiles/system-profiles/audio
#
# Check audio-specific kernel parameters:
#
#   tr ' ' '\n' </proc/cmdline | grep -E '^(preempt=|nosmt|threadirqs|mitigations=)'
#   # Expected:
#   #   preempt=full
#   #   nosmt
#   #   threadirqs
#
# Kernel configuration:
#
#   uname -a
#   zgrep -E '^CONFIG_(PREEMPT|EXPERT|RT_GROUP_SCHED|HZ)' /proc/config.gz
#
#   cat /proc/cmdline
#   cat /etc/modules-load.d/nixos.conf
#   lsmod | grep -E '^(kvm|fuse|snd)' # Expect: kvm_intel fuse snd_seq snd_rawmidi
#
#   sysctl vm.swappiness fs.inotify.max_user_watches
#
#   cpu-mode-switch # My script
#
#   # Additionally:
#   grep . /sys/devices/system/cpu/cpufreq/policy*/scaling_driver
#   grep . /sys/devices/system/cpu/cpufreq/policy*/scaling_governor
#   # Check energy performance preferences, if supported:
#   grep . /sys/devices/system/cpu/cpufreq/policy*/energy_performance_preference
#
#   # And check whether another power management service might interfere:
#   systemctl is-active power-profiles-daemon.service tlp.service auto-cpufreq.service
#
# Check for kernel warnings:
#
#   sudo journalctl -k -b -p warning --no-pager
#   sudo journalctl -k -b --no-pager | grep -Ei 'preempt|realtime|rt throttling|xrun|underrun|overrun|snd|xhci|watchdog'
#
# Limits:
#
#   id
#   ulimit -r # Expect: 99
#   ulimit -l # Expect: unlimited
#   ulimit -n # Expect: 99999
#
#   chrt -f 80 chrt -p 0
#   # Expected from `chrt`:
#   #   pid <PID>'s current scheduling policy: SCHED_FIFO
#   #   pid <PID>'s current scheduling priority: 80
#
#   cat -- "/proc/$$/limits"
#
# Check for failed services:
#
#   systemctl --failed
#   systemctl --user --failed
#
# Make sure unwanted services are disabled:
#
#   for service in libvirtd docker avahi-daemon tor cron virtualbox; do
#     printf '%-25s ' "$service"
#     printf '%-15s ' "$(systemctl is-active -- "$service.service")"
#     systemctl is-enabled -- "$service.service"
#   done
#
# Memory and swap:
#
#   free -h
#   swapon --show
#
#   grep -E '^(MemAvailable|SwapTotal|SwapFree|Mlocked|Unevictable):' /proc/meminfo
#
#   vmstat 1 # Monitor swap activity
#
# Verify udev permissions:
#
#   ls -l /dev/{rtc0,hpet,cpu_dma_latency}
#   ls -l /dev/snd/
#
# rtcqs system check:
#
#   rtcqs
#
# Verify rtirq:
#
#   systemctl status rtirq.service --no-pager
#   journalctl -b -u rtirq.service --no-pager
#
#   # Check for priority order: `RTIRQ_NAME_LIST="usb snd i8042"`
#   cat /etc/rtirq.conf
#
#   rtirq status
#
#   ps -eLo pid,tid,cls,rtprio,comm --sort=-rtprio | grep 'irq/'
#
# Identify your USB audio interface and its interrupt controller:
#
#   lsusb
#   lsusb -t
#   lspci -nnk | grep -iA3 -E 'audio|usb controller'
#   grep -Ei 'xhci|ehci|ohci|uhci|snd|audio|i8042' /proc/interrupts
#
# Verify ALSA and MIDI:
#
#   cat /proc/asound/cards
#   cat /proc/asound/devices
#   cat /proc/asound/card*/stream*
#
#   aplay -l
#   arecord -l
#
#   aconnect -l
#
#   amidi -l
#
# Inspect realtime threads:
#
#   ps -eLo pid,tid,cls,rtprio,pri,ni,comm --sort=-rtprio | awk 'NR == 1 || $3 == "FF" || $3 == "RR"'
#
# Check whether Ardour has actually locked memory:
#
#   for pid in $(pgrep -i ardour); do
#     printf 'PID: %s\n' "$pid"
#     grep -E 'Name|VmLck|VmRSS|VmSwap' "/proc/$pid/status"
#   done
#
# Check Ardour’s actual scheduling priorities:
#
#   for pid in $(pgrep -i ardour); do
#     ps -L -p "$pid" -o pid,tid,cls,rtprio,pri,ni,comm --sort=-rtprio
#   done
#
{ pkgs, lib, ... }:

let
  inherit (import ./constants.nix) systemProfile;
  sources = import nix/sources.nix;

  # Disable some known services that can be running in background
  turnOffs = {
    virtualisation.libvirtd.enable = lib.mkForce false;
    virtualisation.docker.enable = lib.mkForce false;
    virtualisation.virtualbox.host.enable = lib.mkForce false;

    services.gvfs.enable = lib.mkForce false;
    services.avahi.enable = lib.mkForce false;
    services.tor.enable = lib.mkForce false;
    services.tor.client.enable = lib.mkForce false;
    services.i2pd.enable = lib.mkForce false;
    services.i2p.enable = lib.mkForce false;

    # hardware.bluetooth.enable = lib.mkForce false;
    # services.blueman.enable = lib.mkForce false;
  };
in

{
  imports = [
    ./configuration.nix
    turnOffs
    sources.musnix.outPath
  ];

  nixpkgs.overlays = lib.mkAfter [
    # A hack to make system profile name available in all of the modules.
    # It’s available as “pkgs.systemProfile” but only inside this NixOS configuration
    # (not available in <nixpkgs> channel).
    (self: super: { systemProfile = systemProfile.audio; })
  ];

  # Enable RT kernel.
  musnix = {
    enable = true;

    kernel = {
      realtime = true;
      packages = pkgs.linuxPackages_latest;
    };

    rtirq = {
      enable = true;
      # Give priority to USB audio interfaces (default is `"snd usb i8042"`).
      nameList = "usb snd i8042";
    };

    rtcqs.enable = true;

    # Uncomment for FireWire audio interface support.
    # ffado.enable = true;
  };

  boot = {
    # Minimize swap usage during audio production.
    kernel.sysctl."vm.swappiness" = lib.mkForce 0;
    kernelParams = [
      # Preemption mode.
      #
      # Lazy preemption delays certain scheduling requests for ordinary tasks,
      # but this delay explicitly does not apply to realtime tasks.
      #
      # Enable `full` at runtime:
      #   echo full | sudo tee /sys/kernel/debug/sched/preempt
      #
      # Switch back to `lazy` at runtime:
      #   echo lazy | sudo tee /sys/kernel/debug/sched/preempt
      #
      # Check current status:
      #   sudo cat /sys/kernel/debug/sched/preempt
      #   sudo journalctl -k -b | grep -i 'dynamic preempt'
      #
      # Force `full` preemption instead of `lazy` preemption:
      "preempt=full"

      # Simultaneous Multithreading.
      #
      # SMT can introduce contention between logical CPUs sharing a physical
      # core, potentially causing DSP load spikes. Disabling it can also reduce
      # overall processing capacity for complex Ardour projects.
      #
      # Disable Hyper-Threading in realtime:
      #   echo off | sudo tee /sys/devices/system/cpu/smt/control
      #
      # Enable Hyper-Threading in realtime:
      #   echo on | sudo tee /sys/devices/system/cpu/smt/control
      #
      # Check current status:
      #
      #   cat /sys/devices/system/cpu/smt/{active,control}
      #   lscpu -e=CPU,CORE,SOCKET,ONLINE
      #
      #   cat /sys/devices/system/cpu/{online,offline}
      #   nproc --all
      #   nproc
      #
      # Disable Hyper-Threading:
      "nosmt"
      # Disable at boot forcefully without being able to re-enable at runtime:
      # "nosmt=force"

      # Spectre/Meltdown mitigations.
      #
      # Disables all optional CPU vulnerability mitigations covered by the
      # kernel’s mitigation controls, including applicable Spectre and Meltdown
      # mitigations.
      #
      # WARNING: Reduces system security. For isolated benchmarks only.
      #
      # Be aware that this is broader than just Spectre and Meltdown, and the
      # kernel documentation explicitly warns that it exposes the system to CPU
      # vulnerabilities.
      #
      # Unlike SMT and dynamic preemption, this generally requires rebooting.
      #
      # Check status:
      #   grep . /sys/devices/system/cpu/vulnerabilities/*
      # Or:
      #   lscpu | grep -i vulnerability
      #
      # You should see a mixture of results such as:
      # - Not affected
      # - Mitigation: …
      # - Vulnerable
      # After booting with `mitigations=off`, compare the output.
      #
      # Some vulnerabilities may remain mitigated by hardware or firmware
      # independently of the kernel parameter.
      #
      # Disable mitigations:
      # "mitigations=off"
    ];
  };

  services.cron.enable = false;
}
