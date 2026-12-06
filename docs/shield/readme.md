# NVIDIA Shield TV

Record of what has been changed on the living room Shield TV, kept so it can
be re-applied after a firmware update or undone.

The box is the 2019 tube (codename `sif`, 2 GB RAM, Android 11, build
`RQ1A.210105.003.7825199_4387.0822`). It has no root. Everything here goes
through network ADB or the Shield's own settings.

## Why

2 GB of RAM ran out while streaming. Android's low-memory killer then killed
apps every few seconds, including the launcher, which showed up as lag,
repeated button presses, and the Home button landing on the stock launcher.
The fixes are mostly about freeing memory and removing things that restart
themselves.

## Files

- `disabled.txt`: packages kept disabled, one per line, with what each one is.
- `settings.txt`: Android settings kept at a non-stock value.
- `shield.fish`: applies or reverts both lists.

The lists are the source of truth. Change a list first, then run the script,
so the files always match the Shield.

## Usage

Turn on Settings > Device Preferences > Developer options > Network
debugging on the Shield, then:

```
./shield.fish status <shield-ip>    # what differs from the lists, changes nothing
./shield.fish apply <shield-ip>     # disable the listed packages, write the settings
./shield.fish restore <shield-ip>   # enable them all again, write stock settings
```

`SHIELD_HOST` works in place of the argument. The script gets `adb` from
nixpkgs through its `nix-shell` shebang.

The first connection shows an "Allow USB debugging?" prompt on the TV. The
ADB key lives in `~/.android`, which does not survive a reboot on a machine
with an impermanent home, so the prompt comes back after each reboot.

Packages are disabled with `pm disable-user`, never uninstalled, so `restore`
brings everything back. To bring back one package, comment its line out and
run:

```
adb -s <shield-ip>:5555 shell pm enable <package>
```

Notes:

- A SHIELD Experience update can re-enable packages. Run `status` after one,
  then `apply`.
- `status` always reports `com.nvidia.benchmarkblocker` as disabled but not
  listed. NVIDIA ships it disabled.
- `restore` re-enables the stock launcher, which outranks Projectivy and takes
  the Home button back.
- `apply` refuses to disable a launcher when no other launcher is installed.
  On a factory-reset Shield, install Projectivy first.
- cleanyour.tv found that with `com.google.android.tvrecommendations`
  disabled, the SHIELD TV phone remote app connects but its keys do nothing.
  If `com.nvidia.shield.remote.server` is ever enabled again and the phone
  remote misbehaves, enable that one too.

## Changes the script can't replay

These were made by hand on 2026-12-02.

| Change | Where | Undo |
|---|---|---|
| Dolby audio processing Off. The Shield had been re-encoding all audio, silence included, to Dolby Digital Plus around the clock. Audio now passes through for the receiver to decode. | Settings > Device Preferences > Display & Sound > Advanced sound settings | Turn it back on |
| Surround sound Manual, with Dolby TrueHD enabled. The projector advertises DTS-HD but not TrueHD. Not yet tested with a TrueHD track. | Same menu | Set to Auto. Do this if a TrueHD track plays silent |
| Projectivy wallpaper set to the built-in default instead of an online rotating source. About 18 MB less graphics memory. | Projectivy settings | Pick another wallpaper provider |
| Button Mapper (`flar2.homebutton`) uninstalled. It kept getting killed and restarted, which caused the repeated presses. | | Reinstall from the Play Store |
| Spotify uninstalled. It started itself at every boot and was never opened. Music goes to the receiver's own Spotify Connect. | | Reinstall from the Play Store |
| Netflix replaced by a stub under the same package name, `com.netflix.ninja`. The remote's Netflix button is hard-wired in NVIDIA's firmware, and the stub makes it toggle mute. | Source and APK are in `~/downloads/shield-netflix-stub-kit`, not in this repo | `adb uninstall com.netflix.ninja`, then install Netflix from the Play Store |

## Credit

Most of `disabled.txt` comes from the `examples/nvidia-shield-tv-2019` list in
[cleanyour.tv](https://cleanyour.tv/), which was tested on the same model and
build.
