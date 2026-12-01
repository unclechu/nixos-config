#!/usr/bin/env bash
set -o errexit || exit; set -o errtrace; set -o nounset; set -o pipefail

if (( $# != 1 )) || [[ $1 != switch && $1 != boot ]]; then
	>&2 echo '[FAIL] Incorrect arguments!'
	exit 1
fi

if [[ /etc/nixos/machine-specific.nix -ef /etc/nixos/hardware/wenzel-silver-laptop.nix ]]; then
	GRAPHICS_PROFILE_BUILD='/etc/nixos/build-profile.sh graphics boot'
else
	GRAPHICS_PROFILE_BUILD=''
fi

set -o xtrace
sudo su -c "
	set -o errexit || exit; set -o errtrace; set -o nounset; set -o pipefail
	/etc/nixos/build-profile.sh audio boot
	$GRAPHICS_PROFILE_BUILD
	nixos-rebuild -- $1
"
