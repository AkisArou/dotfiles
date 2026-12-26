# A console login on a server should go straight to the shell.
if ! command -v sway >/dev/null && ! command -v startx >/dev/null; then
  return 0
fi

source "$HOME/.config/shell/common/hardware"

if gpu_has_amd; then
  export VDPAU_DRIVER=radeonsi
elif gpu_has_intel; then
  export WLR_RENDERER=vulkan
  export VDPAU_DRIVER=va_gl
fi

# Base functions
config_wayland() {
  export XDG_SESSION_TYPE=wayland
  export SDL_VIDEODRIVER=wayland
  export _JAVA_AWT_WM_NONREPARENTING=1
  export ROFI_DPI=-1
  # export QT_QPA_PLATFORM=wayland # Disable for android emulator for now
}

config_xorg() {
  export MOZ_USE_XINPUT2=1
  export MOZ_X11_EGL=1
  if [[ $ULTRAWIDE == 1 ]]; then
    export ROFI_DPI=-1
  else
    export ROFI_DPI=152
  fi
}

# WM functions
run_sway() {
  config_wayland
  export XDG_CURRENT_DESKTOP=sway
  export XDG_SESSION_DESKTOP=sway
  exec dbus-run-session sway
}

run_i3() {
  config_xorg
  exec startx
}

# Only run session chooser on first virtual terminal (e.g., tty1)
if [ -n "$XDG_VTNR" ] && [ "$XDG_VTNR" -eq 1 ] && [ -z "$WAYLAND_DISPLAY" ] && [ -z "$DISPLAY" ]; then
  echo "Select session type:"
  echo "1) sway (default)"
  echo "2) i3"
  printf "Enter choice [1-2]: "
  read -r session_choice

  session_choice=${session_choice:-1}

  if [ "$session_choice" = "1" ]; then
    run_sway
  elif [ "$session_choice" = "2" ]; then
    run_i3
  else
    echo "Falling back to default (sway)."
    run_sway
  fi

  unset session_choice
fi
