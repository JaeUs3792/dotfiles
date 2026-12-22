# 추가 설치 패키지

Omarchy 기본 설치 이후에 직접 추가한 패키지 목록입니다. 새로 설치한 시스템에서
이 저장소의 설정을 쓰려면 아래 패키지가 필요합니다.

한 번에 설치:

```bash
omarchy pkg add zen-browser-bin yazi fish gimp godot git-delta smartmontools libva-utils distrobox spotify-launcher ghostty gvfs-dnssd \
  ttf-firacode-nerd ttf-nerd-fonts-symbols-mono \
  gst-plugins-base gst-plugins-good gst-plugins-bad gst-libav
```

## 공식 저장소

| 패키지 | 용도 | 관련 설정 | 추가한 날 |
|---|---|---|---|
| `zen-browser-bin` | 기본 웹 브라우저 (Zen) | `.config/mimeapps.list`, `.config/zen/user.js` | 2026-12-08 |
| `yazi` | 터미널 파일 관리자. 플러그인은 `ya pkg install`로 설치 | `.config/yazi/` | 2026-12-03 |
| `fish` | 터미널의 기본 대화형 셸 (로그인 셸은 bash 유지) | `.config/fish/`, `.config/foot/foot.ini`의 `shell=fish` | 2026-12-03 |
| `tailscale` | 메시 VPN. `omarchy install service tailscale`로 설치·설정 | `.config/omarchy/shell.json` (바 위젯) | 2026-12-04 |
| `gimp` | 이미지 편집 | 없음 | 2026-12-03 |
| `godot` | 게임 엔진 | 없음 | 2026-12-03 |
| `git-delta` | lazygit의 side-by-side diff 표시 | `.config/lazygit/config.yml` | 2026-12-03 |
| `ttf-firacode-nerd` | Jaevil 편집기 본문 폰트 (FiraCode Nerd Font Mono) | `~/.config/jaevil/config.toml` (저장소 밖) | 2026-12-03 |
| `ttf-nerd-fonts-symbols-mono` | Jaevil 아이콘 폰트 (Symbols Nerd Font Mono) | 위와 같음 | 2026-12-03 |
| `smartmontools` | 디스크 SMART 상태 확인 (`smartctl`) | 없음 | 2026-12-03 |
| `libva-utils` | 하드웨어 비디오 가속 확인 (`vainfo`) | 없음 | 2026-12-03 |
| `gst-plugins-base` | Layerec의 유튜브·영상 창 재생 (GStreamer 플러그인) | 없음 | 2026-12-04 |
| `gst-plugins-good` | 위와 같음 | 없음 | 2026-12-04 |
| `gst-plugins-bad` | 위와 같음 | 없음 | 2026-12-04 |
| `gst-libav` | 위와 같음 (FFmpeg 기반 코덱) | 없음 | 2026-12-04 |
| `distrobox` | Vivado·PetaLinux 2024.2용 Ubuntu 22.04 컨테이너 (`vivado-ubuntu`, podman 백엔드) | `~/.bashrc`의 컨테이너 전용 Xilinx 블록, `~/.Xilinx/Vivado/2024.2/vivado.xml`의 `SCALING_TYPE=3`·`SCALE_BY=200` (4K 2배 배율, 둘 다 저장소 밖) | 2026-12-09 |
| `spotify-launcher` | Spotify 공식 클라이언트 설치·업데이트 관리 (처음 실행할 때 클라이언트를 받음) | 없음 | 2026-12-15 |
| `ghostty` | 기본 터미널. Kitty graphics protocol로 터미널에 이미지 표시 | `.config/ghostty/`, `.config/xdg-terminals.list` | 2026-12-17 |
| `gvfs-dnssd` | GVfs의 WebDAV 백엔드. Folio 주소창에서 `davs://서버/경로/`로 WebDAV 서버를 열 수 있게 함 | 없음 | 2026-12-22 |

## AUR

```bash
omarchy pkg aur add verible-bin
```

| 패키지 | 용도 | 관련 설정 | 추가한 날 |
|---|---|---|---|
| `verible-bin` | Verilog/SystemVerilog 포매터·린터·언어 서버 | 없음 | 2026-12-03 |

## 패키지 관리자 밖에서 설치한 것

| 프로그램 | 용도 | 설치 방법 | 관련 설정 | 추가한 날 |
|---|---|---|---|---|
| `rustup` | Rust 툴체인 관리자 (`rustc`, `cargo`, `rust-analyzer`) | `omarchy install dev-env rust` (`clang` 설치 후 공식 rustup 스크립트 실행) | `.config/fish/config.fish`의 `~/.cargo/bin` PATH | 2026-12-04 |

## 설정이 필요로 하지만 Omarchy가 이미 제공하는 것

따로 설치할 필요는 없지만, Omarchy가 아닌 환경에서는 직접 설치해야 합니다.

| 패키지 | 관련 설정 |
|---|---|
| `hyprland` | `.config/hypr/` |
| `neovim` (LazyVim) | `.config/nvim/` |
| `lazygit` | `.config/lazygit/` |
| `mpv` | `.config/mpv/` |
| `tmux` | `.config/tmux/` (Omarchy 기본 + fish 셸) |
| Nerd Font (JetBrainsMono) | lazygit 아이콘 (`nerdFontsVersion: "3"`) |
