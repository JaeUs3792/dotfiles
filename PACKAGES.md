# 추가 설치 패키지

Omarchy 기본 설치 이후에 직접 추가한 패키지 목록입니다. 새로 설치한 시스템에서
이 저장소의 설정을 쓰려면 아래 패키지가 필요합니다.

한 번에 설치:

```bash
omarchy pkg add vivaldi yazi fish nushell gimp godot git-delta smartmontools libva-utils \
  ttf-firacode-nerd ttf-nerd-fonts-symbols-mono dkms
```

## 공식 저장소

| 패키지 | 용도 | 관련 설정 | 추가한 날 |
|---|---|---|---|
| `vivaldi` | 기본 웹 브라우저 | `.config/mimeapps.list` | 2026-12-03 |
| `yazi` | 터미널 파일 관리자. 플러그인은 `ya pkg install`로 설치 | `.config/yazi/` | 2026-12-03 |
| `fish` | 터미널의 기본 대화형 셸 (로그인 셸은 bash 유지) | `.config/fish/`, `~/.config/foot/foot.ini`의 `shell=fish` | 2026-12-03 |
| `nushell` | 구조화된 데이터를 다루는 셸 (`nu`) | `.config/nushell/` (아직 미연결) | 2026-12-03 |
| `tailscale` | 메시 VPN. `omarchy install service tailscale`로 설치·설정 | `.config/omarchy/shell.json` (바 위젯) | 2026-12-04 |
| `gimp` | 이미지 편집 | 없음 | 2026-12-03 |
| `godot` | 게임 엔진 | 없음 | 2026-12-03 |
| `git-delta` | lazygit의 side-by-side diff 표시 | `.config/lazygit/config.yml` | 2026-12-03 |
| `ttf-firacode-nerd` | Jaevil 편집기 본문 폰트 (FiraCode Nerd Font Mono) | `~/.config/jaevil/config.toml` (저장소 밖) | 2026-12-03 |
| `ttf-nerd-fonts-symbols-mono` | Jaevil 아이콘 폰트 (Symbols Nerd Font Mono) | 위와 같음 | 2026-12-03 |
| `dkms` | 커널 모듈 자동 빌드 (`it87-dkms-git`에 필요) | 없음 | 2026-12-03 |
| `smartmontools` | 디스크 SMART 상태 확인 (`smartctl`) | 없음 | 2026-12-03 |
| `libva-utils` | 하드웨어 비디오 가속 확인 (`vainfo`) | 없음 | 2026-12-03 |

## AUR

```bash
omarchy pkg aur add it87-dkms-git verible-bin
```

| 패키지 | 용도 | 관련 설정 | 추가한 날 |
|---|---|---|---|
| `it87-dkms-git` | ODROID-H4의 팬·센서 칩(IT8613E) 드라이버 | `system/odroid-h4-fan/` | 2026-12-03 |
| `verible-bin` | Verilog/SystemVerilog 포매터·린터·언어 서버 | 없음 | 2026-12-03 |

### ODROID-H4 팬 제어

커널 내장 `it87`은 IT8613E를 인식하지 못해서 위 드라이버가 필요합니다. 또 펌웨어가
칩의 레지스터 뱅크를 2번으로 남겨 두기 때문에, 드라이버를 올리기 전에 0번으로 돌려야
합니다. `system/odroid-h4-fan/`의 파일을 아래 위치에 설치합니다.

| 저장소 파일 | 설치 위치 |
|---|---|
| `it87-bank0` | `/usr/local/sbin/it87-bank0` (실행 권한) |
| `it87-load.service` | `/etc/systemd/system/it87-load.service` |
| `fancontrol.service.d-it87.conf` | `/etc/systemd/system/fancontrol.service.d/it87.conf` |
| `fancontrol` | `/etc/fancontrol` (팬 커브) |

```bash
sudo systemctl enable --now it87-load.service fancontrol.service
```

## 설정이 필요로 하지만 Omarchy가 이미 제공하는 것

따로 설치할 필요는 없지만, Omarchy가 아닌 환경에서는 직접 설치해야 합니다.

| 패키지 | 관련 설정 |
|---|---|
| `hyprland` | `.config/hypr/` |
| `neovim` (LazyVim) | `.config/nvim/` |
| `lazygit` | `.config/lazygit/` |
| `fcitx5` | `.config/fcitx5/` |
| `mpv` | `.config/mpv/` |
| `tmux` | `.config/tmux/` (Omarchy 기본 + fish 셸) |
| Nerd Font (JetBrainsMono) | lazygit 아이콘 (`nerdFontsVersion: "3"`) |

## 설정만 있고 아직 설치하지 않은 것

저장소에 설정은 들어 있지만 이 시스템에는 프로그램이 없습니다. 쓰려면 설치가
필요합니다.

- `emacs`
- `zellij`
- `ghostty`, `wezterm`
- VS Code (`.config/Code`)
