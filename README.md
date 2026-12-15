# dotfiles

Omarchy(Arch + Hyprland) 데스크톱의 개인 설정 저장소입니다. 이 문서는 새 컴퓨터나
새 작업 세션에서 **지금 상태를 이어받기 위한 안내**입니다. 설정을 바꿀 때마다 같이
고칩니다.

## 브랜치

| 브랜치 | 내용 |
|---|---|
| `omarchy` | 모든 Omarchy PC가 같이 쓰는 브랜치. **현재 쓰는 브랜치** |
| `main` | Omarchy 이전의 옛 설정(X11, bspwm, emacs, Windows/WSL). 더 이상 갱신하지 않음 |

## 구조와 적용 방식

실제 파일은 이 저장소에 두고, 원래 위치(`~/.config/...`)에는 **심볼릭 링크**를 겁니다.
설치 스크립트는 없고 링크는 손으로 겁니다.

```bash
git clone https://github.com/JaeUs3792/dotfiles.git ~/Work/dotfiles
ln -s Work/dotfiles ~/.dotfiles      # 아래 링크들은 모두 ~/.dotfiles 를 거침
cd ~/.dotfiles && git switch omarchy

# 폴더 통째로 링크하는 것
for d in fish foot hypr lazygit mpv nvim tmux yazi; do
  ln -s ~/.dotfiles/.config/$d ~/.config/$d
done

# 파일 하나만 링크하는 것
ln -s ~/.dotfiles/.config/starship.toml  ~/.config/starship.toml
ln -s ~/.dotfiles/.config/mimeapps.list  ~/.config/mimeapps.list
ln -s ~/.dotfiles/.config/omarchy/shell.json ~/.config/omarchy/shell.json
ln -s ~/.dotfiles/.config/herdr/config.toml ~/.config/herdr/config.toml
ln -s ~/.dotfiles/.config/fcitx5/config ~/.config/fcitx5/config
ln -s ~/.dotfiles/.config/omarchy/plugins/jaeus.workspaces \
      ~/.config/omarchy/plugins/jaeus.workspaces
```

링크를 걸기 전에 같은 이름의 기존 폴더/파일이 있으면 먼저 옮겨 둡니다. 필요한
패키지는 [PACKAGES.md](PACKAGES.md)에 있습니다.

### 링크로 처리되지 않는 것

| 파일 | 이유 | 적용 방법 |
|---|---|---|
| `.config/zen/user.js` | Zen 프로필 폴더 이름이 설치마다 무작위(`xxxxxxxx.Default (release)`) | Zen을 한 번 실행해 프로필을 만든 뒤 `ln -s ~/.dotfiles/.config/zen/user.js ~/.config/zen/<프로필 폴더>/user.js` |

## 설정별 메모

| 대상 | 위치 | 결정한 내용 |
|---|---|---|
| Hyprland | `.config/hypr/` | Lua 설정(새 Omarchy 레이아웃). 모니터 배치처럼 PC마다 다른 것은 `hosts/<호스트 이름>.lua`에 두고, `monitors.lua`가 `/etc/hostname`을 읽어 그 PC의 파일만 불러옴. 파일이 없는 PC는 상단 바의 모니터 패널 설정만 씀. Organum은 `Super+Shift+O`, Jaevil은 `Super+Shift+V` |
| Omarchy 셸 | `.config/omarchy/` | `shell.json`은 셸이 직접 다시 쓰는 파일이지만 링크를 따라가서 쓰므로 링크로 둠. 모든 PC가 같은 값을 씀(바 배경 `opaque`). 15분 뒤 잠금, 바에 tailscale 위젯, 직접 만든 작업공간 플러그인(`jaeus.workspaces`) |
| 터미널 | `.config/foot/`, `.config/tmux/`, `.config/herdr/` | foot·tmux·herdr 모두 대화형 셸로 fish를 띄움. 로그인 셸은 bash 그대로 |
| Neovim | `.config/nvim/` | `lua/plugins/theme.lua`는 Omarchy 테마로 가는 **절대 경로** 링크(`/home/jaeus/.local/state/omarchy/current/theme/neovim.lua`). 상대 경로 링크는 저장소 위치에 따라 깨지기 때문. 사용자 이름이 `jaeus`가 아닌 PC에서는 다시 걸어야 함 |
| fish | `.config/fish/` | Omarchy의 bash 설정을 옮겨 온 `conf.d/omarchy.fish` 포함. `fish_variables`는 추적하지 않음 |
| 프롬프트 | `.config/starship.toml` | pastel-powerline 프리셋 |
| yazi | `.config/yazi/`, `scripts/yazi-*` | 플러그인은 `ya pkg install`로 설치(저장소에는 `package.toml`만). `scripts/`는 yazi의 검색·드라이브 이동용 |
| lazygit | `.config/lazygit/` | 한국어 UI, Nerd Font 아이콘, delta side-by-side diff |
| 한글 입력(fcitx5) | `.config/fcitx5/config` | 왼쪽 Shift만 눌러도 한/영이 바뀌던 Omarchy 기본값을 끔(2026-12-15). `[Hotkey/AltTriggerKeys]`는 빈 채로 남겨 둠. 제목까지 지우면 fcitx5 기본값인 `Shift_L`로 돌아감. Omarchy 마이그레이션 `1791676907`이 아직 실행되지 않은 PC에서는 업데이트 때 `0=Shift_L`이 다시 들어가므로 그때 지움. 한/영 전환은 한/영 키와 `Super+I` |
| 기본 앱 | `.config/mimeapps.list` | 기본 브라우저는 Zen, 텍스트 파일은 Omarchy 편집기 |
| Zen 브라우저 | `.config/zen/user.js` | 아래 참고 |

### Zen 브라우저 (2026-12-08)

- **UI 언어를 한국어로 고정** (`intl.locale.requested = "ko"`). Zen은 한국어 번역을
  내장하고 있지만 시스템 로케일(`ko_KR`)을 자동으로 따르지 않아, 설정이 비어 있으면
  영어로 뜹니다.
- **비밀번호 저장을 끔** (`signon.rememberSignons`, `signon.autofillForms`,
  `signon.generation.enabled` 모두 `false`). 브라우저에 비밀번호를 저장하지 않기로 함.
- `user.js`는 Zen을 켤 때마다 다시 적용됩니다. 설정 화면에서 이 값들을 바꿔도
  재시작하면 되돌아가므로, 바꾸려면 이 파일을 고칩니다.
- 북마크·탭·확장 기능은 Firefox Sync(Mozilla 계정)로 맞출 수 있습니다. 쓴다면
  동기화 항목에서 비밀번호는 빼 둡니다. `about:config` 값은 대부분 동기화되지 않아
  이 `user.js`가 그 역할을 합니다.

## 작업 규칙

- 설정을 바꾸면 **이 저장소에 반영하고 바로 커밋**합니다. 시스템에만 적용하고
  끝내지 않습니다.
- 커밋 메시지는 `대상 : 설명` 형식입니다. 예: `zen : Korean UI locale, stop offering to save passwords`
- 패키지를 추가하면 [PACKAGES.md](PACKAGES.md)에 용도·관련 설정·날짜를 적습니다.
- 왜 그렇게 정했는지 설명이 필요한 결정은 위 "설정별 메모"에 적습니다.
- push는 따로 정할 때만 합니다.

## Quake 콘솔의 Claude 세션

`Super + `` ` ``로 여는 Quake 콘솔에는 Omarchy 기본 에이전트(Claude Code)가 `~/Work`에서
뜹니다. 설정 작업은 주로 여기서 합니다.

- 콘솔을 새로 열면 항상 새 대화로 시작합니다. 이전 대화는 `/resume`으로 이어갑니다.
- 세션을 넘어 유지되는 메모는 `~/.claude/projects/-home-jaeus-Work/memory/`에
  있습니다(이 저장소 밖). 위 작업 규칙도 거기에 저장돼 있어 새 세션에 자동으로 적용됩니다.
