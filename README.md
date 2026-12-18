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
for d in fish foot ghostty hypr lazygit mpv nvim tmux yazi; do
  ln -s ~/.dotfiles/.config/$d ~/.config/$d
done

# 파일 하나만 링크하는 것
ln -s ~/.dotfiles/.config/starship.toml  ~/.config/starship.toml
ln -s ~/.dotfiles/.config/mimeapps.list  ~/.config/mimeapps.list
ln -s ~/.dotfiles/.config/xdg-terminals.list ~/.config/xdg-terminals.list
ln -s ~/.dotfiles/.config/omarchy/shell.json ~/.config/omarchy/shell.json
ln -s ~/.dotfiles/.config/herdr/config.toml ~/.config/herdr/config.toml
ln -s ~/.dotfiles/.config/fcitx5/config ~/.config/fcitx5/config
ln -s ~/.dotfiles/.config/omarchy/plugins/jaeus.workspaces \
      ~/.config/omarchy/plugins/jaeus.workspaces
ln -s ~/.dotfiles/.local/bin/organum ~/.local/bin/organum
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
| 터미널 | `.config/ghostty/`, `.config/xdg-terminals.list`, `.config/foot/`, `.config/tmux/`, `.config/herdr/` | 기본 터미널은 Ghostty(2026-12-17). Kitty graphics protocol로 이미지를 표시하려고 foot에서 바꿈. herdr 안에서도 보이도록 `kitty_graphics = true`. ghostty·foot·tmux·herdr 모두 대화형 셸로 fish를 띄움. 로그인 셸은 bash 그대로 |
| Neovim | `.config/nvim/` | `lua/plugins/theme.lua`는 Omarchy 테마로 가는 **절대 경로** 링크(`/home/jaeus/.local/state/omarchy/current/theme/neovim.lua`). 상대 경로 링크는 저장소 위치에 따라 깨지기 때문. 사용자 이름이 `jaeus`가 아닌 PC에서는 다시 걸어야 함 |
| fish | `.config/fish/` | Omarchy의 bash 설정을 옮겨 온 `conf.d/omarchy.fish` 포함. `fish_variables`는 추적하지 않음 |
| 프롬프트 | `.config/starship.toml` | pastel-powerline 프리셋 |
| yazi | `.config/yazi/`, `scripts/yazi-*` | 플러그인은 `ya pkg install`로 설치(저장소에는 `package.toml`만). `scripts/`는 yazi의 검색·드라이브 이동용 |
| lazygit | `.config/lazygit/` | 한국어 UI, Nerd Font 아이콘, delta side-by-side diff |
| 한글 입력(fcitx5) | `.config/fcitx5/config` | 왼쪽 Shift만 눌러도 한/영이 바뀌던 Omarchy 기본값을 끔(2026-12-15). `[Hotkey/AltTriggerKeys]`는 빈 채로 남겨 둠. 제목까지 지우면 fcitx5 기본값인 `Shift_L`로 돌아감. Omarchy 마이그레이션 `1791676907`이 아직 실행되지 않은 PC에서는 업데이트 때 `0=Shift_L`이 다시 들어가므로 그때 지움. 한/영 전환은 한/영 키와 `Super+I` |
| 기본 앱 | `.config/mimeapps.list` | 기본 브라우저는 Zen, 텍스트 파일은 Omarchy 편집기 |
| Zen 브라우저 | `.config/zen/user.js` | 아래 참고 |
| Organum 실행 스크립트 | `.local/bin/organum` | 아래 참고 |

### Organum 실행 스크립트 (2026-12-09)

- `~/.local/share/organum/organum` 바이너리를 띄우는 래퍼입니다. 바이너리 설치와
  갱신 방법은 `~/Work/OrganumNotes/HANDOFF.md`에 있습니다.
- **`WEBKIT_DISABLE_DMABUF_RENDERER=1`**: 이 컴퓨터는 NVIDIA라 WebKitGTK가 GBM 버퍼를
  못 잡아 창이 비어 보입니다. Intel GPU 컴퓨터에서는 이 줄이 필요 없습니다.
- **출력을 `~/.local/state/organum/organum.log`에 남김**. 런처로 띄우면 출력이
  `/dev/null`로 가서, 2026-12-09 WebKit 렌더러가 abort했을 때 WebKit이 직전에 찍는
  이유 메시지를 못 건졌습니다. 다시 죽으면 이 로그의 마지막 줄을 봅니다.
- 로그는 실행할 때마다 이어 쓰고, 1 MB를 넘으면 `organum.log.1`로 넘깁니다(한 세대만
  보관). 터미널에서 실행해도 출력은 화면이 아니라 이 파일로 갑니다.

### herdr 에이전트 연동 (2026-12-08)

herdr가 Claude Code 세션의 상태를 알 수 있도록 연동을 설치해 뒀습니다. 파일은
dotfiles에 넣지 않고 명령으로 재현합니다. 훅 스크립트는 herdr가 자기 버전에 맞춰
만드는 것이라 고정해 두면 herdr 업데이트 때 어긋나기 때문입니다.

```bash
herdr integration install claude   # 설치
herdr integration status           # 확인: "claude: current" 로 나오면 됨
```

- 설치하면 `~/.claude/hooks/herdr-agent-state.sh`가 생기고, `~/.claude/settings.json`에
  세션 시작 훅이 추가됩니다.
- 다른 에이전트는 설치하지 않았습니다. 필요하면 `herdr integration install <이름>`
  (`pi`, `codex`, `opencode` 등)으로 추가합니다.
- Omarchy로 에이전트를 새로 설치할 때는 `omarchy-agent-integrate-herdr`가 이 연동을
  자동으로 걸어 줍니다.

### Zen 브라우저 (2026-12-08)

- **UI 언어를 한국어로 고정** (`intl.locale.requested = "ko"`). Zen은 한국어 번역을
  내장하고 있지만 시스템 로케일(`ko_KR`)을 자동으로 따르지 않아, 설정이 비어 있으면
  영어로 뜹니다.
- **비밀번호 저장을 끔** (`signon.rememberSignons`, `signon.autofillForms`,
  `signon.generation.enabled` 모두 `false`). 브라우저에 비밀번호를 저장하지 않기로 함.
- `user.js`는 Zen을 켤 때마다 다시 적용됩니다. 설정 화면에서 이 값들을 바꿔도
  재시작하면 되돌아가므로, 바꾸려면 이 파일을 고칩니다.
- **번역 제안 팝업을 끔** (`browser.translations.automaticallyPopup = false`).
  외국어 페이지를 열 때마다 뜨는 제안이 불필요해서 끔. 번역 기능 자체는 켜져 있어
  필요하면 주소창의 번역 버튼을 누르면 됩니다.
- **서명 없는 확장 허용** (`xpinstall.signatures.required = false`). 아래 Keyshift가
  서명되지 않은 확장이라 필요합니다. 이 값을 되돌리면 Keyshift가 꺼집니다.
- 북마크·탭·확장 기능은 Firefox Sync(Mozilla 계정)로 맞출 수 있습니다. 쓴다면
  동기화 항목에서 비밀번호는 빼 둡니다. `about:config` 값은 대부분 동기화되지 않아
  이 `user.js`가 그 역할을 합니다.

#### 확장 기능

| 확장 | 출처 | 용도 |
|---|---|---|
| uBlock Origin | addons.mozilla.org | 광고·추적 차단 |
| Bitwarden | addons.mozilla.org | 비밀번호 관리자. 브라우저 자체 비밀번호 저장을 끈 대신 씀 |
| SingleFile | addons.mozilla.org | 웹 페이지를 HTML 파일 하나로 저장 |
| Flagfox | addons.mozilla.org | 접속한 서버의 국가 표시 |
| Keyshift 0.2.0 | 직접 만든 확장 (`~/Work/keyshift`, `git.jaeus.org/JaeUs/keyshift`) | 웹 페이지 영상·음악의 피치(조옮김), 속도, 구간 반복 조절 |

Keyshift는 스토어에 올리지 않은 확장이라 설치 방법이 다릅니다 (2026-12-08 설치).

1. `user.js`가 적용된 상태여야 합니다(서명 없는 확장 허용). 적용 후 Zen을 재시작합니다.
2. Zen에서 `~/Work/keyshift/dist/keyshift-0.2.0.xpi`를 엽니다. 주소창에
   `file:///home/jaeus/Work/keyshift/dist/keyshift-0.2.0.xpi`를 넣거나,
   `about:addons`의 톱니바퀴 → "파일에서 부가 기능 설치"를 씁니다.
3. 새 버전을 만들면 같은 방법으로 새 `.xpi`를 다시 설치합니다. 자동 업데이트는 없습니다.

확장 ID는 `keyshift@jaeus.local`이고 Firefox 140 이상이 필요합니다. 확장 자체의
설명과 피치 변환 원리는 keyshift 저장소의 README에 있습니다.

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
