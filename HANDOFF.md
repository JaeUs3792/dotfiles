# 인수인계: linhome(`jaeus-home-lin`)에서 확인할 것

2026-12-09에 hsc PC(`jaeus-gigabyte-z790aorus`)에서 `omarchy-hsc`와
`omarchy-linhome`을 `omarchy` 브랜치 하나로 합쳤습니다. 이 문서는 linhome에서
전환하고 확인할 순서입니다. 다 끝나면 이 파일은 지웁니다.

## 바뀐 것

| 대상 | 내용 |
|---|---|
| 브랜치 | 모든 PC가 `omarchy` 하나를 씀. 원격 `omarchy-linhome`은 `omarchy`에 병합하고 2026-12-18에 삭제. `omarchy-hsc`는 확인 후 삭제 예정 |
| 저장소 위치 | `~/Work/dotfiles`에 두고 `~/.dotfiles`는 그곳을 가리키는 링크 |
| 모니터 | linhome의 3대 배치가 `monitors.lua`에서 `.config/hypr/hosts/jaeus-home-lin.lua`로 이동. `monitors.lua`가 `/etc/hostname`을 읽어 그 PC의 파일만 불러옴 |
| `shell.json` | 링크로 두고 모든 PC가 같은 값을 씀. linhome 저장소 값 그대로(바 배경 `opaque`)에서 dock의 `X` 고정만 뺌 |
| `mimeapps.list` | linhome 내용과 동일 |
| nvim `theme.lua` | 상대 경로 링크에서 절대 경로 링크로 바꿈 (저장소 위치가 바뀌어도 안 깨지게) |

herdr, zen, PACKAGES.md는 linhome 것 그대로입니다.

## linhome에서 할 일

### 1. 남은 작업이 있는지 확인

```bash
cd ~/.dotfiles && git fetch && git status && git log --oneline origin/omarchy..HEAD
```

`omarchy-linhome`은 `5711cbc`까지 병합했습니다. 커밋 안 된 변경이 있거나 위 명령에
커밋이 나오면 멈추고, 먼저 `omarchy`에
합칩니다. 없으면 다음으로 갑니다.

### 2. 저장소를 `~/Work/dotfiles`로 옮기기

```bash
cd ~ && mkdir -p ~/Work
mv ~/.dotfiles ~/Work/dotfiles && ln -s Work/dotfiles ~/.dotfiles
```

`~/.config`의 링크는 모두 `~/.dotfiles/...`를 가리키므로 그대로 동작합니다.

### 3. `omarchy` 브랜치로 전환

```bash
cd ~/.dotfiles && git fetch && git switch omarchy && git pull --ff-only
```

설정 파일이 링크라서 전환하는 순간 실제 설정이 바뀝니다.

### 4. `shell.json`을 링크로 바꾸기

README에 "저장소 쪽과 실제 파일이 서로 다름"이라고 적혀 있던 파일입니다. 먼저
비교하고, 실제 파일에만 있는 값 중 남길 것이 있으면 저장소에 반영해 커밋합니다.

```bash
diff ~/.config/omarchy/shell.json ~/.dotfiles/.config/omarchy/shell.json
mv ~/.config/omarchy/shell.json ~/.config/omarchy/shell.json.bak
ln -s ~/.dotfiles/.config/omarchy/shell.json ~/.config/omarchy/shell.json
```

### 5. 확인

- [ ] `cat /etc/hostname`이 `jaeus-home-lin`인지. 다르면
      `.config/hypr/hosts/` 안의 파일 이름을 그 값으로 바꿔야 모니터 설정이 적용됨
- [ ] `hyprctl reload && hyprctl configerrors`에 오류가 없는지
- [ ] `hyprctl monitors`에서 모니터 3대의 해상도, 위치, 세로 모니터 회전이 전과 같은지
- [ ] `test -e ~/.config/nvim/lua/plugins/theme.lua && echo ok`가 `ok`인지, nvim 테마가 정상인지
- [ ] 바 배경이 `opaque`이고 dock에 `X`가 없는지
- [ ] 기본 브라우저가 Zen인지, 텍스트 파일이 Omarchy 편집기로 열리는지

### 6. 정리 (모두 확인된 뒤)

```bash
git branch -d omarchy-linhome
git push origin --delete omarchy-hsc
git rm HANDOFF.md && git commit -m "docs : drop HANDOFF.md after linhome switch"
```

hsc PC에서도 `git branch -d omarchy-hsc`로 로컬 브랜치를 지웁니다.

## hsc에서 확인하지 못한 것

- 호스트 파일이 실제로 적용되는지. hsc에는 호스트 파일이 없어서, Lua에서
  `/etc/hostname`을 읽는 것과 `hypr.hosts.jaeus-home-lin` 모듈이 경로상 찾아지는
  것까지만 확인했습니다.
- linhome의 실제 `shell.json`이 저장소와 어떻게 다른지.
- linhome의 사용자 이름. `theme.lua` 링크가 `/home/jaeus/...` 절대 경로라
  사용자 이름이 다르면 다시 걸어야 합니다.
