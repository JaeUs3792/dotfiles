# 터미널에 글자가 입력되지 않고 Super+Q가 동작하지 않던 문제

- 날짜: 2026-12-23
- PC: jaeus-home-lin (모니터 3대: DP-2, DP-1, HDMI-A-1 세로)
- 상태: 해결됨

## 증상

| 동작 | 결과 |
|---|---|
| 터미널에 글자 입력 | 안 됨 |
| Super+Q (창 닫기) | 안 됨 |
| Super+Enter (터미널) | 됨 |
| Super+Shift+Enter (브라우저) | 됨 |
| Super+Shift+F (파일 관리자) | 됨 |

## 원인

Omarchy 메뉴가 세로 모니터(HDMI-A-1)에 열린 채로 키보드 포커스를 잡고 있었다.

- **글자 입력이 안 된 이유:** 키 입력이 터미널이 아니라 메뉴로 갔다.
- **Super+Q가 안 된 이유:** 이 키는 활성 창을 닫는데, 메뉴가 포커스를 가진 동안에는 활성 창이 없었다. 단축키 설정 자체는 정상이다.
- **나머지 단축키가 된 이유:** 앱을 실행하기만 하므로 활성 창이 필요 없다.

### 확인한 근거

- `hyprctl activewindow`의 결과가 `Invalid`였다.
- `hyprctl layers`에서 HDMI-A-1의 overlay 레이어에 `omarchy-menu`가 화면 전체 크기로 떠 있었다.
- 메뉴를 닫자 레이어가 사라지고 Ghostty 창이 다시 활성 창이 되었다.
- `hyprctl configerrors`에는 오류가 없었다.

## 해결

tty3에서 메뉴만 닫았다. 설정 파일은 바꾸지 않았고, 닫힌 창도 없다.

```bash
OMARCHY_PATH=/usr/share/omarchy omarchy-shell shell hide omarchy.menu
```

## 다시 발생하면

1. 모니터 3대를 모두 보고 메뉴가 열려 있는지 확인한다.
2. **Esc**를 눌러 닫는다.
3. 닫히지 않으면 **Ctrl+Alt+F3**으로 TTY에 로그인해 위 명령을 실행한다.
4. **Ctrl+Alt+F1**로 데스크톱에 돌아온다.

메뉴를 닫기 전에 상태를 확인하려면 TTY에서 다음을 실행한다. TTY에는 Hyprland 세션 변수가 없어서 첫 줄이 필요하다.

```bash
# bash 기준
export HYPRLAND_INSTANCE_SIGNATURE=$(ls -t /run/user/$(id -u)/hypr | head -1)
hyprctl activewindow
hyprctl layers | grep omarchy-menu
```

`activewindow`가 `Invalid`이고 `omarchy-menu`가 보이면 같은 문제다.

## 아직 모르는 점

- 메뉴가 왜 열렸는지는 확인하지 못했다.
- 메뉴가 멈춘 것인지, 다른 모니터에서 입력을 기다리던 것인지도 알 수 없다. Esc를 눌러 보기 전에 명령으로 닫았기 때문이다.
- 다음에 Esc로도 닫히지 않으면 Omarchy 버그일 수 있으므로, 닫기 전에 위 확인 명령의 결과를 남겨 둔다.
