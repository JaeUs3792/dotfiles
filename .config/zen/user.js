// UI 언어를 한국어로
user_pref("intl.locale.requested", "ko");

// 비밀번호/로그인 저장 끄기
user_pref("signon.rememberSignons", false);
user_pref("signon.autofillForms", false);
user_pref("signon.generation.enabled", false);

// 서명 없는 확장 허용: 직접 만든 Keyshift(keyshift@jaeus.local)를 설치하기 위해 필요
user_pref("xpinstall.signatures.required", false);

// 외국어 페이지에서 번역 제안 팝업을 자동으로 띄우지 않음 (주소창의 번역 버튼은 그대로)
user_pref("browser.translations.automaticallyPopup", false);
