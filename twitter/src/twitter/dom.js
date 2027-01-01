// Evaluated in the X page. Defines readers that only look at the rendered DOM.
// X dropped most data-testid attributes (2026-12), so rely on structure:
// <article>, /status/ID links, [lang] text blocks and data-engagement-action.
const root = document.querySelector('main') || document.body;
const clean = s => (s || '').replace(/[ \t]+\n/g, '\n').trim();
const statusOf = a =>
  (a.getAttribute('href') || '').match(/^(?:https:\/\/(?:x|twitter)\.com)?\/([^/]+)\/status\/(\d+)\/?$/);
const count = (art, action) => {
  const box = art.querySelector(`[data-engagement-action="${action}"]`);
  const btn = box && (box.matches('button') ? box : box.querySelector('button'));
  const m = btn && (btn.getAttribute('aria-label') || '').match(/^\s*(\d[\d.,]*)/);
  return m ? Number(m[1].replace(/[.,]/g, '')) : 0;
};
// X machine-translates posts in other languages; go back to what was written.
const showOriginals = () => {
  const bs = Array.from(root.querySelectorAll('article button, article [role="button"]'))
    .filter(b => /^(show original|mostrar original|ver original)$/i.test((b.innerText || '').trim()));
  bs.forEach(b => b.click());
  return bs.length;
};
// Image and video addresses. Chrome runs with images off and video downloads
// blocked, but the <img src> and <video poster> attributes are still in the DOM,
// so the caller can fetch a file only when it wants to look at it.
const mediaUrl = (src, size) => {
  try {
    const u = new URL(src, location.origin);
    if (u.hostname !== 'pbs.twimg.com') return null;
    if (u.pathname.startsWith('/media/')) u.searchParams.set('name', size);
    return u.href;
  } catch (e) { return null; }
};
const mediaOf = art => {
  const photos = Array.from(art.querySelectorAll('a[href*="/photo/"] img, [data-testid="tweetPhoto"] img'))
    .map(i => mediaUrl(i.getAttribute('src'), 'small')).filter(Boolean);
  const videos = Array.from(art.querySelectorAll('video'))
    .map(v => mediaUrl(v.getAttribute('poster'), 'small')).filter(Boolean);
  const hasVideo = videos.length > 0 || !!art.querySelector('a[href*="/video/"], video');
  return { photos: [...new Set(photos)], videos: [...new Set(videos)], hasVideo };
};
const bodyText = e => clean(e && e.innerText).replace(/\s*(show more|mostrar más)$/i, '…');
const readTweet = art => {
  const link = Array.from(art.querySelectorAll('a[href*="/status/"]')).find(statusOf);
  if (!link) return null; // ads and placeholders have no permalink
  const [, handle, id] = statusOf(link);
  let texts = Array.from(art.querySelectorAll('[lang][dir="auto"], [data-testid="tweetText"]'));
  if (!texts.length) // translated text carries no lang attribute
    texts = Array.from(art.querySelectorAll('div[dir="auto"]')).filter(e => !e.closest('a, button'));
  const card = art.querySelector('a[href^="https://t.co/"] [dir="auto"]');
  const nameEl = Array.from(art.querySelectorAll('a[href] [dir="auto"]'))
    .find(e => e.closest('a').getAttribute('href').toLowerCase() === '/' + handle.toLowerCase());
  return {
    id, handle,
    name: clean(nameEl && nameEl.innerText),
    text: bodyText(texts[0]),
    quoted: bodyText(texts[1]),
    card: clean(card && card.innerText),
    media: mediaOf(art),
    replies: count(art, 'reply'), reposts: count(art, 'retweet'), likes: count(art, 'like')
  };
};
const articles = () =>
  Array.from(root.querySelectorAll('article')).filter(a => !a.parentElement.closest('article'));
const readTweets = () => articles().map(readTweet).filter(Boolean);
const readNotifications = () => articles().map(a => {
  const t = readTweet(a);
  // A tweet has a reply button; "X liked your post" entries do not.
  if (t && a.querySelector('[data-engagement-action="reply"]')) return t;
  const text = clean(a.innerText).replace(/\s*\n\s*/g, ' ');
  const row = a.closest('[data-href]');
  return text ? { id: text, summary: text, url: row && new URL(row.dataset.href, location.origin).href } : null;
}).filter(Boolean);
const readTrends = () => {
  const old = Array.from(root.querySelectorAll('[data-testid="trend"]'));
  if (old.length) return old.map(e => ({ id: clean(e.innerText), lines: clean(e.innerText).split('\n') }));
  return Array.from(root.querySelectorAll('a[href*="/search?q="]')).map(a => {
    const name = (new URL(a.href).searchParams.get('q') || '').replace(/^"(.*)"$/, '$1');
    let box = a; // widen to the row, but never so far that it holds another trend
    while (box.parentElement && box.parentElement !== root &&
           box.parentElement.querySelectorAll('a[href*="/search?q="]').length === 1) box = box.parentElement;
    return { id: name, name, lines: clean(box.innerText).split('\n').map(s => s.trim()).filter(Boolean) };
  });
};
// "in" = logged in, "out" = login wall, null = still loading
const session = () => {
  if (/\/(onboarding|login)(\/|$|\?)/.test(location.pathname)) return 'out';
  if (document.querySelector('[data-testid="SideNav_AccountSwitcher_Button"], [data-testid="AppTabBar_Profile_Link"],'
    + 'nav a[aria-label="Profile"], nav a[aria-label="Perfil"],'
    + 'button[aria-label="Account menu"], button[aria-label="Menú de la cuenta"]')) return 'in';
  if (Array.from(document.querySelectorAll('a, button'))
    .some(e => /^(log in|sign up|iniciar sesión|regístrate)$/i.test((e.innerText || '').trim()))) return 'out';
  return null;
};
// Screen name of the logged-in account, from the nav's profile link.
const myHandle = () => {
  const a = document.querySelector('[data-testid="AppTabBar_Profile_Link"],'
    + 'nav a[aria-label="Profile"], nav a[aria-label="Perfil"]');
  const m = a && new URL(a.href).pathname.match(/^\/(\w{1,15})$/);
  return m ? m[1] : null;
};
// The profile header button. Buttons after the tab list belong to suggestions.
const followButton = () => {
  const tabs = root.querySelector('[role="tablist"]');
  return Array.from(root.querySelectorAll('button')).find(b =>
    /^(follow|follow back|following|requested|pending|seguir|seguir también|siguiendo|pendiente)$/i.test((b.innerText || '').trim())
    && !b.closest('[inert]')
    && (!tabs || (b.compareDocumentPosition(tabs) & Node.DOCUMENT_POSITION_FOLLOWING)));
};
const followState = () => {
  const b = followButton();
  if (!b) return null;
  return /^(follow|follow back|seguir|seguir también)$/i.test(b.innerText.trim()) ? 'not-following' : 'following';
};
