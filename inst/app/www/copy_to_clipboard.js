// "Copy code" (Code tab): the server sends the text as a custom
// message and this handler copies it client-side, so it lands on the
// machine the browser runs on. navigator.clipboard needs a secure
// context (the local app runs on localhost); the textarea +
// execCommand fallback covers everything else. The button flashes
// "Copied!" for a moment -- a pure DOM swap, no server round trip.
Shiny.addCustomMessageHandler("stCopyToClipboard", function (msg) {
  var text = msg && msg.text != null ? String(msg.text) : "";
  var btn = msg && msg.btn ? document.getElementById(msg.btn) : null;
  var flash = function () {
    if (!btn || btn.getAttribute("data-st-flashing")) {
      return;
    }
    btn.setAttribute("data-st-flashing", "1");
    var orig = btn.innerHTML;
    btn.innerHTML = "Copied!";
    setTimeout(function () {
      btn.innerHTML = orig;
      btn.removeAttribute("data-st-flashing");
    }, 1500);
  };
  var fallback = function () {
    var ta = document.createElement("textarea");
    ta.value = text;
    ta.setAttribute("readonly", "");
    ta.style.position = "fixed";
    ta.style.opacity = "0";
    document.body.appendChild(ta);
    ta.select();
    try {
      document.execCommand("copy");
    } catch (e) {
      // clipboard unavailable everywhere: nothing else to do, the
      // flash still shows the attempt
    }
    document.body.removeChild(ta);
    flash();
  };
  if (navigator.clipboard && window.isSecureContext) {
    navigator.clipboard.writeText(text).then(flash, fallback);
  } else {
    fallback();
  }
});
