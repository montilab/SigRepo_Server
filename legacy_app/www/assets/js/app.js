/*
  Enter submits the sign-in form, and the eye icons beside the password
  fields (sign-in, register, change password) show or hide what was typed.
*/

function login_keypress(e){
  if(e.which === 13){
    e.preventDefault();
    // Shiny's text bindings send keystrokes after a short debounce, so the
    // server could still be holding the last characters typed when the click
    // arrives. Send both fields first; they and the click travel in order.
    Shiny.setInputValue("username", document.getElementById("username").value);
    Shiny.setInputValue("password", document.getElementById("password").value);
    document.getElementById("sign_in_btn").click();
  }
}

function toggle_password(){
  const passwordField = document.getElementById('password');
  const passwordFieldType = passwordField.getAttribute('type');
  if(passwordFieldType === 'password'){
    passwordField.setAttribute('type', 'text');
  }else{
    passwordField.setAttribute('type', 'password');
  }
}

function toggle_change_password(){
  const passwordField = document.getElementById('new_profile_password');
  const passwordFieldType = passwordField.getAttribute('type');
  if(passwordFieldType === 'password'){
    passwordField.setAttribute('type', 'text');
  }else{
    passwordField.setAttribute('type', 'password');
  }
}

function toggle_register_password(){
  const passwordField = document.getElementById('register_password');
  const passwordFieldType = passwordField.getAttribute('type');
  if(passwordFieldType === 'password'){
    passwordField.setAttribute('type', 'text');
  }else{
    passwordField.setAttribute('type', 'password');
  }
}

/*
  Staying signed in across tabs and reloads, and the signature page.

  Every browser tab is its own Shiny session. On sign-in the server issues a
  random token (utils/session_store.R) and sends it here; it is kept in
  localStorage, which all tabs of this site share, and a connecting tab hands
  it back as input$session_token to be signed in without the form. Only the
  token is stored: never the username or the password.
*/
(function () {
  var TOKEN_KEY = "sigrepo_session_token";
  var root = document.documentElement;

  function storedToken() {
    try { return window.localStorage.getItem(TOKEN_KEY); } catch (e) { return null; }
  }

  function doneRestoring() {
    root.classList.remove("sr-restoring");
  }

  // An address that names a signature shows the signature page, not the tabs.
  if (/[?&]signature=/.test(window.location.search)) {
    root.classList.add("sr-popout");
  }

  // Keep the sign-in form out of sight while the server checks the token, so
  // a signed-in user never sees it flash. The server always answers; the
  // timer is for a connection that never comes up.
  if (storedToken()) {
    root.classList.add("sr-restoring");
    window.setTimeout(doneRestoring, 15000);
  }

  $(document).on("shiny:connected", function () {
    var token = storedToken();
    if (token) {
      Shiny.setInputValue("session_token", token, {priority: "event"});
    }
  });

  $(document).on("shiny:disconnected", doneRestoring);

  // A token to keep, or null to forget the one held.
  Shiny.addCustomMessageHandler("sigrepo-session", function (message) {
    try {
      if (message.token) {
        window.localStorage.setItem(TOKEN_KEY, message.token);
      } else {
        window.localStorage.removeItem(TOKEN_KEY);
      }
    } catch (e) { /* storage unavailable: this tab still works, others sign in by the form */ }
    doneRestoring();
  });

  Shiny.addCustomMessageHandler("sigrepo-title", function (title) {
    document.title = title;
  });

  // Another tab signed out, or signed in while this one shows the form:
  // reload to follow it. The storage event fires only in the other tabs.
  window.addEventListener("storage", function (e) {
    if (e.key !== TOKEN_KEY) { return; }
    var login = document.getElementById("login-wrapper");
    var showingForm = login && login.offsetHeight > 0;
    if (!e.newValue || showingForm) {
      window.location.reload();
    }
  });
})();

/*
  The signature page's hashkey pill copies the hashkey when clicked and says
  so for a moment.
*/
function copy_hashkey(button){
  var hashkey = button.getAttribute("data-hashkey");
  var label = button.querySelector("span");
  if (!navigator.clipboard || !label) { return; }
  navigator.clipboard.writeText(hashkey).then(function () {
    label.textContent = "Copied";
    window.setTimeout(function () { label.textContent = hashkey; }, 1200);
  });
}
