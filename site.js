// Mounts the assistant inside the existing page. Load it with:
//   <script type="module" src="site.js"></script>
// The page needs the mount markup from assistant-section.html.
// reviewDetails() below uses the page's own read-only email check. Import the page script
// by the URL index.html loads it from, so both share one page.
import { App } from "./assets/app.js";
import { ConnectedLabel, FreeModelFallback, ModelPicker, ModelSwitch, PacketwraithProvider, SettingsLayout } from "./assets/ai-providers.js";
import { EncryptedKeyVault } from "./assets/key-vault.js";
import { ProviderConnect } from "./assets/llm-connect.js";

/**
 * Boots the browser runtime in the page's assistant section.
 *
 * It points the runtime at this folder, so the manifest, network and actions load from
 * the same place as the page. Before each irreversible action, it shows its own
 * confirmation dialog, written for the visitor.
 */
export class AssistantMount {
  /**
   * The first chat message once the visitor has a key: what the assistant can do here.
   */
  static GREETING = "Hi! I can tell you about Alexandre's projects, experience, hackathons and skills, show matching projects on the page, and open a message to him in your email app.";

  /**
   * The first chat message before the visitor has connected an LLM provider via OIDC.
   */
  static DISCONNECTED_GREETING = "Hi — ask me about Alexandre's Rust & AI projects, hackathons, or Tokyo engineering experience. Pick a prompt on the left or connect an LLM provider above via OIDC to start.";

  /**
   * The confirmation dialog's words for each irreversible action. Name each button after
   * what it does, so that "Cancel" never has two meanings. With no irreversible action,
   * leave this empty.
   */
  static DIALOGS = {
    "draft_email": {
      title: "Open this email in your email app?",
      sentence: "Your email app opens with this message to Alexandre Krispin. Nothing is sent until you press Send there.",
      confirm: "Open in my email app",
      decline: "Don't open it",
    },
  };

  /**
   * Boot the runtime and report the result in the status line.
   *
   * :return: The runtime engine, or null when boot failed.
   */
  static async start() {
    const status = document.querySelector("#assistant-status");
    const siteBase = new URL("./", import.meta.url).href;
    try {
      // Encrypt stored BYOK / OIDC keys before the runtime reads localStorage / sessionStorage.
      await EncryptedKeyVault.install(window);
      // Finish a provider sign-in this page is coming back from (connect-llm-provider,
      // assets/llm-connect.js), before the runtime reads the saved setup. In the small
      // window a sign-in opened, this hands the reply back to the page and closes it.
      const signIn = await ProviderConnect.finish();
      if (signIn?.status === "relayed") {
        status.textContent = "You're signed in. You can close this window.";
        return null;
      }
      // Load the runtime here, so a missing or broken runtime is reported too.
      const { boot } = await import("./runtime/index.js");
      // Add this site's gateway before the runtime builds the settings panel
      // (assets/ai-providers.js), without editing the copied runtime.
      const { API_KEY_PROVIDERS } = await import("./runtime/ui.js");
      PacketwraithProvider.register(API_KEY_PROVIDERS);
      // A busy free OpenRouter model falls back to another free one instead of failing.
      FreeModelFallback.install(window);
      const booted = await boot("#agent-app", {
        originUrl: siteBase,
        sandboxWorkerUrl: new URL("runtime/sandbox-worker.js", siteBase).href,
      });
      const mount = document.querySelector("#agent-app");
      await EncryptedKeyVault.flush();
      // Visitors connect with connect-llm-provider's own panel, in place of the runtime's
      // Connect buttons. A saved or removed setup only changes storage, so the page
      // reloads, once the encrypted key is written, to start the chat with it.
      await ProviderConnect.mount(mount, {
        result: signIn,
        onSaved: async () => {
          await EncryptedKeyVault.flush();
          location.reload();
        },
      });
      // A model picked from the list is used from the next message, without Save and start.
      const byok = await import("./runtime/byok.js");
      const models = await import("./runtime/model.js");
      const { InUseLine } = await import("./runtime/in-use-line.js");
      EncryptedKeyVault.guardApply(mount, byok, models);
      const modelSwitch = new ModelSwitch(booted.engine, mount, {
        ...byok,
        normalizeModelName: models.normalizeModelName,
        effectiveModel: models.effectiveModel,
        InUseLine,
        API_KEY_PROVIDERS,
      });
      ModelPicker.mount(mount, window, modelSwitch.apply.bind(modelSwitch));
      SettingsLayout.arrange(mount);
      // The provider in use reads "Connected with ..." rather than "Connect with ...".
      const providerLabel = InUseLine.providerLabel(booted.engine.top?.llm?.baseUrl || "", API_KEY_PROVIDERS, false);
      const connectedProvider = ConnectedLabel.mark(mount, booted.engine, providerLabel);
      AssistantMount.engine = booted.engine;
      AssistantMount.defaultReview = booted.engine.onActionConfirm;
      booted.engine.onActionConfirm = AssistantMount.review;
      AssistantMount.defaultConsent = booted.engine.onConsent;
      booted.engine.onConsent = AssistantMount.consent;
      AssistantMount.bindPromptStarters();
      const needsKey = AssistantMount.needsKey(booted.engine);
      status.textContent = needsKey
        ? "Connect an LLM provider via OIDC to start chatting."
        : "Assistant connected to this page.";
      if (!needsKey) {
        AssistantMount.greet();
      }
      // Say what a sign-in this page came back from came to (the panel shows it too).
      const signInText = ProviderConnect.describe(signIn);
      if (signInText) status.textContent = signInText;
      SettingsLayout.decorateOidc(mount, {
        connected: !needsKey,
        provider: connectedProvider || providerLabel,
        onDisconnect: () => {
          EncryptedKeyVault.clear(window);
          location.reload();
        },
      });
      return booted.engine;
    } catch (error) {
      // The page must keep working without the assistant.
      status.textContent = "The assistant could not load. You can still use the page directly.";
      console.error("Assistant startup failed", error);
      return null;
    }
  }

  /**
   * Tell whether the chat needs the visitor's key before it can answer. This is the same
   * test as the runtime's "API key required" badge in runtime/ui.js.
   *
   * :param engine: The runtime's engine.
   * :return: True when the site uses a real model, does not pay for it, and has no key.
   */
  static needsKey(engine) {
    return !engine.mockLLM
      && !engine.publisherFundedLLM
      && (!engine.byokKey || engine.byokKey === "demo");
  }

  /**
   * Wire the prompt starter buttons next to the assistant to populate the chat input
   * and send when the Send button is enabled.
   */
  static bindPromptStarters() {
    const buttons = document.querySelectorAll(".prompt-starter");
    for (const btn of buttons) {
      btn.addEventListener("click", () => {
        const prompt = btn.dataset.prompt || "";
        if (!prompt) return;
        const input = document.querySelector("#ns-input");
        if (!input) return;
        input.value = prompt;
        input.dispatchEvent(new Event("input", { bubbles: true }));
        input.focus();
        const send = document.querySelector("#ns-send");
        if (send && !send.disabled && AssistantMount.engine && !AssistantMount.needsKey(AssistantMount.engine)) {
          send.click();
        }
      });
    }
  }

  /**
   * Replace the runtime's general first chat message with GREETING. "New chat" keeps the
   * first message, so the greeting stays for the whole visit.
   */
  static greet() {
    const first = document.querySelector("#ns-msgs .ns-msg.bot");
    if (first) {
      first.textContent = AssistantMount.GREETING;
    }
  }

  /**
   * Ask the visitor to confirm actions before they run. One of this page's actions listed
   * in DIALOGS gets this page's dialog. Anything else, such as a partner site's action,
   * gets the runtime's own dialog.
   *
   * :param items: The actions waiting for confirmation, each with action, origin, effect
   *   and arguments.
   * :return: True when the visitor confirms.
   * :raises Error: The site's reason, when its own check refuses the action, or when a
   *   chat form bundles one of this page's DIALOGS actions with other actions.
   */
  static async review(items) {
    let confirmed = false;
    const pageOrigin = new URL(document.URL).origin;
    // This page's dialog shows one action with its details and runs the site's own check.
    // A chat form that bundles such an action with others would skip both, so nothing
    // runs.
    if (items.length > 1) {
      for (const item of items) {
        if (item.origin === pageOrigin && Object.hasOwn(AssistantMount.DIALOGS, item.action)) {
          throw new Error(`Nothing ran. "${AssistantMount.DIALOGS[item.action].confirm}" needs its own confirmation, so ask the assistant to do that on its own.`);
        }
      }
    }
    // A partner's action can have the same name as one of this page's. It gets the
    // runtime's dialog, which names the partner's origin, and this page's check never runs.
    const own = items.length === 1 && items[0].origin === pageOrigin;
    if (own && Object.hasOwn(AssistantMount.DIALOGS, items[0].action)) {
      const content = AssistantMount.dialogContent(items[0]);
      if (content.refusal) {
        // A dialog would offer a button that cannot work. The runtime runs nothing
        // and gives the agent this reason as an "Error from tool" message.
        throw new Error(content.refusal);
      }
      confirmed = await new Promise(AssistantMount.openDialog.bind(null, content));
    } else {
      confirmed = await AssistantMount.defaultReview(items);
    }
    AssistantMount.keepFocusInChat();
    return confirmed;
  }

  /**
   * Ask the visitor, with the runtime's consent card, whether to contact a partner site.
   * Focus the card while it waits, then put focus back in the chat.
   *
   * :param info: What the card shows, such as the partner's label and host and the request.
   * :return: The card's answer, unchanged: "allow", "always" or "decline". The runtime
   *   allows the call when this returns nothing.
   */
  static async consent(info) {
    // defaultConsent() adds the card at once. The card has no role, and the stylesheet
    // hides the status line while it waits, so name the card and focus its title.
    const answer = AssistantMount.defaultConsent(info);
    AssistantMount.focusConsentCard();
    const decision = await answer;
    // Answering the card removes its buttons, so focus may fall to the page body.
    AssistantMount.keepFocusInChat();
    return decision;
  }

  /**
   * Name the newest consent card after its title, for screen readers. Move focus to that
   * title when focus is in the chat or on the page body, not from the page's own form.
   */
  static focusConsentCard() {
    const cards = document.querySelectorAll("#ns-msgs .ns-consent");
    const card = cards[cards.length - 1];
    const title = card ? card.querySelector(".ns-consent-title") : null;
    if (!title) {
      return;
    }
    card.setAttribute("role", "group");
    card.setAttribute("aria-label", title.textContent);
    // A visitor typing in the page's own form keeps focus, and their keystrokes.
    const active = document.activeElement;
    if (active && active !== document.body && !active.closest("#agent-app")) {
      return;
    }
    // tabIndex -1 lets the title take focus. Enter cannot activate a title, so a stray
    // Enter answers nothing.
    title.tabIndex = -1;
    title.focus();
  }

  /**
   * Work out what the dialog says for one action: its words from DIALOGS, the readable
   * details and the exact call. This is plain data, so tests can check it.
   *
   * :param item: An action waiting for confirmation, with action, origin, effect and
   *   arguments.
   * :return: The title, sentence, button labels, details, exact call text and the
   *   site's refusal, if any.
   */
  static dialogContent(item) {
    let details = {};
    try {
      details = AssistantMount.reviewDetails(item.action, item.arguments) || {};
    } catch (error) {
      // The dialog then opens the exact call, and the visitor decides.
      console.error("Could not add details to the confirmation dialog", error);
    }
    return {
      ...AssistantMount.DIALOGS[item.action],
      details: details,
      refusal: details.refusal,
      exact: `${item.action} on ${item.origin} (${item.effect})\n${JSON.stringify(item.arguments, null, 2)}`,
    };
  }

  /**
   * Give the readable details of one irreversible action, such as items, total, name,
   * email and what undoing it would cost, from the page's own read-only operations, so
   * no rule is copied here. When the operation's own check refuses the call, return
   * {refusal: reason}, and review() opens no dialog.
   *
   * :param action: The action name.
   * :param args: The action's arguments.
   * :return: Details by label, {refusal: reason}, or {} when the action has none.
   */
  static reviewDetails(action, args) {
    if (action === "draft_email") {
      const check = App.page.checkEmail(args);
      if (!check.ok) {
        return {refusal: check.reason};
      }
      return {
        "To": check.to,
        "Subject": check.subject,
        "Message": check.body,
      };
    }
    return {};
  }

  /**
   * Open the confirmation dialog: a question, a plain sentence, the readable details,
   * the exact call under "Technical details", and two buttons.
   *
   * :param content: What the dialog says, from dialogContent().
   * :param resolve: Receives true when the visitor confirms, and false otherwise.
   */
  static openDialog(content, resolve) {
    const dialog = document.createElement("dialog");
    dialog.className = "assistant-review";
    dialog.setAttribute("aria-labelledby", "assistant-review-title");
    const heading = document.createElement("h2");
    heading.id = "assistant-review-title";
    heading.textContent = content.title;
    // Start on the heading, which Enter cannot activate, so a stray Enter confirms nothing.
    heading.tabIndex = -1;
    heading.autofocus = true;
    const sentence = document.createElement("p");
    sentence.textContent = content.sentence;
    dialog.append(heading, sentence);
    const exact = document.createElement("details");
    const exactLabel = document.createElement("summary");
    exactLabel.textContent = "Technical details";
    const exactText = document.createElement("pre");
    exactText.textContent = content.exact;
    exact.append(exactLabel, exactText);
    const entries = Object.entries(content.details);
    if (entries.length) {
      const list = document.createElement("dl");
      for (const [label, value] of entries) {
        const term = document.createElement("dt");
        term.textContent = label;
        const description = document.createElement("dd");
        description.textContent = String(value);
        list.append(term, description);
      }
      dialog.append(list);
    } else {
      // Without readable details, open the exact call, so the visitor still sees it.
      exact.open = true;
    }
    const confirmButton = document.createElement("button");
    confirmButton.textContent = content.confirm;
    confirmButton.addEventListener("click", dialog.close.bind(dialog, "confirm"));
    const declineButton = document.createElement("button");
    declineButton.className = "assistant-decline";
    declineButton.textContent = content.decline;
    declineButton.addEventListener("click", dialog.close.bind(dialog, "decline"));
    // Escape also closes the dialog, without "confirm".
    dialog.addEventListener("close", AssistantMount.finishDialog.bind(null, dialog, resolve));
    dialog.append(exact, confirmButton, declineButton);
    document.body.append(dialog);
    dialog.showModal();
  }

  /**
   * Remove the closed dialog and report the visitor's choice.
   *
   * :param dialog: The dialog that just closed.
   * :param resolve: Receives true when the visitor pressed the confirm button.
   */
  static finishDialog(dialog, resolve) {
    dialog.remove();
    resolve(dialog.returnValue === "confirm");
  }

  /**
   * Put focus back in the chat input when a dialog or the consent card left it on the
   * page body. A chat form disables its controls when it is sent, so focus can fall to
   * the body, and the next Tab would start at the top of the page.
   */
  static keepFocusInChat() {
    if (document.activeElement === document.body || document.activeElement === null) {
      document.querySelector("#ns-input")?.focus();
    }
  }
}

// Boot only in a browser. Node tests import this file to check the dialog's words.
if (typeof window !== "undefined") {
  await AssistantMount.start();
}
