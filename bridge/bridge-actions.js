// The reads this site shares with other agent sites, through its action bridge.
// The build names this file in bridge/agent-manifest.json. When another site's assistant
// calls the portfolio network, the bridge loads this module in a hidden frame on this
// site's origin, which has no page. So it loads the site's data itself and never the page
// script. Only the names in the manifest's "actions.agentTools" reach a partner's agents.
import "../assets/data.js";
import "../assets/i18n.js";
import { Portfolio } from "../assets/portfolio.js";
import { ActionDefinitions } from "../action-definitions.js";

/**
 * Shares the portfolio's public reads with the sites that call its network. They return
 * only what the public page shows, with no email address. Nothing here writes, and
 * nothing can see a visitor's page.
 */
class BridgeActions {
  /**
   * Every site on the web: these reads return only what the public page shows.
   */
  static EVERY_SITE = ["*"];

  /**
   * Register the shared reads.
   *
   * :param actions: The runtime registry facade with a register(definition) method.
   */
  static registerActions(actions) {
    const reads = [
      ActionDefinitions.getProfile(BridgeActions.profile),
      ActionDefinitions.listProjects(BridgeActions.listProjects),
      ActionDefinitions.getProject(BridgeActions.getProject),
    ];
    for (const definition of reads) {
      actions.register({ ...definition, availability: "bridge", callerOrigins: BridgeActions.EVERY_SITE });
    }
  }

  /**
   * :return: The profile, without the email address the page assembles for its visitors.
   */
  static profile() {
    return Portfolio.profile(false);
  }

  /**
   * :param args: The validated filters.
   * :return: The matching projects.
   */
  static listProjects(args) {
    return Portfolio.listProjects(args);
  }

  /**
   * :param args: The validated arguments with id.
   * :return: The project, or {ok: false, reason}.
   */
  static getProject(args) {
    return Portfolio.getProject(args.id);
  }
}

// The bridge calls the module's registerActions export.
export const registerActions = BridgeActions.registerActions;
