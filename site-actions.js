// Registers this website's operations with the agent runtime.
// agent-manifest.json loads this module through "actions.module". Only the names in
// "actions.agentTools" become model tools, called website_<name>.
// It imports the page script by the URL index.html loads it from, so the assistant and
// the page's own controls share one page and one set of rules.
import { App } from "./assets/app.js";
import { ActionDefinitions } from "./action-definitions.js";
import { GitHubActivity, LivePageReader } from "./assets/live-sources.js";

/**
 * Describes the site's operations as actions the agents can call.
 *
 * Each action wraps an operation of App.page, the same one the page's own controls use.
 * The runtime validates arguments against inputSchema before execute runs, and asks the
 * visitor to confirm the "irreversible" action first.
 */
class SiteActions {
  /**
   * Register every site action with the runtime.
   *
   * :param actions: The runtime registry facade with a register(definition) method.
   */
  static registerActions(actions) {
    actions.register(ActionDefinitions.getProfile(SiteActions.profile));
    actions.register(ActionDefinitions.listProjects(SiteActions.listProjects));
    actions.register(ActionDefinitions.getProject(SiteActions.getProject));
    actions.register(ActionDefinitions.showProjects(SiteActions.showProjects));
    actions.register(ActionDefinitions.getGithubActivity(SiteActions.githubActivity));
    actions.register(ActionDefinitions.readLivePage(SiteActions.readLivePage));
    actions.register(ActionDefinitions.draftEmail(SiteActions.draftEmail));
  }

  /**
   * :return: The profile, with what the page shows now.
   */
  static profile() {
    return App.page.profile();
  }

  /**
   * :param args: The validated filters.
   * :return: The matching projects.
   */
  static listProjects(args) {
    return App.page.listProjects(args);
  }

  /**
   * :param args: The validated arguments with id.
   * :return: The project, or {ok: false, reason}.
   */
  static getProject(args) {
    return App.page.getProject(args.id);
  }

  /**
   * :param args: The validated arguments with line and query.
   * :return: What the repository list shows now.
   */
  static showProjects(args) {
    return App.page.showProjects(args);
  }

  /**
   * :param args: The validated arguments with an optional repo.
   * :return: His GitHub numbers now, or {ok: false, reason}.
   */
  static githubActivity(args) {
    return GitHubActivity.read(args);
  }

  /**
   * :param args: The validated arguments with project.
   * :return: The live page's text, or {ok: false, reason}.
   */
  static readLivePage(args) {
    return LivePageReader.read(args);
  }

  /**
   * Open the visitor-confirmed draft through the same function as the page.
   *
   * :param args: The validated, visitor-confirmed arguments.
   * :return: The draft, or {ok: false, reason} when the site refuses it.
   */
  static draftEmail(args) {
    return App.page.draftEmail(args);
  }
}

// The runtime calls the module's registerActions export.
export const registerActions = SiteActions.registerActions;
