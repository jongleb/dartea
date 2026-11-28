import * as Dartea_browser from "./Dartea_browser.mjs";
import * as Basics from "./Basics.mjs";
import * as Task from "./Task.mjs";
const url = href => Task.perform(Basics.never, Dartea_browser.$$File$downloadUrl(href));
const string = (name, mime, content) => Task.perform(Basics.never, Dartea_browser.$$File$download(name, mime, content));
const bytes = (name$1, mime$1, content$1) => Task.perform(Basics.never, Dartea_browser.$$File$download(name$1, mime$1, Dartea_browser.$$File$makeBytesSafeForInternetExplorer(content$1)));
export { bytes, string, url };
