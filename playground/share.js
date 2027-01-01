"use strict";

// Keep source, input and position together while optional commands or
// checksums are being prepared. A new view supersedes any pending copy.
const ShareView = (() => {
  let generation = 0;
  function open(snapshot) {
    const links = PlaygroundLinks, commands = PlaygroundCommands;
    const {target, trace, source, file, local, linkSample} = snapshot;
    const dialog = $("share"), status = $("copyStatus"), include = $("includeSource");
    const json = $("commandJson"), url = $("viewUrl"), command = $("viewCommand");
    const hasInput = target.input !== undefined || !!target.inputs?.length;
    const version = revision;
    const current = ticket => dialog.open && version === revision && generation === ticket;
    $("shareSummary").textContent = commands.describe(target, trace);
    $("replayScope").textContent = (hasInput ? "Includes grammar and input." : "Includes the grammar.") +
      " Drop the file into the Playground to reopen this view.";
    include.checked = json.checked = false;
    command.value = "";
    let plan;

    function showFile(needed, cli) {
      $("grammarCopy").hidden = !needed;
      $("grammarScope").textContent = needed ? (cli ?
        "Run in the folder containing " + file + ". Update the name if your browser renamed it." :
        "Send " + file + " with the link. The name and contents must match.") : "";
    }

    function switchMode(cli) {
      status.textContent = "";
      $("linkMode").setAttribute("aria-pressed", !cli);
      $("commandMode").setAttribute("aria-pressed", cli);
      $("linkOptions").hidden = cli;
      $("commandOptions").hidden = !cli;
      const ticket = ++generation;
      if (cli) showCommand(ticket);
      else showLink(ticket);
    }

    async function showLink(ticket) {
      const embedded = include.checked;
      $("copyLink").disabled = true;
      url.value = "";
      showFile(!embedded && !linkSample && !local, false);
      $("linkScope").textContent = embedded ? "This URL contains the entire grammar." :
        linkSample ? "Uses the bundled example. The grammar stays out of the URL." :
        local ? "Requires the same cached CLI document and revision." :
        "The link checks a separate grammar file. Edits stay out of the URL.";
      $("sharePrivacy").textContent =
        (location.protocol === "file:" ? "This local URL reveals a file path. Use a replay file on another device. " : "") +
        (target.op === "profile" ? "The URL can include profile inputs, weights and the edit scope. Local choices stay private." :
          hasInput ? "The URL includes the input and can appear in browser history." :
          "The URL can appear in browser history.");
      try {
        const origin = embedded ? {source} : linkSample ? {sample:linkSample} : local ?
          {document:document.body.dataset.revision} : {file, check:await links.checksum(source)};
        if (!current(ticket)) return;
        const base = new URL(location.href);
        base.search = "";
        base.hash = links.encode(target, origin);
        url.value = base.href;
        $("copyLink").disabled = false;
      } catch (error) {
        if (current(ticket)) status.textContent = error.message;
      }
    }

    async function showCommand(ticket) {
      const scope = $("commandScope");
      let pending;
      $("copyCommand").disabled = true;
      if (!plan) $("asJson").hidden = true;
      showFile(false);
      command.value = "";
      scope.textContent = "Preparing the command…";
      $("sharePrivacy").textContent = hasInput ? "Bash may save this command and input in shell history." :
        "Bash may save this command in shell history.";
      try {
        plan ??= commands.prepare(snapshot, engine(), links, ReplayDiff);
        pending = plan;
        const result = await pending;
        if (!current(ticket)) return;
        $("asJson").hidden = !result.json;
        command.value = json.checked && result.json ? result.json : result.command;
        scope.textContent = json.checked && result.json ?
          "Print the full JSON report without jumping to a position." +
          (hasInput ? " Recovery and Rust actions are off." : "") : result.notes;
        showFile(!!result.file, true);
        $("copyCommand").disabled = false;
      } catch (error) {
        if (pending === plan) plan = null;
        if (!current(ticket)) return;
        scope.textContent = error.message;
      }
    }

    async function copy(field, label) {
      const ticket = generation;
      try {
        await navigator.clipboard.writeText(field.value);
        if (current(ticket)) status.textContent = "Copied " + label + ".";
      } catch {
        if (!current(ticket)) return;
        field.focus();
        field.select();
        status.textContent = "Copy the selected " + label + ".";
      }
    }

    $("linkMode").onclick = include.onchange = () => switchMode(false);
    $("commandMode").onclick = json.onchange = () => switchMode(true);
    $("saveReplay").onclick = () => {
      try {
        downloadGrammar(links.replayFile(target, source), file.replace(/(?:\.replay)?\.rustylr$/i, ".replay.rustylr"));
      } catch (error) { status.textContent = error.message; }
    };
    $("downloadSource").onclick = () => downloadGrammar(source, file);
    $("copyLink").onclick = () => copy(url, "link");
    $("copyCommand").onclick = () => copy(command, "command");
    dialog.showModal();
    switchMode(false);
    dialog.scrollTop = 0;
  }
  return {open};
})();
