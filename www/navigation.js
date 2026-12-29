(() => {
  const workspace = document.getElementById("workspace");
  const sidebar = document.getElementById("workspace_sidebar");
  const toggle = document.getElementById("sidebar_toggle");
  const mobile = window.matchMedia("(max-width: 767px)");
  let desktopExpanded = true;
  let mobileExpanded = false;
  let focusOnNavigation = false;

  function updateSidebar() {
    const expanded = mobile.matches ? mobileExpanded : desktopExpanded;
    workspace.classList.toggle("sidebar-closed", !expanded);
    sidebar.inert = !expanded;
    toggle.setAttribute("aria-expanded", String(expanded));
    toggle.setAttribute("aria-label", expanded ? "Collapse sidebar" : "Expand sidebar");
  }

  function closeMobileSidebar() {
    mobileExpanded = false;
    updateSidebar();
  }

  toggle.addEventListener("click", () => {
    if (mobile.matches) {
      mobileExpanded = !mobileExpanded;
    } else {
      desktopExpanded = !desktopExpanded;
    }
    updateSidebar();
  });

  mobile.addEventListener("change", () => {
    closeMobileSidebar();
    if (sidebar.contains(document.activeElement) && sidebar.inert) toggle.focus();
  });

  document.addEventListener("keydown", (event) => {
    if (event.key === "Escape" && mobile.matches && mobileExpanded) {
      closeMobileSidebar();
      toggle.focus();
    }
  });

  document.addEventListener("click", (event) => {
    const link = event.target.closest("button[data-route]");
    if (!link || !window.Shiny?.initializedPromise) return;
    if (mobile.matches) closeMobileSidebar();
    if (link.getAttribute("aria-current") === "page") {
      if (mobile.matches) toggle.focus();
      return;
    }
    focusOnNavigation = true;
    Shiny.initializedPromise.then(() => {
      Shiny.setInputValue("navigate", link.dataset.route, { priority: "event" });
    });
  });

  $(document).on("shiny:inputchanged", (event) => {
    if (event.name !== "page") return;
    const route = String(event.value || "");
    const moduleId = route.split("__")[0];
    const host = document.querySelector(`[data-analysis-host="${CSS.escape(route)}"]`);
    const panel = document.querySelector(`[data-analysis-workspace="${CSS.escape(moduleId)}"]`);
    if (host && panel && panel.parentElement !== host) {
      host.appendChild(panel);
      $(window).trigger("resize");
    }
    sidebar.querySelectorAll(".side-group").forEach((group) => group.classList.remove("active-group"));
    sidebar.querySelectorAll("button[data-route]").forEach((link) => {
      const selected = link.dataset.route === event.value;
      if (selected) {
        link.setAttribute("aria-current", "page");
        const group = link.closest("details");
        if (group) {
          group.open = true;
          group.classList.add("active-group");
        }
      } else {
        link.removeAttribute("aria-current");
      }
    });
    if (focusOnNavigation) {
      focusOnNavigation = false;
      requestAnimationFrame(() => {
        const heading = document.querySelector("#workspace_content .tab-pane.active h1");
        if (heading) heading.focus({ preventScroll: true });
        window.scrollTo(0, 0);
      });
    }
  });

  $(document).one("shiny:connected", () => {
    Shiny.addCustomMessageHandler("reset-dataset-file", (id) => {
      const file = document.getElementById(id);
      if (!file) return;
      file.value = "";
      const label = file.closest(".input-group")?.querySelector("input[type=text]");
      if (label) label.value = "";
      const progress = document.getElementById(id + "_progress");
      if (progress) progress.style.visibility = "hidden";
    });
  });

  updateSidebar();
})();
