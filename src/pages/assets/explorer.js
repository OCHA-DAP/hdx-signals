// Front page of the seasonal rainfall forecast site. The data of every issuance
// is embedded in the page by `src/pages/explorer.R`; this script shows the
// issuance picked in the first menu on the map and in the list, and opens the
// page of a location when it is picked in the second menu or on the map.
(function () {
  "use strict";

  var svgNamespace = "http://www.w3.org/2000/svg";
  var data = JSON.parse(document.getElementById("explorer-data").textContent);
  var issuanceMenu = document.getElementById("explorer-issuance");
  var locationMenu = document.getElementById("explorer-location");
  var list = document.getElementById("explorer-list");
  var countries = document.querySelectorAll(".explorer-map [data-iso3]");

  function option(value, label) {
    var element = document.createElement("option");
    element.value = value;
    element.textContent = label;
    return element;
  }

  // a country with a signal is wrapped in a link to its page, so it can be
  // clicked and reached with the keyboard; the link is removed otherwise
  function setLink(shape, location) {
    var parent = shape.parentNode;
    var linked = parent.tagName.toLowerCase() === "a";
    if (!location) {
      if (linked) {
        parent.parentNode.replaceChild(shape, parent);
      }
      return;
    }
    var link = parent;
    if (!linked) {
      link = document.createElementNS(svgNamespace, "a");
      parent.replaceChild(link, shape);
      link.appendChild(shape);
    }
    link.setAttribute("href", location.url);
    link.setAttribute("aria-label", location.name + ": " + location.headline);
  }

  // shown before the first signals are approved: map without signals
  var noIssuance = { id: "", label: "", locations: [] };

  function show(issuanceId) {
    var issuance = data.issuances.filter(function (item) {
      return item.id === issuanceId;
    })[0] || data.issuances[0] || noIssuance;
    var byIso3 = {};
    issuance.locations.forEach(function (location) {
      byIso3[location.iso3] = location;
    });

    issuanceMenu.value = issuance.id;

    countries.forEach(function (shape) {
      var iso3 = shape.getAttribute("data-iso3");
      var location = byIso3[iso3];
      var monitored = data.monitored.indexOf(iso3) !== -1;
      var status = monitored ? "no signal" : "not monitored";
      shape.setAttribute(
        "fill",
        location ? location.fill : monitored ? data.fills.noSignal : data.fills.notMonitored
      );
      shape.querySelector("title").textContent =
        shape.getAttribute("data-name") + ": " + (location ? location.headline : status);
      setLink(shape, location);
    });

    locationMenu.textContent = "";
    locationMenu.appendChild(option("", "Select a location (" + issuance.locations.length + ")"));
    list.textContent = "";
    issuance.locations.forEach(function (location) {
      locationMenu.appendChild(option(location.url, location.name));

      var item = document.createElement("li");
      var paragraph = document.createElement("p");
      var link = document.createElement("a");
      link.href = location.url;
      link.textContent = location.name;
      paragraph.appendChild(link);
      paragraph.appendChild(document.createTextNode(": " + location.headline));
      item.appendChild(paragraph);
      list.appendChild(item);
    });

    document.getElementById("explorer-heading").textContent =
      issuance === noIssuance
        ? "No signals published yet"
        : "Signals of the " + issuance.label + " forecast";
    if (issuance === noIssuance) {
      return;
    }
    // browsers refuse this for a page opened from a local file; the page works
    // the same, only the address does not follow the menu
    try {
      history.replaceState(null, "", "?issuance=" + issuance.id);
    } catch (error) {
      console.info("Address not updated: " + error.message);
    }
  }

  data.issuances.forEach(function (issuance) {
    issuanceMenu.appendChild(option(issuance.id, issuance.label));
  });
  issuanceMenu.addEventListener("change", function () {
    show(issuanceMenu.value);
  });
  locationMenu.addEventListener("change", function () {
    if (locationMenu.value) {
      window.location.href = locationMenu.value;
    }
  });
  // the menu keeps its choice when coming back with the browser's back button
  window.addEventListener("pageshow", function () {
    locationMenu.value = "";
  });

  show(new URLSearchParams(window.location.search).get("issuance"));
})();
