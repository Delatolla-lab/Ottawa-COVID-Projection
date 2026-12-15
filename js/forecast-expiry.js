
document.addEventListener("DOMContentLoaded", function () {

  const warning = document.getElementById(
    "forecast-expiry-warning"
  );

  if (!warning) return;

  const expiry = warning.dataset.expiry;

  if (!expiry) return;

  function checkForecastExpiry() {

    const parts = new Intl.DateTimeFormat("en-CA", {
      timeZone: "America/Toronto",
      year: "numeric",
      month: "2-digit",
      day: "2-digit"
    }).formatToParts(new Date());

    const dateParts = Object.fromEntries(
      parts.map(part => [part.type, part.value])
    );

    const today =
      `${dateParts.year}-${dateParts.month}-${dateParts.day}`;

    warning.style.display =
      today > expiry ? "block" : "none";

  }

  checkForecastExpiry();

  // Recheck every minute while the page remains open.
  setInterval(checkForecastExpiry, 60000);

});
