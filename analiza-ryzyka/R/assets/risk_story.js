// Historia na otwarcie wykładu (risk_story() w R/risk_story.R): przełączanie kadrów.
// Obsługa delegowana: działa także dla treści wstawionej do strony później.
(function () {
  if (window.__riskStory) return;
  window.__riskStory = true;

  document.addEventListener('click', function (event) {
    var button = event.target.closest && event.target.closest('.risk-story [data-story-step]');
    if (!button || button.disabled) return;
    var story = button.closest('.risk-story');
    var frames = Array.from(story.querySelectorAll('.risk-story-frame'));
    var current = frames.findIndex(function (frame) { return !frame.hidden; });
    var next = Math.max(0, Math.min(frames.length - 1, current + Number(button.getAttribute('data-story-step'))));
    frames.forEach(function (frame, i) { frame.hidden = i !== next; });
    story.querySelector('[data-story-step="-1"]').disabled = next === 0;
    story.querySelector('[data-story-step="1"]').disabled = next === frames.length - 1;
  });
})();
