// Historia na otwarcie wykładu (lc_story() w shared/lc_story.R): przełączanie kadrów.
// Obsługa delegowana: działa także dla treści wstawionej do strony później.
(function () {
  if (window.__lcStory) return;
  window.__lcStory = true;

  document.addEventListener('click', function (event) {
    var button = event.target.closest && event.target.closest('.lc-story [data-story-step]');
    if (!button || button.disabled) return;
    var story = button.closest('.lc-story');
    var frames = Array.from(story.querySelectorAll('.lc-story-frame'));
    var current = frames.findIndex(function (frame) { return !frame.hidden; });
    var next = Math.max(0, Math.min(frames.length - 1, current + Number(button.getAttribute('data-story-step'))));
    frames.forEach(function (frame, i) { frame.hidden = i !== next; });
    story.querySelector('[data-story-step="-1"]').disabled = next === 0;
    story.querySelector('[data-story-step="1"]').disabled = next === frames.length - 1;
  });
})();
