/* Copy the displayed paragraph during the user's click, preserving activation.
   Shiny removes the entire paragraph when its saved run becomes stale. */
$(function () {
  $(document).on('click', '.brief-copy', async function () {
    const button = this;
    const content = button.closest('.brief-summary').querySelector('.brief-content');
    const text = Array.from(content.children).map(function (element) {
      return element.tagName === 'UL'
        ? Array.from(element.children).map(item => '- ' + item.textContent).join('\n')
        : element.textContent;
    }).join('\n\n');
    let copied = false;
    try {
      if (navigator.clipboard && window.isSecureContext) {
        await navigator.clipboard.writeText(text);
        copied = true;
      }
    } catch (_) { /* Use the selection fallback when clipboard access is denied. */ }
    if (!copied) {
      const field = document.createElement('textarea');
      field.value = text;
      field.style.position = 'fixed';
      field.style.opacity = '0';
      document.body.appendChild(field);
      field.select();
      try { copied = document.execCommand('copy'); } catch (_) { copied = false; }
      field.remove();
      if (button) button.focus();
    }
    if (button) {
      button.textContent = copied ? 'Copied' : 'Copy unavailable — select the paragraph';
      window.setTimeout(function () { button.textContent = 'Copy summary'; }, 3000);
    }
  });
});
