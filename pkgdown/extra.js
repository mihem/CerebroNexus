// Landing hero (issue #271): the hero comes from template.includes.before_body
// in _pkgdown.yml, so every page has it. Show it at the top of the home page
// only and remove it from all other pages.
document.addEventListener("DOMContentLoaded", function () {
  var hero = document.getElementById("cn-hero");
  if (!hero) return;
  var home = document.querySelector(".container.template-home");
  if (!home) {
    hero.remove();
    return;
  }
  home.insertBefore(hero, home.firstChild);
  hero.hidden = false;
  document.body.classList.add("cn-has-hero");
});
