// Placeholder for future JS enhancements (tooltips, loaders, etc.)
console.log('R-Project script loaded');

// Force dropdown text visibility
function fixDropdownVisibility() {
  // Target all dropdown elements
  const dropdowns = document.querySelectorAll('.dropdown-menu, .picker-input .dropdown-menu, .bootstrap-select .dropdown-menu');
  
  dropdowns.forEach(dropdown => {
    // Force white text on all elements
    const allElements = dropdown.querySelectorAll('*');
    allElements.forEach(element => {
      element.style.color = '#ffffff !important';
      element.style.backgroundColor = 'transparent !important';
    });
    
    // Specifically target list items and links
    const listItems = dropdown.querySelectorAll('li, a, span, div');
    listItems.forEach(item => {
      item.style.color = '#ffffff !important';
      item.style.backgroundColor = 'transparent !important';
      item.style.textShadow = 'none !important';
    });
  });
}

// Run on page load
document.addEventListener('DOMContentLoaded', function() {
  fixDropdownVisibility();
});

// Run when dropdowns are opened
document.addEventListener('click', function(e) {
  if (e.target.closest('.picker-input, .bootstrap-select, .dropdown-toggle')) {
    setTimeout(fixDropdownVisibility, 100);
  }
});

// Run on any DOM changes (for dynamic content)
const observer = new MutationObserver(function(mutations) {
  mutations.forEach(function(mutation) {
    if (mutation.type === 'childList') {
      fixDropdownVisibility();
    }
  });
});

observer.observe(document.body, {
  childList: true,
  subtree: true
});


