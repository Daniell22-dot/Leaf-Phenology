// Main JavaScript for Kenya Leaf Fall Phenology website

document.addEventListener('DOMContentLoaded', function() {
    
    // Add current year to footer
    const footer = document.querySelector('footer');
    if (footer) {
        const year = new Date().getFullYear();
        footer.innerHTML = `<p>Project completed in 2025 | Documentation generated with R and HTML.
        <a href="../index.html">Go back to Home</a>
        </p>`;
        footer.innerHTML += `<p>&copy; ${year} Kenya Leaf Fall Phenology Project</p>`;

    }
    
    // Add copy button to all code blocks
    const codeBlocks = document.querySelectorAll('pre');
    codeBlocks.forEach((block, index) => {
        const wrapper = document.createElement('div');
        wrapper.style.position = 'relative';
        block.parentNode.insertBefore(wrapper, block);
        wrapper.appendChild(block);
        
        const copyBtn = document.createElement('button');
        copyBtn.textContent = 'Copy';
        copyBtn.style.position = 'absolute';
        copyBtn.style.top = '5px';
        copyBtn.style.right = '5px';
        copyBtn.style.padding = '2px 8px';
        copyBtn.style.fontSize = '12px';
        copyBtn.style.fontFamily = 'monospace';
        copyBtn.style.backgroundColor = '#f0f0f0';
        copyBtn.style.border = '1px solid #ccc';
        copyBtn.style.cursor = 'pointer';
        
        copyBtn.addEventListener('click', function() {
            const code = block.querySelector('code');
            const text = code ? code.innerText : block.innerText;
            navigator.clipboard.writeText(text);
            copyBtn.textContent = 'Copied!';
            setTimeout(() => {
                copyBtn.textContent = 'Copy';
            }, 2000);
        });
        
        wrapper.appendChild(copyBtn);
    });
    
    // Table of contents generation
    const mainContent = document.querySelector('main');
    if (mainContent) {
        const headings = mainContent.querySelectorAll('h2');
        if (headings.length > 3) {
            const toc = document.createElement('div');
            toc.className = 'toc';
            toc.style.backgroundColor = '#f8f8f8';
            toc.style.padding = '15px';
            toc.style.margin = '20px 0';
            toc.style.border = '1px solid #eeeeee';
            
            const tocTitle = document.createElement('h3');
            tocTitle.textContent = 'On this page';
            tocTitle.style.marginTop = '0';
            toc.appendChild(tocTitle);
            
            const tocList = document.createElement('ul');
            tocList.style.margin = '0';
            tocList.style.paddingLeft = '20px';
            
            headings.forEach(heading => {
                const id = heading.textContent.toLowerCase().replace(/ /g, '-');
                heading.id = id;
                
                const item = document.createElement('li');
                const link = document.createElement('a');
                link.href = `#${id}`;
                link.textContent = heading.textContent;
                link.style.color = '#2c3e50';
                link.style.textDecoration = 'none';
                link.addEventListener('click', function(e) {
                    e.preventDefault();
                    heading.scrollIntoView({ behavior: 'smooth' });
                });
                item.appendChild(link);
                tocList.appendChild(item);
            });
            
            toc.appendChild(tocList);
            mainContent.insertBefore(toc, mainContent.firstChild);
        }
    }
    
    // Package detail toggle
    const packageItems = document.querySelectorAll('.package-item');
    packageItems.forEach(item => {
        item.addEventListener('click', function() {
            const details = this.querySelector('.package-details');
            if (details) {
                details.style.display = details.style.display === 'none' ? 'block' : 'none';
            }
        });
    });
    
    console.log('Kenya Leaf Fall Phenology website loaded');
});