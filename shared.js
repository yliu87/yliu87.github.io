class MyNavbar extends HTMLElement 
{
  connectedCallback() 
  {
    this.innerHTML = `
      <!-- navigation bar -->
      <div id="navi">
        <div class="dropdown">
          <button class="dropbtn">CV</button>
          <div class="dropdown-content">
            <a href="./CurriculumVitae-YangLiu.pdf">Full CV</a>
            <a href="./shortbio.html">Short Bio</a>
            <a href="./image/Headshot.jpg" class="last">Head Shot</a>
          </div>
        </div><!--
        --><div class="dropdown">
          <button class="dropbtn">Research</button>
          <div class="dropdown-content">
            <a href="./project.html">Projects</a>
            <a href="./pub.html">Selected Publications</a>
            <a href="./code.html" class="last">Source Code</a>
          </div>
        </div><!--
        --><div class="dropdown">
          <button class="dropbtn">Teaching</button>
          <div class="dropdown-content">
            <a href="./course.html">Courses</a>
          </div>
        </div><!--
        --><div class="dropdown">
          <button class="dropbtn">Students</button>
          <div class="dropdown-content">
            <a href="./umdstudent.html">UMD</a>
          </div>
        </div>
      </div>
    `;
  }
}

customElements.define('my-navbar', MyNavbar);

class MyBanner extends HTMLElement 
{
  connectedCallback() 
  {
    this.innerHTML = `
      <div id="banner">
        <a href="./index.html"><div class="banner-content" style="font-size:20px;">
          <b>Yang Liu Ph.D.</b>
        </div></a><!--
        --><div class="banner-static">
            <p>
            Department of Human Development &#38;<br>
            Quantitative Methodology<br>
            Office: 3304R Benjamin Bldg<br>
            Phone: (301) 314-1126<br>
            Email: <a href="mailto:yliu87@umd.edu">yliu87@umd.edu</a>, <a href="mailto:liu.13650@osu.edu">liu.13650@osu.edu</a><br>
            </p>
        </div>
      </div>
    `;
  }
}

customElements.define('my-banner', MyBanner);
