Inline elements: <b id="bold">bold</b>, <em id="em">emphasis</em>, <code id="code">code</code>,
<a id="link" href="#bold">a link</a>, <sub id="sub">sub</sub>, <br id="br"> and an empty <i id="empty"></i> one.

Block elements:

<p id="para">A paragraph.</p>

<div id="div">A div.</div>

<section id="section">

A section.

</section>

<ul id="list">
<li id="item">An item</li>
</ul>

<blockquote id="quote">A quote.</blockquote>

<pre id="pre">preformatted</pre>

<hr id="hr">

<h2 id="heading">A heading</h2>

<table id="table">
<thead><tr><th id="head-cell">Head</th></tr></thead>
<tr><td id="cell">Cell</td></tr>
</table>

<details id="details"><summary id="summary">Summary</summary>Details</details>

Mixed inline content: <b id="mixed">a <i>b</i> <u>c</u> d</b>, then a block with inline children:

<div id="mixed-block">a <i>b</i> and <b>c</b></div>

Links: [mixed](#mixed), [mixed block](#mixed-block), [bold](#bold), [em](#em), [code](#code), [link](#link), [sub](#sub), [br](#br), [empty](#empty),
[para](#para), [div](#div), [section](#section), [list](#list), [item](#item), [quote](#quote), [pre](#pre), [hr](#hr),
[heading](#heading), [table](#table), [head cell](#head-cell), [cell](#cell),
[details](#details), [summary](#summary).

An empty id is ignored: <b id="">bold</b>.
