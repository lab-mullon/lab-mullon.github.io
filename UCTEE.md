---
layout: page
title:  "UNIL Centre for Theory in Ecology and Evolution (UCTEE)"
permalink: /UCTEE
---

<div class="d-md-flex align-items-center rounded p-4 mb-4" style="background:#f3f6fd;">
<div class="text-center mr-md-5 mb-3 mb-md-0" style="flex:0 0 36%;">
<img src="/assets/images/uctee-logo-PNG.png" alt="UCTEE logo" class="img-fluid" style="max-width:340px;">
</div>
<p class="mb-0" style="text-align:left;">The UNIL Centre for Theory in Ecology and Evolution (UCTEE) brings together researchers who use theory to study behavioural, ecological and evolutionary dynamics. We develop and analyse mathematical and computational models to understand the processes that shape organisms and their interactions with their environments. Our work spans multiple scales, from genes and the expression and transmission of traits (physiological, behavioural and cultural) to individuals, populations, societies and ecological communities.</p>
</div>
<!-- 
Why have organisms evolved to be the way they are and behave the way they do? How does biological diversity arise and persist? How do developmental, ecological and evolutionary processes feed back on each other over time? UCTEE provides a setting in which theoretical approaches to these questions can be developed and analysed, where models are extended using modern evolutionary theory, and where modelling remains in dialogue with empirical work.

These fundamental questions are also directly relevant to major challenges in biology and society, including biodiversity conservation, ecosystem restoration, infectious-disease prevention, and collective action in human societies. All of these involve eco-evolutionary processes. At UCTEE, we see formal reasoning through mathematical modelling as essential to analysing such processes: it allows complex, interacting causal pathways to be disentangled and their implications traced, providing a rigorous basis for understanding and addressing these challenges. -->

<!-- [Aims and activities](#aims-and-activities) &nbsp;·&nbsp; [Visiting fellowships](#visiting-fellowships) &nbsp;·&nbsp; [People](#people) -->

<!-- <h3 id="aims-and-activities" class="font-weight-bold spanborder"><span>Aims and activities</span></h3> -->

We aim to provide a stable and intellectually open space in which ecological and evolutionary theory can advance. 
<!-- Organisms are open systems in constant feedback with their environments, and explaining these feedbacks requires explicit models that link mechanisms at different scales to observable patterns. As new technologies generate data at increasing scale and resolution, the need for such theory becomes even greater. Our role is to develop and refine it, guided by fundamental biological questions and supported by computational advances. Within this environment, --> A central aim of the centre is to support the next generation of theorists. We offer training, regular scientific discussion and opportunities for collaborative visits. Early-career researchers are encouraged to deepen their modelling skills, engage with different theoretical traditions and build a network of colleagues working formally on ecological and evolutionary processes.

The centre organises a number of activities that support discussion, training and collaboration in theoretical ecology and evolution:

* [Theoretical ecology and evolutionary biology (TEEB) topic group](/TEEB)
* [Summer school on modelling for evolutionary biology](/MEB)
<!-- * Theory day -->
* [Visiting fellowships for early-career researchers](#visiting-fellowships)


<h4 id="visiting-fellowships" class="font-weight-bold spanborder"><span>Visiting fellowships</span></h4>

The UCTEE offers visiting fellowships that support short research stays in Lausanne for early-career scientists working on problems in ecology and evolution using theory and formal modelling. Fellows spend around two weeks embedded in one of the four groups within UCTEE and take part in the centre's scientific activities during their stay. 

<div class="mb-5 text-center">
    <a href="https://www.unil.ch/fbm/en/home/menuinst/recherche/reseaux/uctee.html#Visiting-Fellowships" class="btn btn-dark" target="_blank"  >More Information </a>
</div>


<h3 id="Hosts" class="font-weight-bold spanborder"><span>Host Groups</span></h3>

Four research groups currently form the core of UCTEE. Researchers outside these groups who are interested in participating in UCTEE activities are welcome to get in touch: [UCTEE@unil.ch](mailto:UCTEE@unil.ch).

{% if site.data.uctee_people %}
<div class="row gap-y">
    {% for person in site.data.uctee_people %}
        {% if person.host %}
        {% include uctee-person-template.html %}
        {% endif %}
    {% endfor %}
</div>
{% endif %}

<h3 id="Members" class="font-weight-bold spanborder"><span>Members</span></h3>

{% if site.data.uctee_people %}
<div class="row gap-y">
    {% for person in site.data.uctee_people %}
        {% unless person.host %}
        {% include uctee-person-template.html %}
        {% endunless %}
    {% endfor %}
</div>
{% endif %}


