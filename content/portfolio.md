+++
title = "Portfolio"
+++

{% set portfolio = load_data(path="data/portfolio.toml") %}
{% set sorted_entries = [{"key": p.name | lower, "project": p} for p in portfolio.projects] | sort(attribute="key") %}
{% set projects = [entry.project for entry in sorted_entries] %}

# Best Projects

<dl>
{% for project in projects -%}
{% if project.best is defined and project.best -%}
<dt><a href="{{ project.url }}">{{ project.name }}</a></dt>
<dd>{{ project.description | markdown | trim | safe }}</dd>
{% endif -%}
{% endfor -%}
</dl>

# Active Projects

<dl>
{% for project in projects -%}
{% if project.active -%}
<dt><a href="{{ project.url }}">{{ project.name }}</a></dt>
<dd>{{ project.description | markdown | trim | safe }}</dd>
{% endif -%}
{% endfor -%}
</dl>

# Past Projects

<dl>
{% for project in projects -%}
{% if not project.active -%}
<dt><a href="{{ project.url }}">{{ project.name }}</a></dt>
<dd>{{ project.description | markdown | trim | safe }}</dd>
{% endif -%}
{% endfor -%}
</dl>
