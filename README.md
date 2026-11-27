# Modular software for sequential inference: From election audits to general data

Poster and rapid-fire talk presented on 27 November 2026 by
[Damjan Vukcevic][damjan] at the
[Australian Data Science Network (ADSN) Conference 2026][adsn2026].

[adsn2026]: https://adsnconf2026.netlify.app/
[damjan]: http://damjan.vukcevic.net/

Authors: Alexander Ek, Philip B. Stark, Damjan Vukcevic.


## Abstract

Sequential inference involves analysing data dynamically as they are collected
and allowing data-based decisions, such as whether to stop early. This can be
substantially more efficient/powerful than fixed-sample approaches. Possible
applications include clinical trials, real-time quality control and A/B
testing; our motivating application is election auditing.

Implementing sequential statistical procedures in software has received
comparatively little attention compared to fixed-sample procedures. There will
often be complex domain-specific requirements to be met, which need to be
balanced against having flexible, generic code that can be used in diverse
settings. This challenge is acutely evident in election auditing, where there
is substantial diversity in voting systems and electoral infrastructure.

To address this need, we present an open-source software framework and Python
implementation for sequential hypothesis testing. While it is geared towards
election audits, we build it in modular pieces that can be easily repurposed.
The core functionality implements statistical methods that are agnostic to
elections, including the ability to test complex composite hypotheses.


## Image sources

The [ballot counting photograph][photo] was provided by the
Australian Electoral Commission and is licensed
under [CC BY 3.0](https://creativecommons.org/licenses/by/3.0/deed.en).

[photo]: https://commons.wikimedia.org/wiki/File:AEC-HoR-counting-1.jpg


## Licence

[![Creative Commons License][cc-img]][cc]  
This work is licensed under a [Creative Commons Attribution-ShareAlike 4.0
International License][cc].

[cc]: http://creativecommons.org/licenses/by-sa/4.0/
[cc-img]: https://i.creativecommons.org/l/by-sa/4.0/88x31.png
