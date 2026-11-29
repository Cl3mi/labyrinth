# Stage 2 changelog

One line per change or finding: date (UTC) | what | why | command.

- 2026-11-29 | Server dependencies: Spring Boot 3.5.7 → 3.5.16 (Spring Framework 6.2.19), Tomcat 10.1.48 → 10.1.62, Jackson 2.19.2 → 2.21.7, pgjdbc 42.7.8 → 42.7.12 (`Labyrinth.Server/pom.xml`, versions only, no code change) | the image scan found 9 CRITICAL (Tomcat, Spring MVC) and 24 HIGH; afterwards 0 HIGH and 2 CRITICAL in spring-webmvc that no open-source 6.2.x release fixes; same 575 server test cases, all green | `tests/check.sh unit`; `trivy image --input <saved image> --severity CRITICAL,HIGH`
