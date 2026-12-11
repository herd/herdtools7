import { useTheme } from "../../providers/theme";
import { content } from "./content";
import tournesol from "./tournesol.jpeg";
import "./styles.scss";

export { content as siteContent } from "./content";

export function initializeTheme() {
  const storedTheme = document.cookie
    .split(";")
    .map((cookie) => cookie.trim())
    .find((cookie) => cookie.startsWith("themeToken="))
    ?.split("=")[1];
  document.documentElement.setAttribute(
    "theme",
    storedTheme === "light" ? "light" : "dark",
  );
}
export const edition = "open";

export function Navigation() {
  const { appTheme } = useTheme();
  function toggleTheme() {
    const theme = appTheme === "dark" ? "light" : "dark";
    document.documentElement.setAttribute("theme", theme);
    document.cookie = `themeToken=${theme}; path=/; SameSite=Lax`;
  }
  return (
    <nav className="open-navigation" aria-label="Main navigation">
      <a className="open-brand" href="#content">
        <img src={tournesol} alt="" width={40} height={40} />
        {content.name}
      </a>
      <button
        type="button"
        onClick={toggleTheme}
        aria-label={`Switch to ${appTheme === "dark" ? "light" : "dark"} theme`}
      >
        {appTheme === "dark" ? "Light theme" : "Dark theme"}
      </button>
    </nav>
  );
}

export function Header() {
  return (
    <header className="open-header">
      <span className="herd-eyebrow">{content.editionLabel}</span>
      <h1>{content.title}</h1>
      <p>{content.introduction}</p>
    </header>
  );
}

export function Disclaimer() {
  return (
    <>
      {content.disclaimer.map((paragraph) => (
        <p key={paragraph}>{paragraph}</p>
      ))}
      <p>
        See <a href="http://diy.inria.fr/">sources and documentation</a>.
      </p>
    </>
  );
}

export function Footer() {
  return (
    <footer className="open-footer">
      <div>
        <strong>{content.name}</strong>
        <p>{content.footer}</p>
      </div>
      <a href={content.links.upstream.href}>{content.links.upstream.text} source</a>
    </footer>
  );
}
