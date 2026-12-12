// Bring a chamber into view: the cave scrolls sideways to it.
export const scrollToChamber = (id) => () => {
  const el = document.getElementById(id);
  if (el) el.scrollIntoView({ behavior: "smooth", inline: "start", block: "nearest" });
};
