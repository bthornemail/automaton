export default function DashboardViewer({ svgUrl }: { svgUrl: string | null }) {
  if (!svgUrl) {
    return (
      <div className="text-sm text-gray-400">
        No dashboard artifacts in this bundle (`world.dashboard.svg` / `world.floorplan.svg` not found).
      </div>
    );
  }

  return (
    <div className="space-y-3">
      <div className="flex items-center gap-3">
        <div className="text-sm font-semibold text-gray-100">World Dashboard</div>
        <a className="text-xs text-indigo-300 hover:text-indigo-200 underline" href={svgUrl} target="_blank" rel="noreferrer">
          open svg
        </a>
      </div>
      {/* Use <img> (not <object>) so SVG scripts can't execute in-page. */}
      <div className="rounded-lg border border-gray-700 bg-gray-950/30 overflow-hidden">
        <img src={svgUrl} alt="world dashboard" className="w-full h-auto block" />
      </div>
    </div>
  );
}

