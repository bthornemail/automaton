import React, { createContext, useContext } from 'react';
import type { AutomatonDomainConfig } from '@/services/domain-config';

const DomainConfigContext = createContext<AutomatonDomainConfig | null>(null);

export function DomainConfigProvider({
  config,
  children,
}: {
  config: AutomatonDomainConfig | null;
  children: React.ReactNode;
}) {
  return <DomainConfigContext.Provider value={config}>{children}</DomainConfigContext.Provider>;
}

export function useDomainConfig(): AutomatonDomainConfig | null {
  return useContext(DomainConfigContext);
}

