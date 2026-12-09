/*
 * Copyright (C) <2025 to Present> <jbredwards>
 *
 * All rights are reserved, except where explicitly granted by the original
 * copyright holder or where explicitly granted by the Mod Permissions License as
 * published by Jbredwards, either version 1 of the License, or (at your option)
 * any later version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT ANY
 * WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
 * PARTICULAR PURPOSE.
 *
 * See the Mod Permissions License for more details
 * <https://www.github.com/jbredwards/mod-permissions-license>.
 */

package git.jbredwards.fluidlogged_api.mod.common.fluid.util;

import git.jbredwards.fluidlogged_api.api.block.IFluidloggable;
import git.jbredwards.fluidlogged_api.api.util.FluidState;
import git.jbredwards.fluidlogged_api.api.util.FluidloggedUtils;
import git.jbredwards.fluidlogged_api.api.world.IBlockAccessWrapper;
import net.minecraft.block.state.IBlockState;
import net.minecraft.util.EnumFacing;
import net.minecraft.util.math.BlockPos;
import net.minecraft.world.IBlockAccess;

import javax.annotation.Nonnull;

/**
 * Creates and caches neighbor info as needed.
 *
 * @author jbred
 *
 */
public interface IFluidNeighborInfo extends IBlockAccessWrapper
{
    // -----------
    // origin info
    // -----------

    @Nonnull
    FluidState getOrigin();
    int getOriginX();
    int getOriginY();
    int getOriginZ();

    // --------------------
    // conversion functions
    // --------------------

    @Nonnull
    default BlockPos getPosI(final int x, final int y, final int z) {
        return getPosIB(getXI(x), getYI(y), getZI(z));
    }

    @Nonnull
    default BlockPos getPosIB(final int xi, final int yi, final int zi) {
        return getCache().mutablePos.setPos(getXIB(xi), getYIB(yi), getZIB(zi));
    }

    // origin-relative to block
    default int getXB(final int x) { return getOriginX() + x; }
    default int getYB(final int y) { return getOriginY() - y * getOrigin().getDensityDir(); }
    default int getZB(final int z) { return getOriginZ() + z; }

    // origin-relative to index
    default int getXI(final int x) { return getOriginX() + x - getCache().minX; }
    default int getYI(final int y) { return getOriginY() + y - getCache().minY; }
    default int getZI(final int z) { return getOriginZ() + z - getCache().minZ; }

    // index to block
    default int getXIB(final int xi) { return xi + getCache().minX; }
    default int getYIB(final int yi) { return getYB(yi + getCache().minY - getOriginY()); }
    default int getZIB(final int zi) { return zi + getCache().minZ; }

    // ----------------
    // properties cache
    // ----------------

    @Nonnull
    FluidCache getCache();

    @Nonnull
    @Override
    default IBlockAccess getWrapped() { return getCache(); }

    // ------------------------
    // index-relative functions
    // ------------------------

    default void beginReadCache() {}
    default void endReadCache() {}

    @Nonnull
    default IBlockState getBlockStateI(final int xi, final int yi, final int zi) {
        return getCache().getBlockState(getXIB(xi), getYIB(yi), getZIB(zi));
    }

    @Nonnull
    default FluidState getFluidStateI(final int xi, final int yi, final int zi) {
        return getCache().getFluidOrReal(getXIB(xi), getYIB(yi), getZIB(zi));
    }

    default boolean canFluidConnectI(final int xi, final int yi, final int zi, @Nonnull final EnumFacing side) {
        @Nonnull final BlockPos pos = new BlockPos(getXIB(xi), getYIB(yi), getZIB(zi)); // reusing the cache's mutable pos breaks corner rendering
        @Nonnull final IBlockState here = getBlockStateI(xi, yi, zi);
        return here.getBlock() instanceof IFluidloggable
                ? ((IFluidloggable)here.getBlock()).canFluidConnect(getCache(), pos, here, side)
                : FluidloggedUtils.canFluidFlow(getCache(), pos, here, getActualStateI(xi, yi, zi, pos, here), side);
    }

    default boolean canFluidFlowI(final int xi, final int yi, final int zi, @Nonnull final EnumFacing side) {
        @Nonnull final BlockPos pos = new BlockPos(getXIB(xi), getYIB(yi), getZIB(zi)); // reusing the cache's mutable pos breaks corner rendering
        @Nonnull final IBlockState here = getBlockStateI(xi, yi, zi);
        return FluidloggedUtils.canFluidFlow(getCache(), pos, here, getActualStateI(xi, yi, zi, pos, here), side);
    }

    @Nonnull
    default IBlockState getActualStateI(final int xi, final int yi, final int zi, @Nonnull final BlockPos pos, @Nonnull final IBlockState here) {
        return FluidloggedUtils.getActualState(getCache(), pos, here);
    }

    default boolean isAirBlockI(final int xi, final int yi, final int zi) {
        @Nonnull final IBlockState state = getBlockStateI(xi, yi, zi);
        return state.getBlock().isAir(state, getCache(), getPosIB(xi, yi, zi));
    }

    default boolean isCompatibleFluidI(final int xi, final int yi, final int zi) {
        return FluidloggedUtils.isCompatibleFluid(getOrigin(), getFluidStateI(xi, yi, zi));
    }

    // -------------------------
    // origin-relative functions
    // -------------------------

    @Nonnull
    default IBlockState getBlockState(final int x, final int y, final int z) {
        return getBlockStateI(getXI(x), getYI(y), getZI(z));
    }

    @Nonnull
    default FluidState getFluidState(final int x, final int y, final int z) {
        return getFluidStateI(getXI(x), getYI(y), getZI(z));
    }

    default boolean canFluidConnect(final int x, final int y, final int z, @Nonnull final EnumFacing side) {
        return canFluidConnectI(getXI(x), getYI(y), getZI(z), side);
    }

    default boolean canFluidFlow(final int x, final int y, final int z, @Nonnull final EnumFacing side) {
        return canFluidFlowI(getXI(x), getYI(y), getZI(z), side);
    }

    default boolean isCompatibleFluid(final int x, final int y, final int z) {
        return isCompatibleFluidI(getXI(x), getYI(y), getZI(z));
    }
}
